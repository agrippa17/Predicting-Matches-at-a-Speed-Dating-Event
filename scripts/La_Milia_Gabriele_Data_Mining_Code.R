## Gabriele La Milia - Data Mining Exam - 22 Jan 2026

# import the necessary libraries:
library(readr)
library(dplyr)
library(stringr)
library(tidyverse)
library(mice)
library(purrr)
library(ggplot2)
library(caret)     
library(rpart)      
library(rpart.plot)
library(randomForest)

# Read the df_dating.csv file, knowing that the columns
# are separated by semicolons, asking to strip unnecessary white spaces
# and not to use the standard rule for double quotes.

dating <- read_csv2("df_dating.csv")
#View(dating)

summary(dating)

class(dating$match)

#View(head(dating, 20))


# DATA CLEANING AND PREPROCESSING -----------------------------

# I start analyzing the variables one by one from left to right

# I immediately notice that in the "gender" column, there are values of this type:
# b'female'. It probably concerns a bytes object and not a string object
# interpreted in ASCII code by the computer. Same thing in the "race" and "race_o" columns

dating <- dating |> 
  mutate(across(c(gender, race, race_o), ~ str_remove_all(., "^b'|'$")))

#View(head(dating, 20))

##--------GENDERS

# I check if only two genders exist in the dataset and for personal aesthetic
# simplicity I convert "female" and "male" into "F" and "M"

table(dating$gender) #ok only two genders

dating <- dating |> 
  mutate(gender = recode(gender, "female" = "F", "male" = "M"))

#View(head(dating, 20)) 

table(dating$gender)

##--------AGES

# Let's now analyze the participant's age and the partner's age
# I plot a distribution of the ages

# Partecipants age

tab_age <- dating |> 
  count(age) |> 
  arrange(age)
print(tab_age, n=Inf)

# Partner age

tab_age_o <- dating |> 
  count(age_o) |> 
  arrange(age_o)
print(tab_age_o, n=Inf)

# There seems to be a 1:1 correspondence between age and age_o:

freq_participant <- dating |> 
  count(age, name = "n_participant")

freq_partner <- dating |> 
  count(age_o, name = "n_partner")

tab_age_2 <- full_join(freq_participant, freq_partner, by = c("age" = "age_o")) |> 
  arrange(age)
print(tab_age_2, n = Inf)

# I want to manually examine the rows with NAs:

na_age <- dating |> filter(is.na(age))
#View(na_age)

na_age_o <- dating |> filter(is.na(age_o))
#View(na_age_o)

## Reconstruct the NAs

# I thought of reconstructing some NAs because in Speed Dating events each
# person meets many other people in one evening (5, 10, 20). This means
# that person X appears in several different rows. If a participant forgot
# to write their age on a sheet (for us, a row) they probably wrote it
# in the remaining ones

# Not having a unique ID column, I try to reconstruct it using the characteristics
# that never change for the same person during the evening.

# For me, a person is uniquely identified by:
# - gender
# - ethnicity (race)
# - preferences for what they look for in a partner (they are constant throughout the evening)

# 1. Let's define the columns that form the person's "Digital Fingerprint"

col_id_partecipant <- c("gender", "race", "attractive_important", "sincere_important", 
                        "intellicence_important", "funny_important", "ambtition_important")

# 2. Let's group by this fingerprint and fill the missing age
# If age is NA, try to take the mean of the available ages for this group
# (Since age is constant, the mean will be equal to the only value present)
dating_reconstructed <- dating |> 
  group_by(across(all_of(col_id_partecipant))) |> 
  mutate(age_new = ifelse(is.na(age), mean(age, na.rm = TRUE), age)) |> 
  ungroup()


# 3. Let's check how many we have saved
# NaN is generated if the person NEVER wrote their age on any sheet (all NAs)
n_before <- sum(is.na(dating$age))
n_after <- sum(is.na(dating_reconstructed$age_new) | is.nan(dating_reconstructed$age_new))

cat("Età mancanti prima:", n_before, "\n")
cat("Età mancanti rimaste:", n_after, "\n")
cat("Età recuperate:", n_before - n_after, "\n")

# 4. Apply the final changes
dating <- dating_reconstructed |> 
  mutate(age = ifelse(is.nan(age_new), NA, age_new)) |> # Clean the NaNs created by the mean
  select(-age_new) # Remove temporary column

# Recovered 22. I conclude that 73 rows belong to participants who did not write their
# age on any of the sheets they handed in during the evening.

# I recover some NAs using the same logic, with age_o (partner's age)

col_id_partner <- c("race_o", "pref_o_attractive", "pref_o_sincere", 
                    "pref_o_intelligence", "pref_o_funny", 
                    "pref_o_ambitious", "pref_o_shared_interests")
dating_reconstructed2 <- dating |> 
  group_by(across(all_of(col_id_partner))) |> 
  mutate(age_o_imput = ifelse(is.na(age_o), mean(age_o, na.rm = TRUE), age_o)) |> 
  ungroup()

n_before_o <- sum(is.na(dating$age_o))
n_after_o <- sum(is.na(dating_reconstructed2$age_o_imput) | is.nan(dating_reconstructed2$age_o_imput))

cat("Età mancanti prima:", n_before_o, "\n")
cat("Età mancanti rimaste:", n_after_o, "\n")
cat("Età recuperate:", n_before_o - n_after_o, "\n")

dating <- dating_reconstructed2 |> 
  mutate(age_o = ifelse(is.nan(age_o_imput), NA, age_o_imput)) |>
  select(-age_o_imput)

# Recovered 22. I conclude that 82 rows belong to partners who did not write their
# age on any of the sheets they handed in during the evening.

# I conclude that it is not possible to recover the age with 100% certainty.
# I could impute it or remove the rows. How much do they amount to in percentage?

na_row_w_age_or_age_o <- filter(dating, is.na(age) | is.na(age_o)) 
nrow(na_row_w_age_or_age_o) #154
percentage_na <- (nrow(na_row_w_age_or_age_o)*100) / nrow(dating)
print(percentage_na)

# I can, however, take a next step. If in row X, I A meet B and B has not
# put their age, I can recover it because somewhere there is the row
# where B is the participant and A is the partner

# I build a register of the participants for whom we have the age. Using unique 
# characteristics as a primary key

participant_registry <- dating |> 
  filter(!is.na(age)) |>  # Only take valid ages
  group_by(race, 
           attractive_important, sincere_important, 
           intellicence_important, funny_important, 
           ambtition_important) |> 
  # If multiple rows exist for the same person, we take the mean (should be identical)
  summarise(registry_age = mean(age), .groups = "drop")

# Let's now try to match the partner with the participants in the registry

dating <- dating |> 
  left_join(participant_registry, by = c(
    "race_o" = "race", 
    "pref_o_attractive" = "attractive_important",
    "pref_o_sincere" = "sincere_important",
    "pref_o_intelligence" = "intellicence_important",
    "pref_o_funny" = "funny_important",
    "pref_o_ambitious" = "ambtition_important"
  ))


n_missing_before <- sum(is.na(dating$age_o))

# Fill NA in age_o with the age found in the registry
dating <- dating |> 
  mutate(age_o = ifelse(is.na(age_o), registry_age, age_o)) |> 
  select(-registry_age) # Remove the helper column from the join

n_missing_after <- sum(is.na(dating$age_o))

# Risults:
cat("Missing 'age_o' before Cross-Matching:", n_missing_before, "\n")
cat("Missing 'age_o' remaining:", n_missing_after, "\n")
cat("Recovered via Cross-Matching:", n_missing_before - n_missing_after, "\n")

# Final confirmation. It is concluded that the people whose age is missing as Partner (age_o)
# are exactly the same people who had not written it as Participants (age).
# Missing data of MNAR type, missing not at random. Probably these people
# are much older or much younger than the average and feel uncomfortable
# writing it in a Speed Dating event. They voluntarily decided to
# hide the information.

# All that remains is to impute the values or remove them.
# But first, I will continue the analysis...


##--------RACE

tab_race <- dating |> 
  count(race) |> 
  arrange(race)
print(tab_race, n=Inf)

tab_race_o <- dating |> 
  count(race_o) |> 
  arrange(race_o)
print(tab_race_o, n=Inf)

# I notice some "?". They could be due to a reconstructible random error,
# like the 22 from "age" or to people who did not want to declare their race
# for simplicity, I replace the "?" with "NA"

dating <- dating |> 
  mutate(race = na_if(race, "?"),
         race_o = na_if(race_o, "?"))

# missing values
n_missing_race <- sum(is.na(dating$race))
n_missing_race_o <- sum(is.na(dating$race_o))

cat("Missing 'race':", n_missing_race, "\n")
cat("Missing 'race_o':", n_missing_race_o, "\n")

# I analyze manually
na_race <- dating |> filter(is.na(race))
#View(na_race)

na_race_o <- dating |> filter(is.na(race_o))
#View(na_race_o)

# After manually seeing that the rows with race NA have many NAs in the row.
# This is probably due to the fact that the person did not want to declare anything
# about their personal information, or there was a data loss in the
# construction of the dataset. 100% of the rows with race=NA also have age=NA and many
# other variables. Therefore I remove these rows

dating <- dating |> 
  filter(!is.na(race) & !is.na(race_o))
#View(dating)

# Now there is an exact 1:1 correlation between race (now without NAs) and
# age (with 9 NAs for Participants and Partners)

# It makes no sense to impute for 9 values, so I am also removing those rows
dating <- dating |> 
  filter(!is.na(age) & !is.na(age_o))

# Let's continue to analyze the other variables...

##--------PREFERENCES

# Preferences variable indicate how important the partner considers 
# the participant in a particular aspect that are:
# attractive, sincere, intelligence, funny, ambitious, shared interests

# At a glance, the sum per row of the pref variables seems to be 100
# I wonder, however, if there are any outliers

outliers_pref_up <- dating |>
  select(pref_o_attractive, pref_o_sincere, pref_o_intelligence,
         pref_o_funny, pref_o_ambitious,pref_o_shared_interests) |> 
  filter(if_any(everything(), ~ . > 100))
print(outliers_pref_up, n=Inf)

outliers_pref_dw <- dating |>
  select(pref_o_attractive, pref_o_sincere, pref_o_intelligence,
         pref_o_funny, pref_o_ambitious,pref_o_shared_interests) |> 
  filter(if_any(everything(), ~ . < 0))
print(outliers_pref_up, n=Inf)


cols_pref <- c("pref_o_attractive", "pref_o_sincere", "pref_o_intelligence",
               "pref_o_funny", "pref_o_ambitious", "pref_o_shared_interests")

dating_pref <- dating |> 
  mutate(total_score = rowSums(across(all_of(cols_pref))))

# View the result
print(dating_pref$total_score)
table(dating_pref$total_score)

# let's examine the NAs (at least one NA in the pref columns)
na_pref <- dating |> 
  filter(if_any(all_of(cols_pref), is.na))
dim(na_pref)
#View(na_pref)

# let's examine when all the pref are NA
na_all_pref <- dating |> 
  filter(if_all(all_of(cols_pref), is.na))
dim(na_all_pref)
#View(na_all_pref)

# I suspect that some NAs are masked values, more specifically
# they could be zeros. I must therefore sum all the known values
# (obviously not in the rows with all NAs) and see if the sum equals 100.
# in that way I can replace those NAs

# I need a dataset based on the difference between the previous ones
# at least one na - all are NA

na_partial <- anti_join(na_pref, na_all_pref)
na_partial <- na_partial |> 
  mutate(part_sum = rowSums(across(all_of(cols_pref)), na.rm=TRUE))

print(na_partial$part_sum)

# YES, they all add up to 100. Therefore, those specific NAs are actually zeros.
# I proceed to replace these NAs with zero.

dating <- dating |> 
  mutate(
    # 1. Calculate the sum of known preference values for each row
    row_sum_check = rowSums(across(all_of(cols_pref)), na.rm = TRUE),
    # 2. Update the preference columns:
    # IF the value is NA AND the sum of the other values is 100,
    # THEN replace NA with 0. Otherwise, keep the original value.
    across(all_of(cols_pref), 
           ~ ifelse(is.na(.) & row_sum_check == 100, 0, .))) |>
  select(-row_sum_check)

# Check

# let's examine the NAs (at least one NA in the pref columns)
na_pref_verf <- dating |> 
  filter(if_any(all_of(cols_pref), is.na))
dim(na_pref_verf)
#View(na_pref_verf)

# Now only the people who put NA for all preferences remain
# (meaning they have no prerequisites, as long as they breathe)

# However, an interesting detail emerges. It is always the same person. Therefore,
# it most likely means that the person (the 26-year-old European/Caucasian-American)
# did not fill in anything regarding preferences.

# I can impute these columns. I could take the mean of the various partner columns
# M26 European/Caucasian-American (male and 26 years old) but first I need to understand how much data 
# I have available

m26 <- dating |> 
  filter(gender=="M", age_o==26, race_o=="European/Caucasian-American", na.rm = TRUE)
#View(m26)

# I have enough data. I therefore replace the NAs of the M26 European/Caucasian-American with the mean
# per pref column of the m26 dataset created previously. I reduce stochasticity but I can
# keep those rows, useful for training

dating <- dating |> 
  group_by(gender, age_o, race_o) |> 
  mutate(across(all_of(cols_pref), 
                ~ ifelse(is.na(.), mean(., na.rm = TRUE), .))) |> 
  ungroup()


m26new <- dating |> 
  filter(gender=="M", age_o==26, race_o=="European/Caucasian-American")
#View(m26new)

# I check the NAs again
na_pref_verf2 <- dating |> 
  filter(if_any(all_of(cols_pref), is.na))
dim(na_pref_verf2)

# I now get zero NAs, so we have entirely cleaned the pref columns.
# However, the problem of the sum of pref=100 remains.

rec_dating_pref <- dating |> 
  mutate(total_score = rowSums(across(all_of(cols_pref))))
table(rec_dating_pref$total_score)

# I try to approximate the values to "remove" the sums that make 99.98 99.99 100.0002, 100.01 and so on

dating <- dating |> 
  mutate(across(all_of(cols_pref), round))

rec_dating_pref <- dating |> 
  mutate(total_score = rowSums(across(all_of(cols_pref))))
table(rec_dating_pref$total_score)


# I normalize the remaining values (formula: (Value / Current_Sum) * 100)
# It will be useful later in the model part (Rf) because the relative ratio
# is preserved (e.g. prefers intelligence over likability)

dating <- dating |> 
  mutate(
    current_sum = rowSums(across(all_of(cols_pref)), na.rm = TRUE),
    across(all_of(cols_pref), 
           ~ ifelse(current_sum > 0, (. / current_sum) * 100, .)),
    across(all_of(cols_pref), round)
  ) |> 
  select(-current_sum)

rec_dating_pref <- dating |> 
  mutate(total_score = rowSums(across(all_of(cols_pref))))
table(rec_dating_pref$total_score)

##--------IMPORTANT

# Preferences variable indicate How important the participant considers the 
# partner’s attractiveness that are:
# attractive, sincere, intelligence, funny, ambitious.

# The shared interests column is not present. I believe it was removed from the
# dataset. I should check if the sum is less than 100 in all rows.

cols_imp <- c("attractive_important", "sincere_important", "intellicence_important",
              "funny_important", "ambtition_important")

dating_imp <- dating |> 
  mutate(total_score_imp = rowSums(across(all_of(cols_imp))))

# View the result
print(dating_imp$total_score_imp)
table(dating_imp$total_score_imp)

# The intuition is correct. Before continuing, however, I must check the NAs

# let's examine the NAs (at least one NA in the current important columns)
na_imp <- dating |> 
  filter(if_any(all_of(cols_imp), is.na))
dim(na_imp)
#View(na_imp)

# These NAs involve two participants. An M20 Asian/Pacific Islander/Asian-American
# and an F26 European/Caucasian-American. The M20 has NAs in some "_important" columns
# but it is clearly visible that the sum of the remaining important columns is 100, therefore
# those NAs are actually zeros. I proceed to fix them.


dating <- dating |> 
  mutate(
    # Fix funny_important for M20
    funny_important = case_when(
      gender == "M" & age == 20 & is.na(funny_important) ~ 0,
      TRUE ~ funny_important
    ),
    
    # Fix ambtition_important for M20
    ambtition_important = case_when(
      gender == "M" & age == 20 & is.na(ambtition_important) ~ 0,
      TRUE ~ ambtition_important
    )
  )

# Let's re-examine the NAs to see if M20 is now fixed
na_imp <- dating |> 
  filter(if_any(all_of(cols_imp), is.na))
dim(na_imp)
#View(na_imp)

# Only F26 European/Caucasian-American remains, who probably did not fill out
# the form with the section on how important she considers the partner's characteristics
# (is she desperate too?)

# For continuity, I choose the same strategy used for the pref columns.
# I can impute these columns by taking the average of the various participant columns
# F26 European/Caucasian-American, but first I need to understand how much data I have available

f26 <- dating |> 
  filter(gender=="F", age==26, race=="European/Caucasian-American", na.rm = TRUE)
#View(f26)

# Here too I have enough data. I therefore replace the NAs of the F26 European/Caucasian-American
# with the mean per pref column of the m26 dataset created previously. I reduce
# the stochasticity but I can keep those rows, useful for training

dating <- dating |> 
  group_by(gender, age, race) |> 
  mutate(across(all_of(cols_imp), 
                ~ ifelse(is.na(.), mean(., na.rm = TRUE), .))) |> 
  ungroup()


f26new <- dating |> 
  filter(gender=="F", age==26, race=="European/Caucasian-American")
#View(f26new)


# Now that I have fixed the NAs, I therefore create a "shared_interests_important" column
# created as (100 - sum of the "_important" values), but if the sum of the "_important" values
# is greater than 100 (in the dataset I notice that 41 values equal 105 and 8 equal 128 due to a
# probable rounding error in the first case and an incorrect calculation by the partner
# in the second)


dating <- dating |> 
  mutate(temp_sum = rowSums(across(all_of(cols_imp)), na.rm = TRUE),
         shared_interests_important = 100 - temp_sum,
         shared_interests_important = ifelse(shared_interests_important < 0, 0, shared_interests_important)
  ) |> 
  select(-temp_sum)

# I check if it worked

cols_imp_new <- c("attractive_important", "sincere_important", "intellicence_important",
                  "funny_important", "ambtition_important", "shared_interests_important")

dating_imp <- dating |> 
  mutate(total_score_imp = rowSums(across(all_of(cols_imp_new))))

# View the result
print(dating_imp$total_score_imp)
table(dating_imp$total_score_imp)


#Perfect. Now I have # 8150 rows that sum to 100, 41 that sum to 105, 8 that sum to 128

# I normalize in the same way as the pref columns

dating <- dating |> 
  mutate(
    current_sum = rowSums(across(all_of(cols_imp_new)), na.rm = TRUE),
    across(all_of(cols_imp_new), 
           ~ ifelse(current_sum > 0, (. / current_sum) * 100, .)),
    across(all_of(cols_imp_new), round)
  ) |> 
  select(-current_sum)

dating_imp_n <- dating |> 
  mutate(total_score = rowSums(across(all_of(cols_imp_new))))
table(dating_imp_n$total_score)

# One last re-examination of the NAs to see if I no longer have any NAs
na_imp <- dating |> 
  filter(if_any(all_of(cols_imp), is.na))
dim(na_imp)

# Perfect, now I can proceed with the analysis of the next variables

##--------PARTNER

# Partner variable indicate Participant’s rating of the partner specific quality:
# attractive, sincere, intelligence, funny, ambition.

# I believe it refers to a form they fill out at the end of the speed date, where
# a score from 1 to 10 is given in these 5 characteristics

col_partner <- c("attractive_partner", "sincere_partner", "intelligence_partner",
                 "funny_partner", "ambition_partner")

summary(dating[col_partner])

# My intuition regarding the maximum value is clearly visible.
# However, the zero seems strange to me. Giving a zero for a rating?
# I want to see the rows where there is at least one zero in one of those columns

zeros_check <- dating |> 
  filter(if_any(all_of(col_partner), ~ . == 0))
#View(zeros_check) #at least one zero


all_zeros_check <- dating |> 
  filter(if_all(all_of(col_partner), ~ . == 0))
#View(all_zeros_check) # if all are zeros

# These values seem realistic to me. Values with all 0s lead to a match = 0.
# If they had led to 1, it would have been very strange. Who gives 0/10 to a person
# in all their characteristics and then matches?

# Even those who have at least one zero then have acceptable values in the others. There is only 1 match
# among those who gave at least one zero. And in the other characteristics, they gave 7, 8. So
# it seems realistic to me. I just need to handle the NAs.

# let's examine the NAs (at least one NA in the partner columns)
na_partner <- dating |> 
  filter(if_any(all_of(col_partner), is.na))
dim(na_partner)
#View(na_partner)

# Too many columns. I prefer to display only those that are important to me

na_partner |> 
  select(-any_of(c("attractive_important", "sincere_important", "intellicence_important",
                   "funny_important", "ambtition_important", "shared_interests_important",
                   "pref_o_attractive", "pref_o_sincere", "pref_o_intelligence",
                   "pref_o_funny", "pref_o_ambitious", "pref_o_shared_interests",
                   "interests_correlate", "attractive", "sincere", "intelligence",
                   "funny", "ambition"))) |> 
  View()

# if all the partner columns are NA
na_all_partner <- dating |> 
  filter(if_all(all_of(col_partner), is.na))
dim(na_all_partner)
#View(na_all_partner)

# Too many columns. I prefer to display only those that are important to me.

na_all_partner |> 
  select(-any_of(c("attractive_important", "sincere_important", "intellicence_important",
                   "funny_important", "ambtition_important", "shared_interests_important",
                   "pref_o_attractive", "pref_o_sincere", "pref_o_intelligence",
                   "pref_o_funny", "pref_o_ambitious", "pref_o_shared_interests",
                   "interests_correlate", "attractive", "sincere", "intelligence",
                   "funny", "ambition"))) |> 
  View()

# In row 712 there is a match=1 while in the remaining 177 rows where they are all NA
# match = 0.

# Therefore, those data must be imputed because they are not present due to a probable loss
# of data. Who would leave person Y's scores blank and only check the box
# for "match, I want to see them again"?

# Since it only concerns one row, I could remove it or impute it with the mean.
# I choose to impute it with the mean of the other rows but with the restriction that it must
# take the mean only of the rows with match=1, to maintain the pattern, otherwise
# we would lower the scores.

# first I calculate the mean of the scores for those with match=1
means_match1 <- dating |> 
  filter(match == 1) |> 
  summarise(across(all_of(col_partner), \(x) mean(x, na.rm = TRUE)))
print(means_match1)

# I round to get integer values
means_match1 <- round(means_match1)
print(means_match1)


# now I impute with the mean on row 712
dating <- dating |> 
  mutate(
    across(all_of(col_partner), 
           ~ ifelse(is.na(.) & match == 1, 
                    means_match1[[cur_column()]], 
                    .))
  )

# I check if I have fixed row 712
na_all_partner <- dating |> 
  filter(if_all(all_of(col_partner), is.na))
dim(na_all_partner)
#View(na_all_partner)

na_all_partner |> 
  select(-any_of(c("attractive_important", "sincere_important", "intellicence_important",
                   "funny_important", "ambtition_important", "shared_interests_important",
                   "pref_o_attractive", "pref_o_sincere", "pref_o_intelligence",
                   "pref_o_funny", "pref_o_ambitious", "pref_o_shared_interests",
                   "interests_correlate", "attractive", "sincere", "intelligence",
                   "funny", "ambition"))) |> 
  View() 


# Done! Now all the rows that have all NAs in the partner columns
# have match=0. There are 177 rows, removing them would cause a loss of information in the dataset.
# I want to impute these data but the mean for so much information would significantly reduce
# the stochasticity of the dataset. I should impute these NAs using other methods.
# I choose the MICE method (Multivariate Imputation by Chained Equations) with
# the PMM method - Predictive Mean Matching


# 1. Select variables for the imputation model
# We include demographic predictors + the target variables.
# This helps MICE find the best "donors" based on age, gender, race, and outcome.
cols_for_imputation <- c("gender", "age", "race", "age_o", "race_o", "match", col_partner)

# 2. Run MICE
# - m=1: We generate 1 complete dataset (sufficient for tree-based models).
# - maxit=5: Number of iterations (5 is standard).
# - method='pmm': Predictive Mean Matching (Guarantees realistic integer values).
# - seed=123: For reproducibility.

# Note: This might take a few seconds/minutes depending on CPU.
mice_result <- mice(dating[, cols_for_imputation], m = 1, maxit = 5, method = 'pmm', seed = 42)

# 3. Extract the completed dataset
completed_data <- complete(mice_result)

# 4. Integrate results back into the main dataset
# We update only the partner rating columns with the imputed values.
dating[col_partner] <- completed_data[col_partner]

summary(dating[col_partner])

na_all_partner <- dating |> 
  filter(if_any(all_of(col_partner), is.na))
dim(na_all_partner)

# I have imputed all the NAs using MICE. I proceed with the analysis


##--------SELF

# "attractive", "sincere", "intelligence", "funny" and "ambition" "referred" to 
# Participant’s self-assessment. I choose to rename them all to "_self" for
# a simpler analysis

dating <- dating %>%
  rename(
    attractive_self = attractive,
    sincere_self = sincere,
    intelligence_self = intelligence,
    funny_self = funny,
    ambition_self = ambition
  )

colnames(dating)

# Just like "_partner", I believe it refers to a form that participants fill out,
# where they assign a score from 1 to 10 in these 5 characteristics based on their own persona.

col_self <- c("attractive_self", "sincere_self", "intelligence_self",
              "funny_self", "ambition_self")

summary(dating[col_self])

# Yes, it is exactly like "_partner" but obviously it is a self-assessment.
# In fact, it can be noted how the minimum, the median, and the mean are slightly higher.

zeros_check_self <- dating |> 
  filter(if_any(all_of(col_self), ~ . <= 2))
#View(zeros_check_self) # no one gives themselves a zero


# let's examine the NAs (at least one NA in the self columns)
na_self <- dating |> 
  filter(if_any(all_of(col_self), is.na))
dim(na_self)
#View(na_self)

# 42 rows have at least one NA in the self columns. And how many have all NAs in self?
na_self_all <- dating |> 
  filter(if_all(all_of(col_self), is.na))
dim(na_self_all)
#View(na_self_all)

# Same number of rows. There are no rows with partial NAs in those columns.
# They have NAs in all self columns. They concern 3 individuals:
# - F 26 European/Caucasian-American
# - M 29 European/Caucasian-American
# - F 25 Latino/Hispanic American

# These three people did not fill in the self-assessments. All 3 of them
# chose to see a person met at the speed date again (match=1),
# so it seems likely to be a personal choice not to fill in the section.

# How many match=1 and how many match=0 among those who have all NAs in self?

na_self_all_1 <- dating |> 
  filter(if_all(all_of(col_self), is.na)) |> 
  filter(match==1) 
dim(na_self_all_1) #15 righe

na_self_all_0 <- dating |> 
  filter(if_all(all_of(col_self), is.na)) |> 
  filter(match==0)
dim(na_self_all_0) #27 righe

# I choose to impute these values as in the previous section (_partner).
# previously I only did it when match=0 because I only had one data point with
# match=1 and I preferred to impute it with the mean. Now I have 15 and 27 rows, so I use
# MICE with the PMM method for both

# Let's perform the imputation.
# NOTE: We pass the entire 'dating' dataset to MICE.
# It is essential not to pass only the columns with NAs, because the algorithm must use
# the correlations with the other variables (age, gender, match, etc.) to estimate the values.

# m=1: We generate a single complete dataset (sufficient for examination purposes)
# maxit=5: Number of iterations
# seed=42
imp_result <- mice(dating, method = 'pmm', m = 1, maxit = 5, seed = 123, print = FALSE)

# We replace the original dataset with the completed one
dating <- complete(imp_result)

# Let's check if there are still NAs in the self columns
sum(is.na(dating[col_self])) 
# It should return 0

# With summary, we can see that the distribution has not been distorted
summary(dating[col_self])


##--------interests_correlate

# This variable is referred to the correlation between participant’s and 
# partner’s interests.

# I wonder how it is calculated.

dating |> 
  select(interests_correlate) |> 
  summary()

# how many NAs are there?
dating |> 
  filter(is.na(interests_correlate)) |> 
  nrow()

# I believe it is the Pearson correlation index, reported on a scale from -1 to 1.
# It exactly reflects what I see in the distribution.

# "How similar are we in what we look for in a partner?"
# The variables to use: (Participant vs Partner)

# What I am looking for (Participant Priorities):
# attractive_important
# sincere_important
# intellicence_important
# funny_important
# ambtition_important
# shared_interests_important

# What HE/SHE is looking for (Partner Priorities):
# pref_o_attractive
# pref_o_sincere
# pref_o_intelligence
# pref_o_funny
# pref_o_ambitious
# pref_o_shared_interests

# Calculating the similarity between what the Participant looks for and what 
# the Partner looks for. High correlation = Shared Values/Priorities.

# 1. Define the two vectors of variables
my_priorities <- c("attractive_important", "sincere_important", "intellicence_important",
                   "funny_important", "ambtition_important", "shared_interests_important")

partner_priorities <- c("pref_o_attractive", "pref_o_sincere", "pref_o_intelligence",
                        "pref_o_funny", "pref_o_ambitious", "pref_o_shared_interests")

# We create a new temporary dataset just for this calculation to keep it clean.
# We use pmap_dbl to iterate over each row and calculate cor(x, y).

new_dataset_correlation <- dating |> 
  transmute(
    priorities_correlation = pmap_dbl(list(
      
      attractive_important, sincere_important, intellicence_important,
      funny_important, ambtition_important, shared_interests_important,
      
      pref_o_attractive, pref_o_sincere, pref_o_intelligence,
      pref_o_funny, pref_o_ambitious, pref_o_shared_interests
    ),
    function(...) {
      vals <- c(...)
      vec1 <- vals[1:6]
      vec2 <- vals[7:12]
      if(sd(vec1) == 0 || sd(vec2) == 0) {
        return(0)
      } else {
        return(cor(vec1, vec2, method = "pearson"))
      }
    }
    )
  )

#Histogram to see distribution
hist(new_dataset_correlation$priorities_correlation, 
     col = "lightblue", border = "white")


#Histogram of original interests_correlate to see distribution
hist(dating$interests_correlate,
     col = "lightblue", border = "white")


# Are these distributions identical or very similar?
# To determine if the distributions of Pearson correlation indices
# come from the same generating population, I try a non-parametric approach
# using the two-sample Kolmogorov-Smirnov (K-S) test.


# Execution of the two-sample Kolmogorov-Smirnov Test
# H0 (Null Hypothesis): The two distributions are identical
test_result <- ks.test(new_dataset_correlation$priorities_correlation, 
                       dating$interests_correlate)
print(test_result)

# p-value significantly lower than 0.05, so the two distributions are not identical

# Reverse Engineering FAILED. Perhaps because we are referring to interests_correlate
# rather than priorities_correlation (so the same values)

# Since I don't have data on interests, I cannot reconstruct these data personally.
# We'll take them as they are. I have the complete data, I have no NAs. Everything is going as it should.


##--------match

# Before moving on to plots and analyses, I check the data type of match.
class(dating$match)

#Convert to factor
dating$match <- as.factor(dating$match)

class(dating$match)
#now is a factor

table(dating$match)

# Di seguito alcuni grafici e analisi


# EXPLORATORY DATA ANALYSIS -----------------------------------------------

summary(dating)
#View(dating)

# gender
# age
# race
# pref_ 
# _important
# _partner
# _self
# interests_correlate
# match

#----------QUESTION
# It is not possible to analyze using tools such as mean and variance because,
# since this is a speed dating dataset where each person appears multiple times
# as a participant, we would fall into the phenomenon of Pseudoreplication.

# It is therefore necessary to create a "unique_participants" dataset to analyze the variables:
# - gender
# - age
# - race
# - race_o
# - _self
# - _important

# The rest of the variables, namely those identifying the match, are analyzed
# on the "dating" dataset:

# - match
# - _partner
# - differences between age-age_o and race-race_o
# - pref_

# I then proceed to create the dataset of unique participants

# assumption 1: the _important columns (how important the participant considers a 
# given physical or behavioral characteristic) must never change their values,
# as if they were filled out only once before the evening and are
# independent of the dates

# assumption 2: the _self columns (score the participant gives to themselves for a 
# given physical or behavioral characteristic) must never change their values,
# as if they were filled out only once before the evening and are
# independent of the dates

unique_participants <- dating |> 
  group_by(gender, age, race, 
           attractive_important, sincere_important, intellicence_important, 
           funny_important, ambtition_important, shared_interests_important, 
           attractive_self, sincere_self, intelligence_self, funny_self,
           ambition_self) |> 
  slice(1) |> # Takes only the first row for each unique person
  ungroup()

#View(unique_participants)
#nrow(unique_participants)

#----_GENDER

ggplot(unique_participants, aes(x = gender, fill = gender)) + 
  geom_bar()

# The dataset is perfectly balanced in the "gender" variable. This might suggest
# that all participants attended a meeting with the declared opposite sex
# (women with men and men with women)

#-----AGE

ggplot(unique_participants, aes(x=gender, y=age, fill=gender)) +
  geom_boxplot() +
  labs(title="Distribuzione dell'Età per Genere")

# Men are slightly older than women; this frequently happens 
# in speed dating

ggplot(unique_participants, aes(x=race, y=age, fill=race)) +
  geom_boxplot() +
  labs(title="Distribuzione dell'Età per Etnia")

ggplot(unique_participants, aes(x=age, fill=race)) +
  geom_density(alpha=0.5) +
  labs(title = "Distribuzione dell'Età per Etnia")

# The age distribution is quite homogeneous in the sample. The median age is
# around 26 years across all demographic groups

# How many people per ethnicity?

ggplot(unique_participants, aes(x=race, fill=race)) +
  geom_bar() +
  labs(title = "Numero di partecipanti per Etnia")

ggplot(unique_participants, aes(x=race, fill=gender)) +
  geom_bar(position = "dodge") +
  labs(title = "Numero di partecipanti per Etnia suddivisi in F e M") 

# The dataset is quite unbalanced towards a sample of 
# European/Caucasian-American ethnicity. Furthermore, the number of F and M is slightly 
# unbalanced in favor of F in all ethnicities except European/Caucasian-American 
# and Other


# ---- Who gives themselves a higher score (self) between men and women?

# variables: attractive_self, sincere_self, intelligence_self, funny_self, ambition_self  

# Who feels cooler?

ggplot(unique_participants, aes(x=gender, y=attractive_self, fill=gender)) +
  geom_boxplot() +
  labs(title = "Autovalutazione Attrattività per Genere")

# The analysis shows a shared median for attractiveness in an aesthetic sense between
# men and women, which stands at 7/10. Women tend to have a score
# with less variance compared to men, many of whom define themselves as 6/10.


# Who feels more sincere?

ggplot(unique_participants, aes(x=gender, y=sincere_self, fill=gender)) +
  geom_boxplot() +
  labs(title = "Autovalutazione Sincerità per Genere")

# Women tend to self-evaluate higher in sincerity. The median reaches 9/10,
# for men it is 8/10. Participants tend to consider sincerity 
# toward their partner a distinctive trait.


# Who feels more intelligent?

ggplot(unique_participants, aes(x=gender, y=intelligence_self, fill=gender)) +
  geom_boxplot() +
  labs(title = "Autovalutazione Intelligenza per Genere")

# Surprisingly, the two distributions are identical. They self-evaluate in the
# same way, regardless of gender


# Who feels funnier?

ggplot(unique_participants, aes(x=gender, y=funny_self, fill=gender)) +
  geom_boxplot() +
  labs(title = "Autovalutazione Simpatia per Genere")

# The median for men stands at a score of 9/10 while that of 
# women is 8/10. As if men want to focus more on being funny, 
# considering it a strong trait in themselves.


# Who feels more ambitious?

ggplot(unique_participants, aes(x=gender, y=ambition_self, fill=gender)) +
  geom_boxplot() +
  labs(title = "Autovalutazione Ambizione Personale per Genere")

# Just as with intelligence, the two distributions are identical. They self-evaluate 
# in the same way, regardless of gender


# ---- Who considers characteristic X important (important) and to what extent, between men and women?


# variables: attractive_important, sincere_important, intelligence_important, 
#            funny_important, ambition_important

# Who considers attractiveness more important?

ggplot(unique_participants, aes(x=gender, y=attractive_important, fill=gender)) +
  geom_boxplot() +
  labs(title = "Importanza Attrattività per Genere")

# Analyzing the median for attractiveness in an aesthetic sense between
# men and women, it is easily seen that for men the attractiveness of the
# woman is a very important factor, whereas it is less felt by women.


# Who considers sincerity more important?

ggplot(unique_participants, aes(x=gender, y=sincere_important, fill=gender)) +
  geom_boxplot() +
  labs(title = "Importanza Sincerità per Genere")

# We find the opposite result compared to attractiveness in sincerity,
# where for women the importance is greater than for men


# Who considers intelligence more important?

ggplot(unique_participants, aes(x=gender, y=intellicence_important, fill=gender)) +
  geom_boxplot() +
  labs(title = "Importanza Intelligenza per Genere")

# La mediana tra F e M e' la medesima ma le distribuzioni non sono perfettamente
# sovrapponibili, sono piu' spostate verso un punteggio piu' alto nelle donne
# e verso un punteggio piu' basso negli uomini


# Chi ritiene piu' importante la simpatia?

ggplot(unique_participants, aes(x=gender, y=funny_important, fill=gender)) +
  geom_boxplot() +
  labs(title = "Importanza Simpatia per Genere")

# The median for women is slightly higher and the distribution is more compressed
# toward it.


# Who feels more ambitious?

ggplot(unique_participants, aes(x=gender, y=ambtition_important, fill=gender)) +
  geom_boxplot() +
  labs(title = "Importanza Ambizione Personale per Genere")

# There is a clear difference between the distribution for women and men.
# Women consider ambition a decisive factor in choosing a 
# partner. The same cannot be said for men, with a median of 10/100 
# and a wide tail towards minimal values of ambition.


# ---- How does importance (important) change based on age between men and women?

# Attractiveness
ggplot(unique_participants, aes(x=age, y=attractive_important, color = gender, fill=gender)) +
  geom_smooth(alpha = 0.3) +
  scale_color_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  labs(title = "Importanza Attrattività per Eta'")

# In 20-year-old men, appearance is fundamental; it then tends to drop with 
# age, although it shows a peak at 30, before decreasing again. For 
# women, however, it remains moderate, regardless of age.


# Sincerity
ggplot(unique_participants, aes(x=age, y=sincere_important, color = gender, fill=gender)) +
  geom_smooth(alpha = 0.3) +
  scale_color_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  labs(title = "Importanza Sincerità per Eta'")

# In men, there is a tendency to give more importance to sincerity as 
# age increases. In women, it maintains a high value between 25-35 years 
# (the age when stable relationships are traditionally sought) before 
# dropping sharply after 40; however, there are very few women in that 
# range, so the data is not statistically reliable.


# Intelligence
ggplot(unique_participants, aes(x=age, y=intellicence_important, color = gender, fill=gender)) +
  geom_smooth(alpha = 0.3) +
  scale_color_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  labs(title = "Importanza Intelligenza per Eta'")

# For women, intelligence is slightly more important than for men,
# but remains constant across age groups. For men, it starts from a
# low value under 20 until it reaches a peak around 25, then drops back down
# at 27/28 years old. As if at 23-26 years old one looks for a life partner with important
# characteristics, but at 27-29 other characteristics (like appearance) are prioritized,
# perhaps because of negative experiences with the opposite sex leading to
# a bias in the search


#Funny
ggplot(unique_participants, aes(x=age, y=funny_important, color = gender, fill=gender)) +
  geom_smooth(alpha = 0.3) +
  scale_color_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  labs(title = "Importanza Simpatia per Eta'")

# In women under 20, it is a decisive factor compared to men of the same age.
# However, the values converge in the 23-30 period, with a decline for both in the 27-30 age group.

# Personal Ambition
ggplot(unique_participants, aes(x=age, y=ambtition_important, color = gender, fill=gender)) +
  geom_smooth(alpha = 0.3) +
  scale_color_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  labs(title = "Importanza Ambizione Personale per Eta'")

# Men do not consider personal ambition a decisive factor in the choice
# of a potential partner. For women, however, the value is higher.


# Final Synthesis: What matters most overall?
priorities_long <- unique_participants |> 
  select(gender, ends_with("_important")) |> 
  pivot_longer(cols = ends_with("_important"), names_to = "Feature", values_to = "Score") |> 
  mutate(Feature = gsub("_important", "", Feature))

ggplot(priorities_long, aes(x = reorder(Feature, -Score), y = Score, fill = gender)) +
  geom_boxplot() +
  labs(title = "Gerarchia delle Priorità (Sintesi)", 
       x = "", y = "Punteggio Medio (su 100)") +
  theme_minimal() +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue"))


##-------MATCHING

# We now move on to analyzing the variables in relation to matching

# Who receives more matches between men and women?

dating |> 
  group_by(gender) |> 
  summarise(Match_Rate = mean(as.numeric(as.character(match)))) |> 
  ggplot(aes(x=gender, y=Match_Rate, fill=gender)) + 
  geom_col() +
  labs(title = "Tasso di Successo (Match) per Genere")

# The identical success rate for men and women demonstrates that the variable 
# records the successful pairing (which requires mutual consent from both parties) 
# and not just the preference expressed by a single participant.



# Do matches occur more often between people of the same Ethnicity?

# Let's create the "Same Ethnicity" variable
dating <- dating |> 
  mutate(same_race = ifelse(race == race_o, "Yes", "No"))

dating |> 
  group_by(same_race) |> 
  summarise(Match_Rate = mean(as.numeric(as.character(match)))) |> 
  ggplot(aes(x = same_race, y = Match_Rate, fill = same_race)) +
  geom_col() +
  labs(title = "Tasso di successo tra coppie della stessa etnia vs etnie diverse",
       y = "Probabilità di Match")

# Case of Homophily. Pairs of participants and partners of the same ethnicity tend to
# match more frequently than people of different ethnicities


# Are matches more frequent among those who are the same age?

# Let's calculate the difference (My Age - Partner Age)
dating <- dating |> 
  mutate(age_diff = age - age_o)

# Let's create brackets to make it readable
dating |> 
  mutate(diff_class = cut(age_diff, 
                          breaks = c(-20, -6, -2, 2, 6, 20),
                          labels = c("Partecipante Molto Più Giovane", "Partecipante Più Giovane", 
                                     "Coetanei", "Partecipante Più Vecchio", "Partecipante Molto Più Vecchio"))) |> 
  group_by(gender, diff_class) |> 
  summarise(Match_Rate = mean(as.numeric(as.character(match))), .groups="drop") |> 
  filter(!is.na(diff_class)) |> 
  ggplot(aes(x = diff_class, y = Match_Rate, fill = gender)) +
  geom_col(position = "dodge") +
  coord_flip() + # Rotate
  labs(title = "Successo in base alla differenza di età",
       x = "Differenza Età", y = "Tasso di Match")


# It is clear that same-age couples (range of 2 years plus or minus) 
# work better. Demographic homophily. The trend in a difference of 2 to 6 years 
# is in favor of men. Women say yes to men who are slightly older 
# compared to men saying yes to older women. The trend, however, is reversed: 
# mature women perform better than mature men with much younger partners


# Does having common hobbies and interests really help?

ggplot(dating, aes(x = match, y = interests_correlate, fill = match)) +
  geom_boxplot() +
  labs(title = "Distribuzione della correlazione di interessi per Match")

# Having the same hobbies counts for nothing regarding the match (a classic 
# speed dating result: immediate physical attraction matters more).

#-----Gender and Match

# Who is stricter with their ratings?

dating |> 
  select(gender, ends_with("_partner")) |> 
  pivot_longer(cols = -gender, names_to = "Attribute", values_to = "Score") |> 
  group_by(gender) |> 
  summarise(Average_Score_Given = mean(Score, na.rm = TRUE)) |> 
  ggplot(aes(x = gender, y = Average_Score_Given, fill = gender)) +
  geom_col() +
  coord_cartesian(ylim = c(6, 8)) + # Zoom to see the difference
  labs(title = "Media voti assegnati",
       y = "Voto Medio Dato (Scala 1-10)")

# Women tend to give a lower average score than men


# And broken down by match?

dating |> 
  select(gender, match, ends_with("_partner")) |> 
  pivot_longer(cols = ends_with("_partner"), names_to = "Attribute", values_to = "Score") |> 
  group_by(gender, match) |> 
  summarise(Average_Score_Given = mean(Score, na.rm = TRUE), .groups = "drop") |> 
  ggplot(aes(x = match, y = Average_Score_Given, fill = gender)) +
  geom_col(position = "dodge") +
  coord_cartesian(ylim = c(5, 9)) +
  labs(title = "Media voti assegnati: Match vs No-Match",
       x = "Esito (0 = No Match, 1 = Match)",
       y = "Voto Medio Complessivo") +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue"))

# Women are stricter than men only when they reject


####------Partner and Match

# Ratings and Match, what drives the choice?

# 1. Prepare Data (Long Format for Faceted Plotting)
ratings_analysis <- dating |> 
  select(match, attractive_partner, sincere_partner, intelligence_partner, 
         funny_partner, ambition_partner) |> 
  pivot_longer(cols = -match, names_to = "Attribute", values_to = "Score") |> 
  mutate(Attribute = gsub("_partner", "", Attribute))

ggplot(ratings_analysis, aes(x = Attribute, y = Score, fill = match)) +
  geom_boxplot() +
  labs(title = "Confronto voti dati nei casi di Match vs No-Match",
       y = "Voto Assegnato (1-10)",
       x = "Caratteristica") +
  theme_minimal() +
  scale_fill_manual(values = c("0" = "gray", "1" = "gold")) 

# As we might have expected. The characteristics driving the choice are appearance, 
# funniness, intelligence, and sincerity. These data are not divided between F and M, 
# only between match=1 and match=0. Ambition is the only factor that appears 
# irrelevant in the analysis.

# Now let's analyze the scores with match=1 broken down by M and F

ratings_analysis_gender <- dating |> 
  select(gender, match, attractive_partner, sincere_partner, intelligence_partner, 
         funny_partner, ambition_partner) |> 
  filter(match == "1") |> 
  pivot_longer(cols = ends_with("_partner"), names_to = "Attribute", values_to = "Score") |> 
  mutate(Attribute = gsub("_partner", "", Attribute))

ggplot(ratings_analysis_gender, aes(x = Attribute, y = Score, fill = gender)) +
  geom_boxplot() +
  labs(title = "Qualità decisive per match=1: Uomini vs Donne",
       y = "Voto Assegnato (1-10)",
       x = "Caratteristica") +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  theme_minimal()

# To say YES, women require a certain level of personal ambition 
# and funniness in men compared to when the selection is made by men. For appearance, 
# it is the opposite. Other characteristics remain indifferent for both men and women. 
# In summary, male success is strongly correlated with perceived ambition and 
# funniness, while female success depends more on physical attractiveness 
# as judged by the partner.


# Conversely (match=0), does the opposite happen?

ratings_analysis_gender0 <- dating |> 
  select(gender, match, attractive_partner, sincere_partner, intelligence_partner, 
         funny_partner, ambition_partner) |> 
  filter(match == "0") |> 
  pivot_longer(cols = ends_with("_partner"), names_to = "Attribute", values_to = "Score") |> 
  mutate(Attribute = gsub("_partner", "", Attribute))

ggplot(ratings_analysis_gender0, aes(x = Attribute, y = Score, fill = gender)) +
  geom_boxplot() +
  labs(title = "Qualità decisive per match=0: Uomini vs Donne",
       y = "Voto Assegnato (1-10)",
       x = "Caratteristica") +
  scale_fill_manual(values = c("F" = "salmon", "M" = "steelblue")) +
  theme_minimal()

# Both men and women tend to reject based on all characteristics 
# regardless, except for ambition. Women tend to see more 
# ambition in men than men see in women. 
# Perhaps men simply do not notice female ambition if they are 
# not interested. Furthermore, there is a tendency to reject based on average ratings (6). 
# The specter of a society that aims for excellence.

#View(dating) # same_race and age_diff are still present

dating <- dating |> 
  select(-same_race, -age_diff)

str(dating)

dating <- dating |> 
  select(-...1) # Removing the ...1 column, as it is useless for the modeling part


# CLASSIFICATION MODELING -------------------------------------------------

# We have reached the modeling phase. For this dataset, I will first implement 
# a Decision Tree and subsequently a Random Forest to observe the 
# improvement in performance metrics.

table(dating$match)

# The dataset is approximately 80% labeled as match=0 and 20% as match=1. For 
# a classification problem of this type, the model will likely tend 
# to favor "No Match," but I do not consider it essential to apply 
# data augmentation techniques (oversampling, downsampling, etc.).

class(dating$match)

set.seed(42)

# It is time to split the data into train and test sets. The traditional method 
# uses the sample() function, which randomly selects X% of the data for 
# training from the dataset. However, I want to preserve the ratio between 
# match=1 and match=0. Therefore, I will use the createDataPartition method 
# from the caret package, which is a stratified sampling technique.

train_index <- createDataPartition(dating$match, p = 0.7, list = FALSE)

# I have split the dataset into training and test sets at a 70/30 ratio, 
# as explicitly required by the professor in the exam instructions.

train_set <- dating[train_index, ]
test_set  <- dating[-train_index, ]

# Checking the dimensions
dim(train_set)
dim(test_set)

# Model training phase. This is a Decision Tree classifier with cp=0.001.
# cp is the complexity parameter.

tree_model <- rpart(match ~ ., 
                    data = train_set, 
                    method = "class",
                    cp = 0.001)

# Plot the tree
rpart.plot(tree_model, 
           extra = 106,
           box.palette = "GnBu",
           branch.lty = 3,
           shadow.col = "gray", 
           nn = TRUE)

# Given the high cp, the model builds a rather deep tree. We now move 
# to the pruning phase, where the branches are "trimmed."

##--PRUNING

# Let's analyze the complexity plot
printcp(tree_model)
plotcp(tree_model)

# Find the CP associated with the minimum error
optimal_cp <- tree_model$cptable[which.min(tree_model$cptable[,"xerror"]), "CP"]

# Print the optimal value
print(paste("Il CP ottimale è:", optimal_cp))
# The Optmial CP os: 0.00530222693531283

# Perform Pruning
pruned_tree <- prune(tree_model, cp = optimal_cp)

# # Plot the pruned tree (it will be legible and attractive)
rpart.plot(pruned_tree, 
           extra = 106,
           box.palette = "GnBu",
           branch.lty = 3,
           shadow.col = "gray", 
           nn = TRUE)

# The pruning was too aggressive and pruned the entire tree. Now, a 
# strategy could be to force the tree to give more importance to Matches. 
# We use the parms = list(prior) parameter to pretend that the data is 
# balanced (50% Match, 50% No Match).

## Retraining

# Training a NEW balanced model
tree_model_balanced <- rpart(match ~ ., 
                             data = train_set, 
                             method = "class",
                             cp = 0.005,
                             parms = list(prior = c(0.5, 0.5))) # stanard in this case are 0.84 and 0.16

# Disegniamo questo nuovo albero
rpart.plot(tree_model_balanced, 
           extra = 106,
           box.palette = "GnBu",
           branch.lty = 3,
           shadow.col = "gray", 
           nn = TRUE,
           main = "Decision Tree Bilanciato (con priors 50/50)")

printcp(tree_model_balanced)
plotcp(tree_model_balanced)

# --- DECISION TREE VALIDATION ---

# Making predictions on the Test Set
pred_tree <- predict(tree_model_balanced, test_set, type = "class")

# Confusion Matrix
conf_matrix_tree <- confusionMatrix(pred_tree, test_set$match, positive = "1")
print(conf_matrix_tree)
# Accuracy 0.6022
# Sensitivity : 0.7320          
# Specificity : 0.5768

precision_tree <- conf_matrix_tree$byClass['Precision']
recall_tree    <- conf_matrix_tree$byClass['Sensitivity']

f1_tree <- 2 * ((precision_tree * recall_tree) / (precision_tree + recall_tree))

cat("L'F1 Score e' pari a: ", round(f1_tree, 3))
# The F1 Score is: 0.376

# The Decision Tree is unsuitable for this type of data if the goal is to reach a high 
# F1 score. Certainly, the Random Forest, by its algorithmic nature, will yield a better result.


# RANDOM FOREST ----

# Here too, I initially choose not to apply any balancing techniques (or tricks).

set.seed(42)

rf_model <- randomForest(match ~ ., 
                         data = train_set, 
                         ntree = 500, 
                         importance = TRUE)

print(rf_model)

#Validation on test set
pred_rf <- predict(rf_model, test_set)

#Confuion Matrix
conf_matrix_rf <- confusionMatrix(pred_rf, test_set$match, positive = "1")
print(conf_matrix_rf)

# Accuracy : 0.8378
# Sensitivity : 0.06948         
# Specificity : 0.98788    

# The model is a disaster. Despite maintaining high accuracy, the sensitivity is only 6%.
# This means that out of 100 dates where we expected a match, the model only identifies 6,
# missing 94. It is heavily biased toward predicting "No."

# Let's try another approach

# 1. Count the matches (the minority class)
n_match <- sum(train_set$match == "1")

# 2. Defining the balanced sampling
# We tell the model: "Train on an equal number of Matches and No-Matches"
sampsize_vector <- c("0" = n_match, "1" = n_match)


# 3. Training with balancing
rf_model_bal <- randomForest(match ~ ., 
                             data = train_set, 
                             ntree = 500, 
                             importance = TRUE,
                             sampsize = sampsize_vector) 

# 4. Validation
pred_rf_bal <- predict(rf_model_bal, test_set)
conf_matrix_rf_bal <- confusionMatrix(pred_rf_bal, test_set$match, positive = "1")

print(conf_matrix_rf_bal)

# 5. Standard vs Bilanciato
sens_bal <- conf_matrix_rf_bal$byClass['Sensitivity']
acc_bal  <- conf_matrix_rf_bal$overall['Accuracy']

cat("\n--- PRIMA E DOPO ---\n")
cat("Sensitivity Standard:  ", 0.067, "\n")
cat("Sensitivity Optimized: ", round(sens_bal, 3), "\n")

#  Accuracy : 0.7762
# Sensitivity : 0.56576         
# Specificity : 0.81726

precision_rf_bal <- conf_matrix_rf_bal$byClass['Precision']
recall_rf_bal    <- conf_matrix_rf_bal$byClass['Sensitivity']

f1_rf_bal <- 2 * ((precision_rf_bal * recall_rf_bal) / (precision_rf_bal + recall_rf_bal))

cat("L'F1 Score del RF Balanced e' pari a: ", round(f1_rf_bal, 4))

# Variable importance plot (bilanced rf)

varImpPlot(rf_model_bal, 
           main = "Importanza delle variabili nel Random Forest Bilanciato",
           n.var = 10,
           pch = 19)

# The balanced Random Forest model achieves excellent Specificity (83%) and good Sensitivity (55%). 
# The variable importance analysis shows that, despite stated preferences (_important) or 
# demographic characteristics, success in Speed Dating is driven almost exclusively by 
# the subjective perception of Likability and Physical Attraction during the encounter.






