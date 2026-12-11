library(dplyr)
library(ggplot2)

#### LOAD ALL SUBJECTS ####
files = list.files(path = 'stroop_data', pattern = '.csv')
grepl('subject', files)
df = data.frame()
for (file in files) {
  df_subject = read.csv(file.path('stroop_data', file))
  df = rbind(df, df_subject)
}

#### COUNT SUBJECTS AND CONDITIONS ####
n_subjects = length(table(df$subject))
n_conditions = length(table(df$condition))
n_subjects
n_conditions

#### MISSING VALUES ####
df |>
  summarise(
    missing_RT = sum(is.na(RT)),
    percent_missing = mean(is.na(RT)) * 100
  )

#### CONGRUENT CONDITION ####
df |>
  filter(condition == 'congruent') |>
  ggplot(aes(x = RT)) +
  geom_histogram(bins = 30) +
  labs(
    title = 'Congruent condition',
    x = 'Reaction time',
    y = 'Frequency'
  )

#### INCONGRUENT CONDITION ####
df |>
  filter(condition == 'incongruent') |>
  ggplot(aes(x = RT)) +
  geom_histogram(bins = 30) +
  labs(
    title = 'Incongruent condition',
    x = 'Reaction time',
    y = 'Frequency'
  )

#### PART B - OUTLIERS ####
#### OUTLIER FUNCTION ####
find_outliers = function(rt) {
  mean_rt = mean(rt, na.rm = TRUE)
  sd_rt = sd(rt, na.rm = TRUE)
  outliers = c()
  for (i in rt) {
    if (is.na(i)) {
      outliers = c(outliers, NA)
    } else if (i > mean_rt + 2 * sd_rt) {
      outliers = c(outliers, TRUE)
    } else {
      outliers = c(outliers, FALSE)
    }
  }
  return(outliers)
}

#### FIND OUTLIERS FOR ALL SUBJECTS ####
subjects = unique(df$subject)
all_outliers = c()
for (subject in subjects) {
  subject_rt = df$RT[df$subject == subject]
  subject_outliers = find_outliers(subject_rt)
  all_outliers = c(all_outliers, subject_outliers)
}
df$outliers = all_outliers
View(df)
table(df$outliers)

#### PART C - DATA PRESENTATION ####
#### COUNT OUTLIERS FOR EACH SUBJECT ####
for (subject in subjects) {
  subject_outliers = df$outliers[df$subject == subject]
  n_outliers = sum(subject_outliers, na.rm = TRUE)
  print(subject)
  print(n_outliers)
}

#### REMOVE OUTLIERS ####
df_clean = df |>
  filter(outliers == FALSE)

#### CONGRUENT CONDITION AFTER CLEANING ####
df_clean |>
  filter(condition == 'congruent') |>
  ggplot(aes(x = RT)) +
  geom_histogram(bins = 30) +
  labs(
    title = 'Congruent condition after cleaning',
    x = 'Reaction time',
    y = 'Frequency'
  )

#### INCONGRUENT CONDITION AFTER CLEANING ####
df_clean |>
  filter(condition == 'incongruent') |>
  ggplot(aes(x = RT)) +
  geom_histogram(bins = 30) +
  labs(
    title = 'Incongruent condition after cleaning',
    x = 'Reaction time',
    y = 'Frequency'
  )