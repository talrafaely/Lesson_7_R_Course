#R COURSE FOR BEGINNERS
#Week 5
#Tal, 209844398
###DATA

#1. loading files and creating one data frame
files = list.files(path = "~/Lesson_6/26fdccfe-stroop_data.zip\stroop_data")

files_names = dir("data", full.names = TRUE)
df = data.frame()
num_subjects = 0

for (file in files_names) {
  temp = read.csv(file)
  df = rbind(df, temp)
  num_subjects = num_subjects + 1
}

unique(df$condition)

num_na_rt = sum(is.na(df$rt))
num_rt = sum(df$rt)
precentage_na_rt = num_na_rt / num_rt

hist(df$rt[df$condition == "congruent"])
hist(df$rt[df$condition == "incongruent"])

#2. cleaning data
outliers = function(rt) {
    mean_rt = mean(rt)
    sd_rt = sd(rt)
    outcome = ifelse(rt > (mean_rt + 2 * sd_rt), TRUE, FALSE)
    return(outcome)
}

subject_vec = c()
for(subject in unique(df$subject)) {
  subject_outliers = outliers(df$rt[subject == df$subject])
  subject_vec = c(subject_vec, subject_outliers)
}

df$outliers = subject_vec

#3. displaying data
for(subject in unique(df$subject)) {
  sum_outliers = sum(df$outliers[subject == df$subject])
  print(sum_outliers)
}

hist(df$rt[df$condition == "congruent" &  df$outliers == FALSE])
hist(df$rt[df$condition == "incongruent" &  df$outliers == FALSE])

  