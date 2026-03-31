#remove all the variable stored previously

rm(list = ls())

#install packages and load library

install.packages(c("tidyverse", "Hmisc", "dplyr", "ggplot2"))

library(dplyr)

library(Hmisc)

library(ggplot2)

#import

data <- read.csv("C:/Users/Sarraj/Desktop/UoD/AC50002 - Programming languages for Data Engineering ( SEM 1 2425 )/assignment-2024/R assignment/covid_R/COVID19_line_list_data.csv")

#viewing the data and prepare it for cleaning/After reviewing the data it was interesting to know why the men percentage was higher!! And The age of Dead.

describe(data)

#cleaning data

data <- data %>% rename(visiting_Wuhan = visiting.Wuhan)

data$age <- as.numeric(as.character(data$age))

data$death_clean <- as.integer(data$death != 0)

data$visiting_Wuhan_clean <- as.integer(data$visiting_Wuhan != 0)

data$recovered_clean <- as.integer(data$recovered != 0)

data_filtered <- data %>% filter(!is.na(age) & !is.na(gender))

# Group by country
death_by_country <- data %>%
  filter(death_clean == 1) %>%
  group_by(country) %>%
  summarise(death_count = n()) %>%
  mutate(percentage = (death_count / sum(death_count)) * 100)

# Bar plot showing the number of deaths per country
ggplot(death_by_country, aes(x = reorder(country, -death_count), y = death_count, fill = country)) +
  geom_bar(stat = "identity", show.legend = FALSE) +
  labs(
    title = "Number of Deaths by Country",
    x = "Country",
    y = "Number of Deaths"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )



#########################################################################################################

#statistics for have insight for the data

#Death rate trying to have better insight for the death rate

death_rate <-sum(data$death_clean)/nrow(data)

cat("Death rate:", death_rate, "%\n")

#compare with other pandemic (making table)

death_data <- data.frame(
  
  Disease = c("COVID-19", "Seasonal Flu", "Spanish Flu"),
  
  Death_Rate = c(death_rate, 0.1, 2.5)
  
)

ggplot(death_data, aes(x = "", y = Death_Rate, fill = Disease)) +
  
  geom_bar(stat = "identity", width = 1) +
  
  coord_polar("y", start = 0) +
  
  labs(title = "Comparison of Death Rates") +
  
  theme_void()

#AGE statistics effect of the various on the alder people.

dead <- subset(data, death_clean == 1)

alive <- subset(data, death_clean == 0)

# Calculate mean ages

mean_dead_age <- mean(dead$age, na.rm = TRUE) #na.rm just to ignore the

mean_alive_age <- mean(alive$age, na.rm = TRUE) #na.rm just to ignore the

cat("Mean age of deceased:", mean_dead_age, "\n")

cat("Mean age of alive individuals:", mean_alive_age, "\n")

# Statistical test(accepting or reject the Data)If p-value <0.05 we reject null hypothesis (pass)

age_ttest <- t.test(alive$age, dead$age, alternative = "two.sided", conf.level = 0.95)

print(age_ttest)

# Age group categorization

data <- data %>%
  
  mutate(age_group = case_when(
    
    age <= 17 ~ "Children (Age 0-17)",
    
    age >= 18 & age <= 64 ~ "Adults (Age 18-64)",
    
    age >= 65 ~ "Elderly (Age >= 65)",
    
    TRUE ~ "Unknown"
    
  ))

# Plot age groups

ggplot(data, aes(x = age_group)) +
  
  geom_bar(fill = "skyblue") +
  
  labs(title = "Age Group for Death", x = "Age Group", y = "Death Count") +
  
  theme_minimal()

#Gender statistics effect of the various on gender.

man <- subset(data, gender == "male" & !is.na(death_clean))

woman <- subset(data, gender == "female" & !is.na(death_clean))

# Calculate mean death rates by gender

mean_men_death <- mean(man$death_clean, na.rm = TRUE)

mean_women_death <- mean(woman$death_clean, na.rm = TRUE)

cat("Mean death rate for men:", mean_men_death, "\n")

cat("Mean death rate for women:", mean_women_death, "\n")

# Statistical test (pass)

gender_ttest <- t.test(man$death_clean, woman$death_clean, alternative = "two.sided", conf.level = 0.95)

print(gender_ttest)

# Plot gender-wise death counts

death_by_gender <- data %>%
  
  filter(death_clean == 1) %>%
  
  group_by(gender) %>%
  
  summarise(death_count = n()) %>%
  
  mutate(percentage = (death_count / sum(death_count)) * 100)

ggplot(death_by_gender, aes(x = factor(gender), y = death_count, fill = factor(gender))) +
  
  geom_bar(stat = "identity") +
  
  labs(title = "Number of Deaths by Gender", x = "Gender", y = "Number of Deaths") +
  
  scale_x_discrete(labels = c("female" = "Female", "male" = "Male")) +
  
  theme_minimal()

#Purpose: Analyze age and gender distribution.

# Remove rows with missing values in age or gender before analysis

data_filtered <- data %>%
  
  filter(!is.na(age) & !is.na(gender)) # Filter out rows with NA in age or gender

# Grouping data by age range and gender

data_filtered <- data_filtered %>%
  
  mutate(age_group = cut(
    
    age,
    
    breaks = seq(0, max(age, na.rm = TRUE) + 10, by = 10),
    
    right = FALSE,
    
    labels = paste(
      
      seq(0, max(age, na.rm = TRUE), by = 10),
      
      seq(9, max(age, na.rm = TRUE) + 9, by = 10),
      
      sep = "-"
      
    )
    
  ))

# Group by age group and gender, count occurrences

age_gender_group <- data_filtered %>%
  
  group_by(age_group, gender) %>%
  
  summarise(frequency = n(), .groups = 'drop') %>%
  
  arrange(age_group, gender)

# View the summarized data

print(age_gender_group)

# Plot the frequency distribution by age group and gender

ggplot(age_gender_group, aes(x = age_group, y = frequency, fill = factor(gender))) +
  
  geom_bar(stat = "identity", position = "dodge") +
  
  labs(
    
    title = "Age Group and Gender Distribution",
    
    x = "Age Group",
    
    y = "Frequency",
    
    fill = "Gender"
    
  ) +
  
  theme_minimal()

#Verification of the Results

# Calculate total number of entries

total_people <- nrow(data_filtered)

# Count women/woman

total_women <- sum(data_filtered$gender == "female")

total_men <- sum(data_filtered$gender == "male")

percent_women <- (total_women / total_people) * 100

cat("Percentage of women in the sample:", percent_women, "%\n")

percent_men <- (total_men / total_people) * 100

cat("Percentage of men in the sample:", percent_women, "%\n")

recovered_women <- sum(data_filtered$gender == "female" & data_filtered$recovered_clean == 1)

percent_recovered_women <- (recovered_women / total_women) * 100

cat("Percentage of recovered women:", percent_recovered_women, "%\n")

recovered_men <- sum(data_filtered$gender == "male" & data_filtered$recovered_clean == 1)

percent_recovered_men <- (recovered_men / total_men) * 100

cat("Percentage of recovered men:", percent_recovered_men, "%\n")

# Men and women visiting Wuhan

men_visiting_wuhan <- sum(data_filtered$gender == "male" & data_filtered$visiting_Wuhan_clean == 1)

women_visiting_wuhan <- sum(data_filtered$gender == "female" & data_filtered$visiting_Wuhan_clean == 1)

cat("Number of men visiting Wuhan:", men_visiting_wuhan, "\n")

cat("Number of women visiting Wuhan:", women_visiting_wuhan, "\n")

# Deaths and recoveries among Wuhan visitors

wuhan_deaths <- data_filtered %>% filter(visiting_Wuhan_clean == 1, death_clean == 1)

wuhan_recovered <- data_filtered %>% filter(visiting_Wuhan_clean == 1, recovered_clean == 1)

percent_death_wuhan <- (nrow(wuhan_deaths) / nrow(data_filtered %>% filter(visiting_Wuhan_clean == 1))) * 100

percent_recovered_wuhan <- (nrow(wuhan_recovered) / nrow(data_filtered %>% filter(visiting_Wuhan_clean == 1))) * 100

cat("Percentage of deaths among Wuhan visitors:", percent_death_wuhan, "%\n")

cat("Percentage of recoveries among Wuhan visitors:", percent_recovered_wuhan, "%\n")
