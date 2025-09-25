library(titanic)
library(dplyr)
library(ggplot2)
library(broom)

data("titanic_train", package = "titanic")
my_data <- titanic_train

head(my_data)
str(my_data)
summary(my_data)


colSums(is.na(my_data))

clean_data <- my_data %>% filter(!is.na(Age))

colSums(is.na(clean_data))

clean_data <- clean_data %>%
  mutate(
    Survived_Cat = as.factor(ifelse(Survived == 1, "Yes", "No")),
    Pclass = as.factor(Pclass),
    Sex = as.factor(Sex)
  )

str(clean_data)
clean_data %>% group_by(Survived_Cat) %>%
  summarise(
    Count = n(),
    Mean_Age = mean(Age),
    Median_Age = median(Age),
    Std_Dev_Age = sd(Age)
  )

table(clean_data$Survived_Cat, clean_data$Sex)
table(clean_data$Survived_Cat, clean_data$Pclass)

prop.table(table(clean_data$Sex, clean_data$Survived_Cat), margin = 1)

ggplot(clean_data, aes(x = Sex, fill = Survived_Cat)) +
  geom_bar(position = "fill") +
  labs(y = "Proportion", title = "Proportion of Survival by Sex")

ggplot(clean_data, aes(x = Pclass, fill = Survived_Cat)) +
  geom_bar(position = "fill") +
  labs(y = "Proportion", title = "Proportion of Survival by Passenger Class")

ggplot(clean_data, aes(x = Survived_Cat, y = Age)) +
  geom_boxplot() +
  labs(title = "Age Distribution by Survival Status")
chisq_test_sex <- chisq.test(clean_data$Sex, clean_data$Survived_Cat)
chisq_test_sex$expected
chisq_test_sex

chisq_test_class <- chisq.test(clean_data$Pclass, clean_data$Survived_Cat)
chisq_test_class$expected
chisq_test_class

var.test(Age ~ Survived_Cat, data = clean_data)

t_test_age <- t.test(Age ~ Survived_Cat, data = clean_data)
t_test_age
