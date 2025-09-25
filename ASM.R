#LOADING THE DATA

library(readr)
# Unzip the file
unzip("C:/Users/User/Downloads/archive (6).zip", exdir = "C:/Users/User/Downloads/archive6")

# List the files inside
list.files("C:/Users/User/Downloads/archive6")

#loading the csv
df <- read_csv("C:/Users/User/Downloads/archive6/Maternal Health Risk Data Set.csv")
head(df)


#DATA PREPROCESSING AND CLEANING

dim(df)   
str(df)     
summary(df)

#checking duplicates and removing them
sum(duplicated(df)) 
df <- df[!duplicated(df),]

#outlier detection
boxplot(df$SystolicBP, main="Systolic BP")
boxplot(df$DiastolicBP, main="Diastolic BP")

#DESCRIPTIVE STATISTICS

#frequency table for categorical columns
table(df$RiskLevel)
prop.table(table(df$RiskLevel))

library(ggplot2)

#Visualisation 

# Histogram for Age
ggplot(df, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "skyblue",colour="black")+
  labs(
    title = "Distribution of Maternal Age",
    x = "Age (years)",
    y = "count of mothers",
  )

#box plots for other numeric variables
ggplot(df, aes(y = Age)) + geom_boxplot(fill = "skyblue") + labs(title = "Boxplot of Age")
ggplot(df, aes(y = HeartRate)) + geom_boxplot(fill = "coral") + labs(title = "Boxplot of heart rate")
ggplot(df, aes(y=BS)) + geom_boxplot(fill = "lightcoral") + labs(title = "Boxplot of BS")


#correlation matrix with visualisation
library(corrplot)

# Select numeric variables
numeric_vars <- df[, sapply(df, is.numeric)]

# Compute correlation matrix, plot
cor_matrix <- cor(numeric_vars, use = "complete.obs")
corrplot(cor_matrix,
         method = "circle",   
         type = "upper",        
         tl.col = "black",        
         tl.srt = 45,           
         title = "Correlation Matrix of Maternal Health Variables",
         mar = c(0,0,2,0))      

#For numeric variables
# Mean, median, standard deviation  for all numeric columns
sapply(df[, sapply(df, is.numeric)], mean)
sapply(df[, sapply(df, is.numeric)], median)
sapply(df[, sapply(df, is.numeric)], sd)

# Range (min, max)
sapply(df[, sapply(df, is.numeric)], range)

#grouped descriptive statistics by risk level
library(dplyr)

df %>%
  group_by(RiskLevel) %>%
  summarise(
    mean_age = mean(Age, na.rm=TRUE),
    mean_sbp = mean(SystolicBP, na.rm=TRUE),
    mean_dbp = mean(DiastolicBP, na.rm=TRUE),
    mean_bs = mean(BS, na.rm=TRUE),
    mean_temp = mean(BodyTemp, na.rm=TRUE),
    mean_hr = mean(HeartRate, na.rm=TRUE),
    count = n()
  )

#Risk level distribution visualisation
ggplot(df, aes(x = RiskLevel)) +
  geom_bar(fill="lightgreen") +
  geom_text(stat='count', aes(label=..count..), vjust=-0.5) +
  labs(title="Distribution of Maternal Risk Levels",
       x="Risk Level", y="Number of Cases")


#measure of shape(skewness and kurtosis)
library(moments)

numeric_vars <- df[, sapply(df, is.numeric)]
sapply(numeric_vars, skewness, na.rm = TRUE)
sapply(numeric_vars, kurtosis, na.rm = TRUE)


#measure of spread
#IQR for all numeric columns 
numeric_vars <- df[, sapply(df, is.numeric)]

iqr_summary <- apply(numeric_vars, 2, IQR, na.rm = TRUE)
iqr_summary

#variance
sapply(numeric_vars, var, na.rm = TRUE)
#Comparing variance across all risk levels with systolic bp
df %>%
  group_by(RiskLevel) %>%
  summarise(across(where(is.numeric),
                   ~ var(.x, na.rm = TRUE),
                   .names = "{.col}_var"))


#co efficient of variation 
cv_all <- sapply(numeric_vars, function(x) {
  sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)
})

cv_all * 100

#correlation of risk level and age 
table(df$RiskLevel, df$Age)

prop.table(table(df$RiskLevel, df$Age), margin = 1) * 100  # row percentages

#INFERENTIAL STATISTICS 

#  TESTING HYPOTHESES

#Age vs Risk levels
#h0= age does not differ among the risk groups
#h1=age differs among at least one of the groups
  
anova_age <- aov(Age ~ RiskLevel, data = df)
summary(anova_age)


#blood sugar vs all risk levels
#h0=mean blood sugar is equal across all risk groups
#h1=mean blood sugar differs across all risk groups

kruskal.test(BS ~ RiskLevel, data = df)


#relationship between age and systolic bp
#h0= There is no correlation between age and systolic bp
#h1=There is a correlation between them(positive/negative)

cor.test(df$Age, df$SystolicBP, method = "spearman",exact=FALSE)


#association between categorical variables 
#h0=age category is independent of risk level
#h1=age category is associated with risk level

#Using chi square test of independence
df$AgeCat <- ifelse(df$Age < 30, "Young", "Older")
chisq.test(table(df$AgeCat, df$RiskLevel))


#heart rate difference by blood pressure status 
df$BPstatus <- ifelse(df$SystolicBP < 120, "Normal", "High")

t.test(HeartRate ~ BPstatus, data = df, var.equal = FALSE)


#logistic regression 
#h0= Age, systolic Bp and heart rate do not predict high maternal risk
#h1=At least one predictor has a direct causation to high maternal risk

# Create binary outcome: High Risk (1) vs Others (0)
df$HighRisk <- ifelse(df$RiskLevel == "high risk", 1, 0)
logit_model <- glm(HighRisk ~ Age + SystolicBP + DiastolicBP + BS, 
                   data = df, family = binomial)
summary(logit_model)


#linear regression 
#h0= age and heart rate do not significantly predict systolic bp
#h1= age and heart rate do significantly predict systolic bp

# predictions 
model2 <- lm(SystolicBP ~ Age + HeartRate + BS + BodyTemp, data = df)
summary(model2)

 

