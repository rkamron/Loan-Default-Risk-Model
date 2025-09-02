install.packages("RMySQL")
library(RMySQL)

# con = Connection object
con <- dbConnect(
  MySQL(),
  user = "root",
  password = "",
  dbname = "proj3",
  host = "127.0.0.1",
  port = 3306
)

table <- dbReadTable(con, "lending") #gets the entire table
#Can also do it as a query, dbGetQuery(con, "SELECT * FROM lending")


# Descriptive Stats On Loan Amount
query_loan_amnt <- "
  SELECT 
    COUNT(*) AS n,
    MIN(loan_amnt) AS min_amt,
    MAX(loan_amnt) AS max_amt,
    AVG(loan_amnt) AS avg_amt,
    STDDEV(loan_amnt) AS sd_amt
  FROM lending
"
loan_amnt_stats <- dbGetQuery(con, query_loan_amnt)
loan_amnt_stats

#Check with R
summary(table$loan_amnt)
sd(table$loan_amnt)


# Descriptive Stats On Adjusted Incomes
query_adjusted_income <- "
  SELECT 
    COUNT(*) AS n,
    MIN(adjusted_annual_inc) AS min_income,
    MAX(adjusted_annual_inc) AS max_income,
    AVG(adjusted_annual_inc) AS avg_income,
    STDDEV(adjusted_annual_inc) AS sd_income
  FROM lending
"
adjusted_income_stats <- dbGetQuery(con, query_adjusted_income)
adjusted_income_stats

#Check with R
summary(table$adjusted_annual_inc)
sd(table$adjusted_annual_inc)


# Descriptive Stats On Pct Loan Income Amount
query_pct_loan_income <- "
  SELECT 
    COUNT(*) AS n,
    MIN(pct_loan_income) AS min_pct_loan_income,
    MAX(pct_loan_income) AS max_pct_loan_income,
    AVG(pct_loan_income) AS avg_pct_loan_income,
    STDDEV(pct_loan_income) AS sd_pct_loan_income
  FROM lending
"
pct_loan_income_stats <- dbGetQuery(con, query_pct_loan_income)
pct_loan_income_stats

#Check with R
summary(table$pct_loan_income)
sd(table$pct_loan_income)



#Packages we might need for ML
#Loading required packages
install.packages('tidyverse')
install.packages('ggplot2')
install.packages('caret')
install.packages('caretEnsemble')
install.packages('psych')
install.packages('Amelia')
install.packages('mice')
install.packages('GGally')
install.packages('rpart')
install.packages('randomForest')
install.packages("klaR")
install.packages("haven")

library(tidyverse) #data science library
library(ggplot2) #plotting library
library(caret) #Short for "Classification and RegressionTraining" used for Bayes
library(caretEnsemble) #makes ensembles of caret models
library(psych) #used by social scientists
library(Amelia) #used to replace missing data
library(mice) #used to replace missing data
library(GGally) #extension for ggplot2
library(rpart) #used to split the data recursively
library(randomForest) #random forest algorithm for classification and regression
library(klaR) #Evaluates the performance of a classification method

# Code to visualize data for analysis to use for ML
missmap(table) #checking for any missing data
ggpairs(table) #matrix of scatter plots for visualizing the correlation between variables


#MODEL

#factorize so that response var y is a factor
table$loan_default <- as.factor(table$loan_default)

#partition data
indxTrain <- createDataPartition(y =table$loan_default, p = 0.75, list = FALSE)
training <- table[indxTrain, ]
testing  <- table[-indxTrain, ]

#multiple regression
model <- lm(
  loan_amnt ~ adjusted_annual_inc + pct_loan_income + dti + bc_util, 
  data = training)
summary(model)

#predict
predicted <- predict(model, newdata = testing)
#actual
postResample(pred = predicted, obs = testing$loan_amnt)

x <- training[, c("adjusted_annual_inc", "dti", "inq_last_6mths", "open_acc")]
y <- training$loan_default

#Naive Bayes
modelNB <- train(
  x, y,
  method = "nb",
  trControl = trainControl(method = "cv", number = 10)
)

predictions <- predict(modelNB, newdata = testing)
confusionMatrix(predictions, testing$loan_default)

#variable importance
plot(varImp(modelNB))

