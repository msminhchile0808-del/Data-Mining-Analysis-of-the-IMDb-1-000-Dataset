# =================== PART 1: Decision Tree ==========================

# 1. Libraries
library(rpart)
library(rpart.plot)
library(caret)
library(dplyr)

# 2. Load and inspect data
data <- read.csv("imdb.csv")
str(data)
summary(data)

# 3. Choose target variables
# Creates a new target variable called "HitFlop" for classification.
# This variable categorizes each movie as either a “Hit” or a “Flop”
# based on its metascore. Movies with an metascore of 70 or higher are labeled
# as “Hit”, otherwise, they are labeled as “Flop”. This binary classification 
# allows us to use decision tree models to predict movie success creates a new 
# column in the dataset called HitFlop to convert the numerical movie ratings 
# (imdb_score) into a categorical variable for classification.

data$HitFlop <- ifelse(data$Metascore >= 70, "Hit", "Flop")
data$HitFlop <- as.factor(data$HitFlop)
table(data$HitFlop)

# 4. Data cleaning
data_clean <- select(data, -c(Description, Director, Actors))
data_clean
str(data_clean)

#Split the data
set.seed(123)
# random sample 700 out of the 1000 observations
imdb_sample <- sample(1000,999)
str(imdb_sample)
# split the data frames
train <- data_clean[imdb_sample, ]
test <- data_clean[-imdb_sample, ]
train
test
prop.table(table(train$imdb_sample))
prop.table(table(test$imdb_sample))

# 5. Build tree
tree_model1 <- rpart(HitFlop ~ Rank + Year + Runtime..Minutes. + Rating + Votes
                     + Revenue..Millions.,+ data=data, method="class" )
rpart.plot(tree_model1, main="Decision Tree for MetaScore: Hit vs Flop")

cat(" At the root, 29% of movies are classified as 'Flop.' 11% of movies rated 
below 7.1 have a 60% flop rate. 37% of movies with ratings between 7.1 and 7.6, 
and fewer than 17,000 votes leads to an 18% flop chance. 73% of movies with 
ratings above 7.6 have a 20% chance of being a hit. 77% of high-rated older 
movies with over 326,000 votes are 4% of being a hit.")

# 6. Evaluate
pred <- predict(tree_model1, test, type="class")
table_mat <- table(pred, test$HitFlop)
pred
table_mat
accuracy_Test <- sum(diag(table_mat)) / sum(table_mat)
print(paste('Accuracy for test', accuracy_Test))
accuracy_tune <- function(fit) {pred <- predict(tree_model1, test, type="class")
table_mat <- table(pred, test$HitFlop)
accuracy_Test <- sum(diag(table_mat)) / sum(table_mat)
accuracy_Test}

> control <- rpart.control(minsplit = 4, minbucket = 3, maxdepth = 3, cp = 0)
# The confusion matrix shows how well the decision tree predicted Hit vs Flop.
# Out of the test set:
# 128 movies were correctly predicted as Flop
# 35 movies were correctly predicted as Hit
# 19 movies were incorrectly predicted as Hit when they were actually Flop (false negatives)
# 4 movies were incorrectly predicted as Flop when they were actually Hit (false positives)
# This confusion matrix is based on 186 test observations, so it represents the 
# overall model performance, not a single data point.
# The result suggests the tree is fairly good at distinguishing Hit vs Flop with
# an overall accuracy of about 87.6%.
# The custom function accuracy_tune() was also created to quickly calculate
# accuracy for different tuned tree models.

# 7. Tune tree
tree_model_tuned <- rpart(HitFlop ~ Rank + Year + Runtime..Minutes. + Rating 
                          + Votes +  Revenue..Millions.,
                          data=data, method="class", control = control)
rpart.plot(tree_model_tuned, main="Tuned Decision Tree for Metascore: Hit vs Flop")
pred_tuned <- predict(tree_model_tuned, test, type="class")
confusionMatrix(pred_tuned, test$HitFlop)

# The tuned decision tree first splits on movie rating:
# If Rating < 7.1, most movies are predicted as Flop (about 60%).
# If Rating >= 7.1 but < 7.6, the split considers number of Votes:
# With fewer than 17,000 votes → Flop (18%)
# With more votes → Hit (2%)
# If Rating >= 7.6, movies are usually classified as Hit (20%).

# Confusion Matrix:
# Correctly predicted 125 Flops and 36 Hits
# Misclassified 18 Hits as Flops and 7 Flops as Hits
# Overall accuracy = 86.6% (95% CI: 80.8%–91.1%)
# Sensitivity (Flop detection): 94.7% → the model is strong at identifying Flops
# Specificity (Hit detection): 66.7% → weaker at correctly identifying Hits

# =================== PART 2: NEURAL NETWORK ==========================
  
# keep only numeric variables
imdb_num <- imdb[, c(
  "Metascore",
  "Rank",
  "Year",
  "Runtime..Minutes.",
  "Rating",
  "Votes",
  "Revenue..Millions."
)]

# drop rows with missing values to match neuralnet requirements
imdb_num <- na.omit(imdb_num)

# custom normalization function
normalize <- function(x) {
  (x - min(x)) / (max(x) - min(x))
}

# apply normalization to entire numeric data frame
imdb_norm <- as.data.frame(lapply(imdb_num, normalize))

# confirm that the range is now between zero and one
summary(imdb_norm$Metascore)

# compared to the original minimum and maximum
summary(imdb_num$Metascore)

# create training and test data
imdb_train <- imdb_norm[1:750, ]
head(imdb_train)
tail(imdb_train)

imdb_test <- imdb_norm[751:1000, ]
head(imdb_test)
tail(imdb_test)

# --------------------------------------------------
# Training a model on the data
# --------------------------------------------------

# install and load neuralnet package
install.packages("neuralnet")
library(neuralnet)

# simple ANN with only a single hidden neuron
set.seed(12345)  # to guarantee repeatable results

imdb_model <- neuralnet(
  Metascore ~ Rank + Year + Runtime..Minutes. + Rating + Votes + Revenue..Millions.,
  data = imdb_train
)

imdb_model
plot(imdb_model)

# The simple neural network with 1 hidden neuron successfully trained.
# Training error converged to ~6.71 after ~7,087 steps.
# The weights show Rating and Votes have a stronger influence on predicting Metascore.
# The network outputs normalized predictions of Metascore for the test data.

# --------------------------------------------------
# Evaluating model performance
# --------------------------------------------------

# obtain model results
model_results <- compute(
  imdb_model,
  imdb_test[, c(
    "Rank",
    "Year",
    "Runtime..Minutes.",
    "Rating",
    "Votes",
    "Revenue..Millions."
  )]
)

model_results

# obtain predicted metascore values
predicted_metascore <- model_results$net.result
predicted_metascore

# correlation between predicted and actual Metascore
cor(predicted_metascore, imdb_test$Metascore, use = "complete.obs")

# --------------------------------------------------
# Deeper neural network (hidden = 5)
# --------------------------------------------------

set.seed(12345)

imdb_model2 <- neuralnet(
  Metascore ~ Rank + Year + Runtime..Minutes. + Rating + Votes + Revenue..Millions.,
  data = imdb_train,
  hidden = 5
)

imdb_model2
plot(imdb_model2)

# Trained a deeper ANN (hidden = 5).
# Training error dropped to ~6.04, indicating improved fit.

model_results2 <- compute(
  imdb_model2,
  imdb_test[, c(
    "Rank",
    "Year",
    "Runtime..Minutes.",
    "Rating",
    "Votes",
    "Revenue..Millions."
  )]
)

predicted_metascore2 <- model_results2$net.result
predicted_metascore2

cor(predicted_metascore2, imdb_test$Metascore, use = "complete.obs")
# r ~ 0.455 means moderate positive fit (weaker than model1’s ~0.518).
# --------------------------------------------------
# Deeper neural network with two hidden layers (5, 3)
# --------------------------------------------------

set.seed(12345)

imdb_model3 <- neuralnet(
  Metascore ~ Rank + Year + Runtime..Minutes. + Rating + Votes + Revenue..Millions.,
  data = imdb_train,
  hidden = c(5, 3)
)
imdb_model3
# plot the network
plot(imdb_model3)

# Model 3 (hidden = c(5,3)):
# Captures nonlinear effects (Rating, Year, Revenue key),
# with moderate correlation to actual Metascore.

model_results3 <- compute(
  imdb_model3,
  imdb_test[, c(
    "Rank",
    "Year",
    "Runtime..Minutes.",
    "Rating",
    "Votes",
    "Revenue..Millions."
  )]
)
model_results3

predicted_metascore3 <- model_results3$net.result
predicted_metascore3
cor(predicted_metascore3, imdb_test$Metascore, use = "complete.obs")

# Model 3 results with correlation ~ 0.52 with actual Metascore.
# Predictions track moderately well, better than random but
# not highly accurate.
  
# --------------------------------------------------
# Conclusion
# The ANN was able to predict Metascores with a moderate correlation (~0.52)
# to the actual values. This shows the model captured some nonlinear
# relationships in the data, but the predictions are not highly accurate.

# ========= Part 3: Logistic Regression on imdb.csv (Hit vs Flop) ==============

# Remove unnecessary columns (text-based)
data_clean <- subset(
  data,
  select = c(
    Rank,
    Year,
    Runtime..Minutes.,
    Rating,
    Votes,
    Revenue..Millions.,
    HitFlop
  )
)

# Handle missing values: replace NAs in Revenue with mean
data_clean$Revenue..Millions.[is.na(data_clean$Revenue..Millions.)] <-
  mean(data_clean$Revenue..Millions., na.rm = TRUE)

# Check structure
str(data_clean)

# Train/Test Split
set.seed(123)
train <- data_clean[1:750, ]
test  <- data_clean[751:1000, ]

# 3. Fit Logistic Regression Model
model <- glm(
  HitFlop ~ .,
  family = binomial(link = "logit"),
  data = train
)
model

# Results of logistic regression
summary(model)

# Rating is the strongest and highly significant predictor (p < 0.001).
# Runtime shows weak effect (p ~ 0.086), while Rank, Year, Votes, and Revenue
# are not significant. The model reduces deviance compared to null.

anova(model, test = "Chisq")

# Tested contribution of each predictor to the logistic regression model to
# evaluate which variables significantly reduce deviance (improve model fit).
# Rating is by far the most influential predictor (p < 0.001).
# Rank, Year, and Runtime also add significant explanatory power.
# Votes shows a significance (p ~ 0.06), while Revenue does not contribute.

install.packages("pscl")
library(pscl)

pR2(model)

# Evaluated model using different pseudo R² measures to assess how well
# predictors explain variation in Hit vs Flop outcome.
# R² = 0.286 suggests a reasonably good fit for logistic regression.
# r2ML (0.301) and r2CU (0.422) confirm moderate explanatory power.

test <- na.omit(test)
test

# Predict probabilities
fitted.results <- predict(model, newdata = test, type = "response")
fitted.results <- ifelse(fitted.results > 0.5, "Hit", "Flop")
fitted.results <- as.factor(fitted.results)

fitted.results
str(test)

# Used the fitted logistic regression model to predict Hit vs Flop on test set
# to evaluate how well the model works with unseen data by classifying outcomes.
# The model outputs a mix of "Hit" and "Flop" predictions based on movie features.

# Misclassification Error
misClasificError <- mean(fitted.results != test$HitFlop)
print(paste("Accuracy:", 1 - misClasificError))

# Calculated misclassification error and overall accuracy on test set
# to measure how well the logistic regression model predicts unseen data.
# The model achieves ~81% accuracy, indicating strong predictive power
# for classifying movies as Hit or Flop.

# Confusion Matrix
library(caret)
confusionMatrix(fitted.results, test$HitFlop)

# The logistic regression model correctly classified most Flops
# (high sensitivity ≈ 91%).
# Overall accuracy is ~81% with balanced accuracy ~68%.

# 5. ROC Curve & AUC
library(ROCR)

p <- predict(model, newdata = test, type = "response")
p

pr <- prediction(p, test$HitFlop)
pr

prf <- performance(pr, measure = "tpr", x.measure = "fpr")
prf

plot(prf, main = "ROC Curve for Logistic Regression")

auc <- performance(pr, measure = "auc")
auc <- auc@y.values[[1]]
auc

# The logistic regression model shows good predictive performance with ~81% accuracy
# and an AUC of ~0.81. It is especially strong at detecting Flops.
# Overall, the model demonstrates solid classification ability.





