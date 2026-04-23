fileUrl = "C:\\Users\\User\\Downloads\\UNSW-NB15_uncleaned.csv"
x = read.csv(fileUrl)
str(x) #show structure
View(x) #view data

library(dplyr)
library(stringr)
library(moments)
library(rpart)
library(rpart.plot)
library(ggplot2)
library(caret)
library(caTools)
library(pROC)


#check missing values
sum(is.na(x$spkts))
sum(is.na(x$dpkts))
sum(is.na(x$label))


#remove _ and ? symbols using dplyr and stringr package
x = x %>%
  mutate(spkts = str_replace_all(spkts,"[^0-9]",""),
         dpkts = str_replace_all(dpkts,"[^0-9]",""),
         label = str_replace_all(label,"[^0-9]","")
         )
View(x)


#replace empty string to normal
x = x %>%
  mutate(label = ifelse(label == "",NA,label))

# convert datatype
x = x %>%
  mutate(
    spkts = as.integer(spkts),
    dpkts = as.integer(dpkts),
    label = as.integer(label)
  )

#calculate median for spkts and dpkts
median_spkts <- median(x$spkts, na.rm= T)
median_dpkts <- median(x$dpkts, na.rm = T)

#calculate mode for label
mode_label_function = function(v){
    counts_label = table(v)
    mode_value = names(counts_label)[which.max(counts_label)]
    return(as.integer(mode_value))
}

mode_label <- mode_label_function(x$label)

#replace missing values using median and mode imputation
x$spkts[is.na(x$spkts)] <- median_spkts 
x$dpkts[is.na(x$dpkts)] <- median_dpkts
x$label[is.na(x$label)] <- mode_label


x$label <- as.factor(x$label)

#calculate median, SD, IQR for spkts
spkts_summary <- x %>% group_by(label) %>% summarise(
  Min = min(spkts, na.rm=T),
  Median = median(spkts, na.rm=T),
  Mean = mean(spkts, na.rm=T),
  Max = max(spkts, na.rm=T),
  SD = sd(spkts,na.rm=T),
  IQR = IQR(spkts,na.rm=T)
)
spkts_summary

# calculate skewness for spkts
spkts_skew <- x %>%
  group_by(label) %>%
  summarise(
    Skewness = skewness(spkts, na.rm = TRUE)
  )
spkts_skew

#calculate median, SD, IQR for dpkts
dpkts_summary <- x %>% group_by(label) %>% summarise(
  Min = min(dpkts, na.rm=T),
  Median = median(dpkts, na.rm=T),
  Mean = mean(dpkts, na.rm=T),
  Max = max(dpkts, na.rm=T),
  SD = sd(dpkts,na.rm=T),
  IQR = IQR(dpkts,na.rm=T)
)
dpkts_summary

# calculate skewness for dpkts
dpkts_skew <- x %>%
  group_by(label) %>%
  summarise(
    Skewness = skewness(dpkts, na.rm = TRUE)
  )
dpkts_skew

#visualization analysis
# using box plot to see distribution
ggplot(x,aes(x=label,y=spkts,fill = label))+
  geom_boxplot()+
  labs(x = "label",
       y = "Spkts")

ggplot(x,aes(x=label,y=dpkts,fill = label))+
  geom_boxplot()+
  labs(x = "label",
       y = "Dpkts")

#log scale boxplot
ggplot(x,aes(x=label,y=log1p(spkts),fill=label))+
  geom_boxplot()+
  labs(
    title = "Distribution of Spkts by Attack Presence",
    subtitle = "Using Log(spkts + 1)",
    x = "Attack Presence (0 = Normal, 1 = Attack)",
    y = "Spkts (Log(x+1) Scale)"
  )

ggplot(x, aes(x = label, y = log1p(dpkts), fill = label)) +
  geom_boxplot() +
  labs(
    title = "Distribution of Dpkts by Attack Presence",
    subtitle = "Using log(dpkts + 1)",
    x = "Attack Presence (0 = Normal, 1 = Attack)",
    y = "Dpkts (log(x+1) Scale)"
  )

#scatter plot

ggplot(x, aes(x = log1p(spkts), y = log1p(dpkts), color = label)) +
  geom_point(alpha = 0.5, size = 1.5) +
  labs(
    title = "Bivariate Scatter Plot of Transformed Packet Counts",
    x = "log(Spkts + 1)",
    y = "log(Dpkts + 1)",
    color = "Attack Presence (0=Normal, 1=Attack)"
  )

# violin plot

ggplot(x, aes(x = label, y = log1p(spkts), fill = label)) +
  geom_violin(trim = F) +
  geom_boxplot(width = 0.1, alpha = 0.6)+
  labs(title = "Violin Plot of log(Spkts+1) by Attack Presence",
       x = "Attack Presence (0 = Normal, 1 = Attack)",
       y = "Spkts (log (x+1) scale)")

ggplot(x, aes(x = label, y = log1p(dpkts), fill = label)) +
  geom_violin(trim = F) +
  geom_boxplot(width = 0.1, alpha = 0.6)+
  labs(title = "Violin Plot of log(Dpkts+1) by Attack Presence",
       x = "Attack Presence (0 = Normal, 1 = Attack)",
       y = "Dpkts (log (x+1) scale)")

# 2 sample t-test
# T-Test for log_spkts vs. label
t_test_spkts = t.test(log_spkts ~ label, data = x)
t_test_spkts

# T-Test for log_dpkts vs. label
t_test_dpkts <- t.test(log_dpkts ~ label, data = x)
t_test_dpkts

# correlation analysis
ggplot(x, aes(x = log1p(spkts), y = log1p(dpkts), color = label)) +
  geom_point(alpha = 0.3) + 
  geom_smooth(method = "lm", se = F, color = "black") + 
  labs(
    title = "Scatter Plot of Log(Dpkts + 1) vs. Log(Spkts + 1)",
    subtitle = "Colored by attack label (0 = Normal, 1 = Attack)",
    x = "Spkts (Log(x+1) Scale)",
    y = "Dpkts (Log(x+1) Scale)"
  )

#using pearson's correlation coefficient
correlation_result <- cor.test(log1p(x$spkts),
                               log1p(x$dpkts),method = "pearson")
correlation_result

x <- x %>%
  mutate(log_spkts = log1p(spkts),
         log_dpkts = log1p(dpkts))


# logistic regression

#1 split into training set and test set
set.seed(123)
split = sample.split(x$label, SplitRatio = 0.8)
training_set = subset(x,split==T)
test_set = subset(x,split == F)
dim(training_set)
dim(test_set)

#2 build model
logistic_model = glm(label ~ log_spkts + log_dpkts, 
                      data = training_set, 
                      family = "binomial")
summary(logistic_model)

#odds ratio
odds_ratios = exp(coef(logistic_model))
print("Odds Ratios (exp(beta)):")
odds_ratios


#3 prediction test
pred_prob_test = predict(logistic_model,
                         newdata = test_set,
                         type = "response")


pred_class_test = factor(
  ifelse(pred_prob_test > 0.5,1,0),
  levels = c(0,1)
)
pred_class_test

# confusion matrix for logistic regression
confusionMatrix(data = pred_class_test,
                reference = test_set$label,
                positive = "1")

# roc
roc_data = roc(test_set$label, pred_prob_test)
roc_data

# decision tree
#build decision tree model
dt_model = rpart(label ~ log_spkts + log_dpkts,
                 data = training_set,
                 method = "class",
                 control = rpart.control(minsplit = 20, #min observation in node for a split to attempt
                                         minbucket = 7, #min no. of observation in any node (leaf)
                                         maxdepth = 10, # max depth of tree
                                         cp = 0.01)) #complexity parameter -> control pruning of tree
dt_model

#decision tree visualization
rpart.plot(dt_model,
           main = "Decision Tree for Attack Detection",
           type = 4, 
           extra = 101, #show class label and percentage
           under = TRUE, 
           tweak = 2) #increase text size

#variable importance
importance = dt_model$variable.importance
print(round(importance,4))

dt_pred_test = predict(dt_model, newdata = test_set, type = "class")

#Compare Confusion Matrix with Logistic Regression
conf_matrix_dt <- confusionMatrix(data = dt_pred_test, 
                                  reference = test_set$label, 
                                  positive = "1")
print(conf_matrix_dt)
