#data import
fileUrl ="C:\\Users\\jeech\\Downloads\\data-analysis-UNSW-NB15\\UNSW-NB15_uncleaned.csv"
content <- read.csv(fileUrl)
str(content)

#data cleaning (sloss & dloss &label)
library(dplyr)
View(content)



#only select sloss, dloss and label
x=content %>%
  #remove everything on sloos and dloss and label column except digit 1-9
  #remove _ and ? symbol
  mutate(
    sloss = as.integer(gsub("[^0-9]", "", sloss)),
    dloss = as.integer(gsub("[^0-9]", "", dloss)),
    label = as.integer(gsub("[^0-9]", "", label))
  ) %>%
  #replace na value to median (na.rm = TRUE is to avoid repalcing NA value)
  mutate(
    sloss = ifelse(is.na(sloss), median(sloss, na.rm = TRUE), sloss),
    dloss = ifelse(is.na(dloss), median(dloss, na.rm = TRUE), dloss),
    label = ifelse(is.na(label), median(label, na.rm = TRUE), label)
  )
View(x)
median(x$sloss)
median(x$dloss)

which(duplicated(x))
x=x%>%select(sloss,dloss,label)
View(x)

library(ggplot2)
#using box plot to check if outliers
ggplot(x,aes(sloss))+geom_boxplot()
ggplot(x,aes(dloss))+geom_boxplot()
#check if label have outliers
x %>% filter(label != 0 & label != 1)


#remove dloss outliers
x=x%>%
  mutate(dloss=ifelse(dloss>3500,median(dloss),dloss))

#bar chart to count label (attack and normal)
ggplot(x,aes(label))+geom_bar()

#ggplot interelationship between sloss/ dloss and cyber-attack
ggplot(x%>%filter(dloss<=100), aes(x = dloss)) +
  geom_histogram() +
  labs(
    x = "dloss",
    y = "Count",
    title = "Histogram of dloss 1-100"
  ) +
  facet_wrap(~label,scale="free")

ggplot(x%>%filter(dloss>100), aes(x = dloss)) +
  geom_histogram() +
  labs(
    x = "dloss",
    y = "Count",
    title = "Histogram of dloss >100"
  ) +
  facet_wrap(~label,scale="free")


ggplot(x%>%filter(sloss<=100), aes(x = sloss)) +
  geom_histogram() +
  labs(
    x = "sloss",
    y = "Count",
    title = "Histogram of sloss 1-100"
  ) +
  facet_wrap(~label,scale="free")

ggplot(x%>%filter(sloss>100), aes(x = sloss)) +
  geom_histogram() +
  labs(
    x = "sloss",
    y = "Count",
    title = "Histogram of sloss >100"
  ) +
  facet_wrap(~label,scale="free")




#using regression model to predict if being network attack by using Sloss and Dloss value
library(caret)
library(caTools)
#seperate data into 80% for training and 20% for verification
set.seed(123)
split=sample.split(x$label,SplitRatio=0.8)
training_set=subset(x,split==T)
verify_set=subset(x,split==F)
dim(x)
dim(training_set)
dim(verify_set)

#train model with ("label" as label and input sloss and dloss)
model=glm(label~.,training_set,family=binomial)
summary(model)

#using trained model to verify accuracy by using verify_set (20%)
pred_prob_test=predict(model,type="response",verify_set)
pred_prob_test

#sigmod function (for more than 0.5 consider true, and lower than 0.5 consider false)
#ajust the value for better accurancy
pred_label=ifelse(pred_prob_test>0.695,1,0)
pred_label

#using confusion matrix to look (true true, false false, true false, false true)
confusionMatrix(table(pred_label,verify_set$label))

#filter dloss>500 sloss>150 for regression model
filter_x = x%>%filter(sloss>500|dloss>150)
View(filter_x)

set.seed(123)
split2=sample.split(filter_x$label,SplitRatio=0.8)
training_set2=subset(filter_x,split2==T)
verify_set2=subset(filter_x,split2==F)
dim(filter_x)
dim(training_set2)
dim(verify_set2)

#train model with ("label" as label and input sloss and dloss)
model2=glm(label~. ,training_set2,family=binomial)
summary(model2)

#using trained model to verify accuracy by using verify_set (20%)
pred_prob_test2=predict(model2,type="response",verify_set2)
pred_prob_test2

#sigmoid function (for more than 0.5 consider true, and lower than 0.5 consider false)
#ajust the value for better accurancy
pred_label2=ifelse(pred_prob_test2>0.5,1,0)
pred_label2

#using confusion matrix to look (true true, false false, true false, false true)
confusionMatrix(table(pred_label2,verify_set2$label))


#apriori algorithm
#experiment the support and condifence value
#generate rules if then between all variable including label
library(VIM)
library(arules)
#categorize dloss and sloss
y=x %>%
  mutate(
    dloss_cat = case_when(
      dloss == 0 ~ "0",
      dloss > 0 & dloss <= 50 ~ "1-50",
      dloss > 50 & dloss <= 200 ~ "51-200",
      dloss > 200 & dloss <= 1000 ~ "201-1000",
      dloss > 1000 & dloss <= 2000 ~ "1001-2000",
      dloss > 2000 & dloss <= 3000 ~ "2001-3000",
      dloss > 3000 ~ ">3000"))%>%
  mutate(
    sloss_cat = case_when(
      sloss == 0 ~ "0",
      sloss > 0 & sloss <= 50 ~ "1-50",
      sloss > 50 & sloss <= 200 ~ "51-200",
      sloss > 200 & sloss <= 1000 ~ "201-1000",
      sloss > 1000 & sloss <= 2000 ~ "1001-2000",
      sloss > 2000 & sloss <= 3000 ~ "2001-3000",
      sloss > 3000 ~ ">3000"))%>%
  mutate(label = ifelse(label==1, "1", "0"))
View(y)

trans= as((y%>%select(sloss_cat,dloss_cat,label)),"transactions")
inspect(trans)

rules = apriori(
  trans,
  parameter = list(supp=0.0001,conf=0.7,minlen=2)
)
inspect(rules)

y_rule =subset(rules,rhs %in% "label=1")
head_rule=(sort(y_rule,by="lift",decreasing = T))
inspect(head_rule)
