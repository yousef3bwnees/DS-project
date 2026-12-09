#install.packages("dplyr")
library(dplyr)
# Read the data
df <- read.csv("C:/Users/3bwnees/FCDS/Data Science/DS project_house price/House_Price (1).csv", na.strings = c("NA", "NaN", "", " "))
dim(df)
str(df)
summary(df)
n_before <- nrow(df)

# duplicates
sum(duplicated(df))
cleaned_df <- distinct(df)
sum(duplicated(cleaned_df))

# missing values(NA, NaN, blank)
colSums(is.na(cleaned_df))
sum(is.na(cleaned_df))
cleaned_df <- na.omit(cleaned_df)

# outliers
par(mfrow = c(2, 4))
for (i in 1:ncol(cleaned_df)) boxplot(cleaned_df[, i], main = names(cleaned_df)[i])
par(mfrow = c(1, 1))

outlier <- boxplot(cleaned_df$Price)$out
length(outlier)
cleaned_df[which(cleaned_df$Price %in% outlier), ]
# expensive houses are real sales, so Price outliers are kept

table(cleaned_df$Bedrooms)
table(cleaned_df$Bathrooms)
cleaned_df[which(cleaned_df$Bedrooms == 0 | cleaned_df$Bathrooms == 0 | cleaned_df$Bedrooms > 15), ]

# Bedrooms/Bathrooms
dd <- cleaned_df[-which(cleaned_df$Bedrooms == 0 | cleaned_df$Bathrooms == 0 | cleaned_df$Bedrooms > 15), ]
boxplot(dd$Bedrooms)

n_after <- nrow(dd)
n_before
n_after

write.csv(dd, "House_Price_Cleaned.csv", row.names = FALSE)
# load libraries
#install.packages("arules")
#install.packages("arulesViz")
library(arules)
library(arulesViz)

# read cleaned data
data <- read.csv("C:\\Users\\3bwnees\\FCDS\\Data Science\\DS project_house price\\House_Price_Cleaned.csv")
str(data)
summary(data)

# create new dataframe for categorical data
q_price =  quantile(data$Price,       probs = c(1/3, 2/3))

q_living = quantile(data$Living_Area, probs = c(1/3, 2/3))

q_land = quantile(data$Land_Area,   probs = c(1/3, 2/3))

print(q_price)
print(q_living)
print(q_land)

house_cat <- data.frame(
  Price = as.factor(ifelse(data$Price <= q_price[1], "Low",
                           ifelse(data$Price <= q_price[2], "Medium", "High"))),
  
  Living_Area = as.factor(ifelse(data$Living_Area <= q_living[1], "Small",
                                 ifelse(data$Living_Area <= q_living[2], "Medium", "Large"))),
  
  Land_Area = as.factor(ifelse(data$Land_Area <= q_land[1], "Small",
                               ifelse(data$Land_Area <= q_land[2], "Medium", "Large"))),
  
  Year_Built = as.factor(ifelse(data$Year_Built <= 1960, "Old",
                                ifelse(data$Year_Built <= 1990, "Mid_Age", "Modern"))),
  
  Bedrooms = as.factor(ifelse(data$Bedrooms <= 2, "Few_1_2",
                              ifelse(data$Bedrooms == 3, "Three", "Many_4plus"))),
  
  Bathrooms = as.factor(ifelse(data$Bathrooms <= 1.5, "Basic",
                               ifelse(data$Bathrooms <= 2.5, "Standard", "Luxury"))),
  
  Floors = as.factor(ifelse(data$Floors == 1, "Single_Floor", "Multi_Floor")),
  
  Condition = as.factor(ifelse(data$Condition <= 3, "Average",
                               ifelse(data$Condition == 4, "Good", "Excellent")))
)

# check converted data
str(house_cat)

# convert dataframe to transactions
trans <- as(house_cat, "transactions")
summary(trans)

# frequent itemsets (min support = 5%)
freq_items <- apriori(trans,
                      parameter = list(supp = 0.05, target = "frequent itemsets"))
freq_items_sorted <- sort(freq_items, by = "support", decreasing = TRUE)
inspect(head(freq_items_sorted, 15))

# association rules (min support = 5%, min confidence = 60%)
rules <- apriori(trans,
                 parameter = list(supp = 0.05, conf = 0.60, minlen = 2))

# sort rules by lift
rules_sorted <- sort(rules, by = "lift", decreasing = TRUE)
inspect(head(rules_sorted, 15))

# rules specifically predicting price categories
price_rules <- apriori(trans,
                       parameter = list(supp = 0.05, conf = 0.60, minlen = 2),
                       appearance = list(default = "lhs",
                                         rhs = c("Price=Low", "Price=Medium", "Price=High")))

price_rules_sorted <- sort(price_rules, by = "lift", decreasing = TRUE)
inspect(head(price_rules_sorted, 15))

# rules that predict the price category
price_rules <- apriori(trans,
                       parameter = list(supp = 0.05, conf = 0.60, minlen = 2),
                       appearance = list(default = "lhs",
                                         rhs = c("Price=Low", "Price=Medium", "Price=High")))
price_rules <- subset(price_rules, lift > 1.0)
price_rules <- price_rules[!is.redundant(price_rules)]
cat("Price rules:", length(price_rules), "\n")

price_rules_sorted <- sort(price_rules, by = "lift", decreasing = TRUE)
inspect(head(price_rules_sorted, 15))

# top rules for each price category separately
for (p in c("Price=Low", "Price=Medium", "Price=High")) {
  r <- subset(price_rules, rhs %in% p)
  cat("\n=== Top rules for", p, "(", length(r), "rules ) ===\n")
  if (length(r) > 0) inspect(head(sort(r, by = "lift"), 5))
}

# plots for apriori
itemFrequencyPlot(trans, topN = 15, col = "skyblue",
                  main = "Top 15 Frequent Property Characteristics",
                  ylab = "Item Frequency (Support)")

plot(rules_sorted, main = "Scatter Plot of Association Rules")

plot(head(price_rules_sorted, 10), method = "graph",
     main = "Top 10 Association Rules for House Price")

# testing different support and confidence values
rules_test1 <- apriori(trans, parameter = list(supp = 0.10, conf = 0.60, minlen = 2))
rules_test2 <- apriori(trans, parameter = list(supp = 0.05, conf = 0.75, minlen = 2))
rules_test3 <- apriori(trans, parameter = list(supp = 0.10, conf = 0.75, minlen = 2))

print(paste("Rules (supp=0.05, conf=0.60):", length(rules)))
print(paste("Rules (supp=0.10, conf=0.60):", length(rules_test1)))
print(paste("Rules (supp=0.05, conf=0.75):", length(rules_test2)))
print(paste("Rules (supp=0.10, conf=0.75):", length(rules_test3)))
#install.packages("plyr")
#install.packages("caret")
#install.packages("lattice")
#install.packages("ggplot2")install.packages("rpart")
#install.packages("rpart.plot")
library(rpart)
library(rpart.plot)
library(caret)

data <- read.csv("C:/Users/3bwnees/FCDS/Data Science/DS project_house price/House_Price_Cleaned.csv",stringsAsFactors = FALSE)
cuts <- quantile(data$Price,probs = c(0, 1/3, 2/3, 1), na.rm =TRUE)


data$Price_Class <-cut(
  data$Price,
  breaks = cuts,
  labels = c("Low","Medium","High"), include.lowest=TRUE)
data$Price_Class<-factor(data$Price_Class,levels = c("Low","Medium","High"))
vars_used <- c("Bedrooms","Bathrooms","Sqft_Living","Sqft_Lot","Floors","Condition","Yr_Built")
vars_used <- intersect(vars_used,names(data))
dt_df <- na.omit(data[, c(vars_used, "Price_Class")])


dt_df <- na.omit(data[,c(vars_used,"Price_Class")])

for(col in names(dt_df)){
  if(is.character(dt_df[[col]])){
    dt_df[[col]] <- as.factor(dt_df[[col]])
  }
}

set.seed(123)
idx<-createDataPartition(dt_df$Price_Class,p=0.8,list=FALSE)
train_set <-dt_df[idx,]


test_set <-dt_df[-idx,]


tree_model<-rpart(Price_Class~.,
                  data=train_set,
                  method = "class",
                  control = rpart.control(minsplit=20,cp = 0.01, maxdepth = 5))


print(tree_model)
printcp(tree_model)
tree_model$variable.importance

rpart.plot(tree_model, type=2 ,extra=104 ,fallen.leaves=TRUE ,main="Decision Tree -House Price Class")
preds <- predict(tree_model,newdata =test_set,type ="class")
conf_mat<-confusionMatrix(preds,test_set$Price_Class)
print(conf_mat)
