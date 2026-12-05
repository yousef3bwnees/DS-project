#install.packages("dplyr")
library(dplyr)
# Read the data
df <- read.csv("House_Price (1).csv", na.strings = c("NA", "NaN", "", " "))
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
