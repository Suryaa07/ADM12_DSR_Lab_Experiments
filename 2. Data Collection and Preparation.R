# Step 1: Create dataset

survey <- data.frame(
  Customer_ID = c(1:12,5),
  Age = c(25,34,NA,45,29,52,38,NA,41,23,31,47,29),
  Gender = c("M","F","F","M","F","M",NA,
             "F","M","F","M","F","F"),
  Purchase_Amount = c(1200,850,NA,2300,640,1800,
                      950,1500,NA,430,1100,2000,640),
  Rating = c(4,5,3,4,2,5,4,3,4,NA,5,4,2)
)

print(survey)

# Step 2: Save and read CSV
write.csv(survey,"survey_raw.csv",row.names=FALSE)

raw <- read.csv("survey_raw.csv")

head(raw)
str(raw)

# Step 3: Count missing values
colSums(is.na(raw))

# Step 4: Remove missing records
dropped <- na.omit(raw)
nrow(dropped)

# Step 5: Replace missing values
imputed <- raw

imputed$Age[is.na(imputed$Age)] <-
  round(mean(imputed$Age,na.rm=TRUE))

imputed$Purchase_Amount[is.na(imputed$Purchase_Amount)] <-
  median(imputed$Purchase_Amount,na.rm=TRUE)

imputed$Rating[is.na(imputed$Rating)] <-
  median(imputed$Rating,na.rm=TRUE)

imputed$Gender[is.na(imputed$Gender)] <-
  names(which.max(table(imputed$Gender)))

# Step 6: Remove duplicates
sum(duplicated(imputed))

clean <- imputed[!duplicated(imputed),]

# Step 7: Convert data types
clean$Gender <- factor(clean$Gender)

clean$Rating <- factor(clean$Rating,
                       levels=1:5,ordered=TRUE)

# Step 8: Save cleaned data
write.csv(clean,"survey_clean.csv",row.names=FALSE)

print(clean)
summary(clean)
