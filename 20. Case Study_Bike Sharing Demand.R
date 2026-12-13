
library(ISLR2)
library(MASS)
library(ggplot2)
library(patchwork)

# 1. Load and prepare data
data(Bikeshare)
bike <- Bikeshare
bike$hour <- as.integer(as.character(bike$hr))
bike$hr_f <- factor(bike$hour)
bike$workingday <- factor(bike$workingday,
                          levels=0:1, labels=c("no","yes"))
bike$season <- factor(bike$season,
                      levels=1:4, labels=c("winter","spring","summer","fall"))
bike$weather <- factor(ifelse(bike$weathersit=="heavy rain/snow",
                              "light rain/snow", as.character(bike$weathersit)),
                       levels=c("clear","cloudy/misty","light rain/snow"))
bike$temp_c <- bike$temp*41
bike$hum_pct <- bike$hum*100
bike$wind_kmh <- bike$windspeed*67

# 2. Explore demand graphically
g1 <- ggplot(bike,aes(hour,bikers,colour=workingday)) +
  stat_summary(fun=mean,geom="line") + theme_minimal() +
  labs(title="Demand by Hour",y="Average Rentals")

g2 <- ggplot(bike,aes(workingday,bikers,fill=workingday)) +
  geom_boxplot() + theme_minimal() + labs(title="Working Day")

g3 <- ggplot(bike,aes(season,bikers,fill=season)) +
  geom_boxplot() + theme_minimal() + labs(title="Season")

g4 <- ggplot(bike,aes(weather,bikers,fill=weather)) +
  geom_boxplot() + theme_minimal() + labs(title="Weather")

print((g1 | g2) / (g3 | g4))

# 3. Train and test data (last two months)
train <- subset(bike,!mnth %in% c("Nov","Dec"))
test <- subset(bike,mnth %in% c("Nov","Dec"))

form <- bikers ~ hr_f*workingday + season + weather +
  temp_c + I(temp_c^2) + hum_pct + wind_kmh

# 4. Poisson and Negative Binomial models
fit_p <- glm(form,family=poisson,data=train)
fit_nb <- glm.nb(form,data=train)

dispersion <- sum(residuals(fit_p,type="pearson")^2) /
  df.residual(fit_p)

cat("Over-dispersion:",round(dispersion,2),"\n")
cat("Poisson AIC:",AIC(fit_p),"\n")
cat("Negative Binomial AIC:",AIC(fit_nb),"\n")

# 5. Validate both models
p <- predict(fit_p,test,type="response")
n <- predict(fit_nb,test,type="response")

cat("Poisson RMSE:",sqrt(mean((test$bikers-p)^2)),"\n")
cat("NB RMSE:",sqrt(mean((test$bikers-n)^2)),"\n")
cat("NB MAE:",mean(abs(test$bikers-n)),"\n")

# 6. Refit selected model and save
final <- glm.nb(form,data=bike)
month_info <- aggregate(cbind(temp_c,hum_pct,wind_kmh) ~
                          mnth+season,data=bike,mean)

dir.create("exp20_app",showWarnings=FALSE)
saveRDS(list(model=final,month_info=month_info,
             theta=final$theta,levels=list(
               workingday=levels(bike$workingday),
               season=levels(bike$season),
               weather=levels(bike$weather),
               mnth=levels(bike$mnth))),
        "exp20_app/bike_model.rds")

# 7. One-page case-study summary
summary <- c(
  "BIKE-SHARING DEMAND CASE STUDY",
  "Data: Washington DC hourly rentals, 2011",
  paste("Total observations:",nrow(bike)),
  paste("Over-dispersion:",round(dispersion,2)),
  paste("Poisson AIC:",round(AIC(fit_p))),
  paste("Negative Binomial AIC:",round(AIC(fit_nb))),
  paste("NB validation RMSE:",round(sqrt(mean((test$bikers-n)^2)),1)),
  paste("NB validation MAE:",round(mean(abs(test$bikers-n)),1)),
  "Negative Binomial model saved for Shiny dashboard.",
  "Limit: One year of city-level data; no live weather or station data."
)
writeLines(summary,"exp20_app/case_study_summary.txt")




