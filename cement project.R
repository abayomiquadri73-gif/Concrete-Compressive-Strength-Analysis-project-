# Install once if you don't have it
install.packages("readxl")

library(readxl)

# Option 1: if the file is in your working directory
concrete <- read_excel("C:\\360ExtremeBrowserDownload\\concrete+compressive+strength\\Concrete_Data.xls")

# Option 2: if you want to choose it manually
# concrete <- read_excel(file.choose())

dim(concrete)      # number of rows and columns
head(concrete)     # first 6 rows
colnames(concrete) # column names
summary(concrete)  # quick summary

colnames(concrete) <- c(
  "Cement", "Slag", "FlyAsh", "Water", "Superplasticizer",
  "CoarseAgg", "FineAgg", "Age", "Strength"
)
head(concrete)


hist(concrete$Strength,
     main = "Histogram of Concrete Compressive Strength",
     xlab = "Strength (MPa)",
     col = "lightblue", breaks = 20)


# Only numeric columns (should be all)
cor_mat <- cor(concrete)
round(cor_mat, 3)

library(GGally)

ggpairs(concrete)

# Full model: Strength as response, all others as predictors
mod_full <- lm(Strength ~ Cement + Slag + FlyAsh + Water +
                 Superplasticizer + CoarseAgg + FineAgg + Age,
               data = concrete)

summary(mod_full)

par(mfrow = c(2, 2))   # Show 4 plots on one page
plot(mod_full)
par(mfrow = c(1, 1))   # Reset layout


# install.packages("car")
library(car)
vif(mod_full)

cooks <- cooks.distance(mod_full)

# Show top 10 most influential points
sort(cooks, decreasing = TRUE)[1:10]

# Plot Cook's distance separately (optional)
plot(cooks, type = "h", main = "Cook's Distance", ylab = "Cook's D")
abline(h = 4 / nrow(concrete), col = "red", lty = 2)


plot(fitted(mod_full), resid(mod_full),
     xlab = "Fitted Values", ylab = "Residuals",
     pch = 19, col = "darkgray")
abline(h = 0, col = "red", lwd = 2)


shapiro.test(resid(mod_full))

install.packages("lmtest")
library(lmtest)

bptest(mod_full)


# install.packages("corrplot")
library(corrplot)

corrplot(cor(concrete), method = "color")

mod_log <- lm(log(Strength) ~ Cement + Slag + FlyAsh + Water + Superplasticizer + CoarseAgg + FineAgg + Age, 
              data = concrete)

summary(mod_log)


par(mfrow = c(2,2))
plot(mod_log)
par(mfrow = c(1,1))

library(lmtest)
bptest(mod_log)

library(car)
vif(mod_log)


mod_interact <- lm(
  log(Strength) ~ Cement*Water + Cement*Age +
    Water*Superplasticizer +
    Slag*FlyAsh +
    FineAgg + CoarseAgg,
  data = concrete
)

summary(mod_interact)


par(mfrow = c(2, 2))
plot(mod_interact)

bptest(mod_interact)
vif(mod_interact)




library(mgcv)

gam_mod <- gam(Strength ~ 
                 s(Cement) +
                 s(Slag) +
                 s(FlyAsh) +
                 s(Water) +
                 s(Superplasticizer) +
                 s(CoarseAgg) +
                 s(FineAgg) +
                 s(Age),
               data = concrete)

summary(gam_mod)

par(mfrow = c(2,2))
gam.check(gam_mod)

par(mfrow = c(3,3))
plot(gam_mod, shade = TRUE, seWithMean = TRUE)


AIC(mod_full, gam_mod)


par(mfrow=c(2,2))
plot(gam_mod$residuals ~ gam_mod$fitted.values, main="Residuals vs Fitted")
qqnorm(gam_mod$residuals); qqline(gam_mod$residuals)






















