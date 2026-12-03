# Insurance-cost-drivers project 

# What drives individual medical costs, and which drivers
# can an insurer legally price on?

# Data: Medical Cost Personal Dataset from Kaggle 

#Goal: we want to find out what makes some people's medical costs high 
#(smoking, obesity, age and so on) and by how much. 

# 1. SETUP AND DATA EXPLORATION -----------------------------------

# 1.1  Set up the working directory 

rm(list = ls())
graphics.off()
getwd()

# Install any missing packages, then load them
required_packages <- c("car", "lmtest", "sandwich", "stargazer")
missing_packages  <- required_packages[!required_packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) install.packages(missing_packages)

library(car)        # vif() for multicollinearity
library(lmtest)     # bptest() for heteroskedasticity, coeftest()
library(sandwich)   # robust (White) standard errors
library(stargazer)  # side-by-side regression tables


ins <- read.csv("insurance.csv")

head(ins)
tail(ins)
names(ins)
dim(ins)
str(ins)
summary(ins)


colSums(is.na(ins))
sum(duplicated(ins))
ins[duplicated(ins) | duplicated(ins, fromLast = TRUE), ]
sapply(ins[,c("age", "bmi", "children", "charges")], range)  # min and max of each numeric column 


# 2. DATA PREPARATION ---------------------------------------------

# 2.1  Remove the duplicate row
ins <- ins[!duplicated(ins), ]   
dim(ins)                       

# 2.2  Categorical variables as factors 
ins$sex    <- factor(ins$sex, levels = c("female", "male"))           # female = reference
ins$smoker <- factor(ins$smoker, levels = c("no", "yes"))             # non-smoker = reference
ins$region <- factor(ins$region,
                     levels = c("northeast", "northwest", "southeast", "southwest"))  # northeast = reference
str(ins)                         

#2.3  Create new variables
ins$log_charges <- log(ins$charges)                       
ins$obese <- factor(ifelse(ins$bmi >= 30, "yes", "no"),
                    levels = c("no", "yes"))              # obese if BMI >= 30
ins$high_cost <- ifelse(ins$charges > quantile(ins$charges, 0.75), 1, 0)  # 1 = top 25% most expensive

table(ins$obese)       # how many obese vs not
table(ins$high_cost)  
head(ins)             

# 2.4  Save the cleaned dataset 
write.csv(ins, "insurance_clean.csv", row.names = FALSE) 

# 3. DESCRIPTIVE ANALYSIS -----------------------------------------

# 3.1 Descriptive statistics

num_vars = c("age", "bmi", "charges", "children")
sapply(ins[, num_vars], mean)
sapply(ins[, num_vars], sd)
round(cor(ins[, num_vars]), 3)

# 3.2 distribution of charges: raw vs log

par(mfrow = c(1,2))         
hist(ins$charges , breaks = 40 , main = "Annual charges",
     xlab = "Charges (USD)", col = "lightblue")
hist(ins$log_charges, breaks = 40, main = "Log of annual charges",
     xlab = "log(Charges)", col = "orange")  
par(mfrow = c(1,1))     



#3.3  Charges by smoker and by obesity

par(mfrow = c(1, 2)) 
boxplot(charges ~ smoker, data = ins , main = "Charges by smoker group",
        xlab = "Smoker", ylab = "Charges (USD)", col = "lightblue")
boxplot(charges ~ obese , data = ins , main = "Charges by obesity",
        xlab = "Obese (BMI >= 30)", ylab = "Charges (USD)", col = "orange")
par(mfrow = c(1,1))

aggregate(charges ~ smoker , data = ins, FUN = mean)
aggregate(charges ~ smoker +  obese, data = ins , FUN  = mean) 
round(prop.table(table(ins$sex, ins$smoker), 1), 3)    # share of smokers among women and men

# 3.4  Charges vs age and vs BMI, coloured by smoker group

par(mfrow = c(1,2))

plot(charges ~ age , data = ins, pch = 19, cex = 0.6,
     col = ifelse(ins$smoker == "yes", "red", "blue"),
     main = "Charges and age", xlab = "Age", ylab = "Charges (USD)")

plot(charges ~ bmi , data = ins ,pch = 19, cex = 0.6,
     col = ifelse(ins$smoker == "yes", "red", "blue"),
     main = "Charges and bmi", xlab = "bmi", ylab = "Charges (USD)")
abline(v = 30, lty = 2)                                      
legend("topleft", legend = c("Smoker", "Non-smoker"),
       col = c("red", "blue"), pch = 19, bty = "n", cex = 0.8)
par(mfrow = c(1, 1))

# 3.5 Welch T-test 

t.test(charges ~ smoker, data = ins , var.equal = FALSE )


# 4. SIMPLE AND MULTIPLE REGRESSION ----------

#  4.1  Simple regression: charges on smoker
M1 <- lm(charges ~ smoker , data = ins)
summary(M1)
confint(M1)


# 4.2  Multiple regression: all variables
M2 <- lm(charges ~ age + sex + bmi + children + smoker + region, data = ins)
summary(M2)
confint(M2)

# 4.3  Comparing two models
stargazer(M1, M2,
          type = "text",                         
          title = "Model Comparison: Drivers of Medical Charges",
          dep.var.labels = "Annual charges (USD)",
          column.labels = c("Only smoker", "All variables"),
          digits = 3,
          keep.stat = c("n", "rsq", "adj.rsq", "ser", "f"),
          no.space = TRUE)

# 4.4  Nested-model F-test    # H0: the extra variables add nothing
anova(M1, M2)          


# 4.5  Multicollinearity check
vif(M2)                                   # values near 1 = no multicollinearity problem

# 4.6 Omitted variable bias: sex effect

M_sex <- lm(charges ~sex, data = ins )
M_sex_smoke <- lm(charges ~ sex + smoker, data = ins) 

male_effect_alone      <- unname(coef(M_sex)["sexmale"])
male_effect_controlled <- unname(coef(M_sex_smoke)["sexmale"])

cat("Male coefficient alone:", male_effect_alone,
    "; controlling for smoker:", male_effect_controlled, "\n")
summary(M_sex)$coefficients                      # p-value of sexmale alone
summary(M_sex_smoke)$coefficients                # p-value of sexmale with the control



# 5. MODEL DIAGNOSTICS ----------  

# 5.1  Residual plots
par(mfrow = c(2, 2))                      
plot(M2)                                   # residuals vs fitted, Q-Q, scale-location, leverage
par(mfrow = c(1, 1))

# 5.2  Normality of residuals
hist(resid(M2), breaks = 40, main = "Residuals of M2",
     xlab = "Residual (USD)", col = "lightblue")  

# 5.3  Heteroskedasticity test
bptest(M2)                                 # Breusch-Pagan; H0: constant variance (homoskedasticity)

# 5.4  Robust (White) standard errors
coeftest(M2, vcov = vcovHC(M2, type = "HC1"))   # same coefficients, corrected standard errors


# 5.5 Influential observations (outliers)
cooks <- cooks.distance(M2)                # influence of each observation on the model
sum(cooks > 4 / nrow(ins))                 # how many above the usual 4/n threshold

# 5.6 Which groups does M2 get wrong?

ins$resid_M2 <- resid(M2)                                    # save M2's error for each person
aggregate(resid_M2 ~ smoker + obese, data = ins, FUN = mean) # mean error per group



# 6. INTERACTIONS AND NONLINEARITIES ------------

# 6.1  Nonlinear age effect (costs rise faster at older ages)
M3 <- lm(charges ~ age + I(age^2) + sex + bmi + children + smoker + region, data = ins)
summary(M3)
bptest(M3)                                     # heteroskedasticity is still there after adding age^2

# 6.2  Interaction: does obesity matter more for smokers?
M4 <- lm(charges ~ age + I(age^2) + sex + bmi + children + region + smoker * obese,
         data = ins)                           # smoker * obese = smoker + obese + smoker:obese
summary(M4)
confint(M4)

# 6.3  Smoker effect for non-obese vs obese people
b <- coef(M4)                                  # all coefficients of M4
smoker_effect_not_obese <- unname(b["smokeryes"])
smoker_effect_obese     <- unname(b["smokeryes"] + b["smokeryes:obeseyes"])
cat("Extra cost of smoking - not obese:", smoker_effect_not_obese,
    "; obese:", smoker_effect_obese, "\n")

# 6.4  Compare the models
anova(M2, M3, M4)                              # nested F-tests: does each step add value?

stargazer(M2, M3, M4,
          type = "text",
          title = "Model Comparison: Adding Age Squared and the Interaction",
          column.labels = c("Linear", "+ Age squared", "+ Smoker x Obese"),
          digits = 3,
          keep.stat = c("n", "rsq", "adj.rsq"),
          no.space = TRUE)                     # R2 and adjusted R2 for each model

AIC(M2, M3, M4)                                # lower AIC & BIC = better model
BIC(M2, M3, M4)                               

# 6.5  Does region matter as a whole? (F-test)
M4_no_region <- update(M4, . ~ . - region)     # same model without the 3 region dummies
anova(M4_no_region, M4)                        # H0: all region coefficients = 0

# 6.6  Diagnostics of the improved model
par(mfrow = c(2, 2))
plot(M4)                                       # new residual plots 
par(mfrow = c(1, 1))
bptest(M4)                                     # heteroskedasticity test again
coeftest(M4, vcov = vcovHC(M4, type = "HC1"))  # robust standard errors

# 6.7  Plot of the smoker x obese interaction (M4 predictions)
grid <- expand.grid(bmi = seq(16, 53, by = 0.1), smoker = c("no", "yes"))
grid$age      <- 40                              # example profile: 40-year-old man,
grid$sex      <- "male"                          # one child, southeast
grid$children <- 1
grid$region   <- "southeast"
grid$obese    <- ifelse(grid$bmi >= 30, "yes", "no")
grid$pred     <- predict(M4, newdata = grid)

plot(ins$bmi, ins$charges, pch = 16, cex = 0.6,
     col = ifelse(ins$smoker == "yes", "#E8A57C80", "#8FB2D680"),
     xlab = "BMI", ylab = "Annual charges (USD)", bty = "n",
     main = "M4: the cost of smoking jumps at BMI 30")
for (s in c("no", "yes")) for (o in c("no", "yes")) {
  g <- grid[grid$smoker == s & grid$obese == o, ]
  lines(g$bmi, g$pred, lwd = 4, col = ifelse(s == "yes", "#BF6F3C", "#2E5C8A"))
}
abline(v = 30, lty = 2)
legend("topleft", c("Non-smokers", "Smokers"), lwd = 4,
       col = c("#2E5C8A", "#BF6F3C"), bty = "n")



# 7. PRICING WITH LEGALLY ALLOWED FACTORS ONLY ------------


# 7.1  Model with only the factors US law (ACA) allows for pricing
M_legal <- lm(charges ~ age + I(age^2) + smoker + region + children, data = ins)
summary(M_legal)                                 # no sex, no BMI, no obesity

# 7.2  How much explanatory power is lost?
c(full_M4 = summary(M4)$adj.r.squared,
  legal   = summary(M_legal)$adj.r.squared)      # adjusted R2 of both models

# 7.3  Who is over- or underpriced under legal pricing?
ins$price_gap <-ins$charges - fitted(M_legal) # (actual cost - predicted price) to see the overshoot / undershoot of the model 
aggregate(price_gap ~ smoker + obese , data = ins, FUN = mean)  # avg error per smoking & obese group 
aggregate(price_gap ~ sex, data = ins, FUN = mean) 

#7.4 Total yearly gap for obese smokers 
sum(ins$price_gap[ins$smoker =="yes" & ins$obese == "yes"])


# 7.5  Example customers: true expected cost vs legal price
customers <- data.frame(age = c(30, 30, 50, 50), sex = "male", bmi = c(25, 34, 25, 34),
                        children = 1, region = "southeast", smoker = "yes")
customers$obese <- factor(ifelse(customers$bmi >= 30, "yes", "no"), levels = c("no", "yes"))
customers$cost_M4     <- round(predict(M4, newdata = customers))       # expected cost (full model)
customers$price_legal <- round(predict(M_legal, newdata = customers))  # price allowed by law
customers$gap         <- customers$cost_M4 - customers$price_legal     # positive gap =>  insurer loses money
customers


# 8. LOGISTIC REGRESSION: WHO BECOMES A HIGH-COST CUSTOMER? ------------

# 8.1  Estimate the model (high_cost = 1 if in the top 25% of charges)
L1 <- glm(high_cost ~ age + sex + bmi + children + smoker + region,  
          data = ins, family = "binomial")                          
summary(L1)                                                          # coefficients are in log-odds; check signs and p-values


# 8.2  Odds ratios
odds_ratios <- exp(coef(L1))       # exp() turns log-odds coefficients into odds ratios
round(odds_ratios, 3)              # OR > 1 raises the odds of being high-cost, OR < 1 lowers them

# 8.3  Predicted probabilities for example customers
scenarios <- data.frame(age = c(30, 50, 30, 50),          # 4 example customers: young/old
                        sex = "male", bmi = c(25, 25, 34, 34),  # normal weight / obese
                        children = 1, region = "southeast",     # same for all 4
                        smoker = "no")                          # first as non-smokers
scenarios$p_non_smoker <- round(predict(L1, newdata = scenarios,
                                        type = "response"), 3)  # "response" = probability (0 to 1)
scenarios$smoker <- "yes"                                 # same 4 people, now as smokers
scenarios$p_smoker <- round(predict(L1, newdata = scenarios,
                                    type = "response"), 3)  # their probability as smokers
scenarios    

# 8.4 AME (Average marginal effects)  in probability points
p_hat <- predict(L1, type = "response")                                    # predicted probability for each of the 1,337 people
round(mean(p_hat * (1- p_hat)) * coef(L1)[c("age", "bmi", "children")], 4) # effect of +1 unit on the probability, averaged over everyone



# 8.5  How well does the model classify? (cut-off 0.5)
predicted_class <- ifelse(p_hat > 0.5, 1, 0)              # predicts "high-cost" if probability above 50%
table(Predicted = predicted_class, Actual = ins$high_cost) # confusion matrix
mean(predicted_class == ins$high_cost)                    # accuracy 



# 9. SAVE THE KEY FIGURES FOR THE README ------------

dir.create("images", showWarnings = FALSE)       # folder for the exported plots

# 9.1  Interaction plot: the cost of smoking jumps at BMI 30 (M4 predictions)
png("images/interaction_plot.png", width = 1600, height = 900, res = 150)
plot(ins$bmi, ins$charges, pch = 16, cex = 0.6,
     col = ifelse(ins$smoker == "yes", "#E8A57C80", "#8FB2D680"),
     xlab = "BMI", ylab = "Annual charges (USD)", bty = "n",
     main = "M4: crossing BMI 30 adds about $18,800 for smokers")
for (s in c("no", "yes")) for (o in c("no", "yes")) {
  g <- grid[grid$smoker == s & grid$obese == o, ]
  lines(g$bmi, g$pred, lwd = 4, col = ifelse(s == "yes", "#BF6F3C", "#2E5C8A"))
}
abline(v = 30, lty = 2)
legend("topleft", c("Non-smokers", "Smokers"), lwd = 4,
       col = c("#2E5C8A", "#BF6F3C"), bty = "n")
dev.off()

# 9.2  Residuals vs fitted before (M2) and after (M4) the interaction
png("images/diagnostics_m2_vs_m4.png", width = 1800, height = 750, res = 150)
par(mfrow = c(1, 2))
plot(M2, which = 1, main = "M2 (before)", caption = "")
plot(M4, which = 1, main = "M4 (after, + smoker x obese)", caption = "")
par(mfrow = c(1, 1))
dev.off()

# 9.3  Cross-subsidy: average price gap under legal pricing (section 7.3)
gaps <- aggregate(price_gap ~ smoker + obese, data = ins, FUN = mean)
gaps$label <- paste(ifelse(gaps$smoker == "yes", "Smoker", "Non-smoker"),
                    ifelse(gaps$obese == "yes", "with obesity", "without obesity"), sep = ", ")
png("images/cross_subsidy.png", width = 1600, height = 800, res = 150)
par(mar = c(5, 14, 4, 2))
bp <- barplot(gaps$price_gap, names.arg = gaps$label, horiz = TRUE, las = 1,
              col = ifelse(gaps$price_gap > 0, "#BF6F3C", "#2E5C8A"), border = NA,
              xlim = c(-13000, 13000),
              xlab = "Average actual cost minus legal price (USD)",
              main = "Under legal pricing, normal-weight smokers subsidise smokers with obesity")
abline(v = 0)
text(gaps$price_gap, bp, labels = paste0(ifelse(gaps$price_gap > 0, "+", ""),
                                         trimws(format(round(gaps$price_gap), big.mark = ","))),
     pos = ifelse(gaps$price_gap > 0, 4, 2), cex = 0.9)
par(mar = c(5, 4, 4, 2))
dev.off()