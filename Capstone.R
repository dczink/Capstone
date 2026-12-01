
# Protip: highlight install.packages block and ctrl+Shift+C to uncomment on windows

# install.packages("glmmTB")
# install.packages("dplyr")
# install.packages("tidyr")
# install.packages("ggplot2")
# install.packages("broom.mixed")
# install.packages("gt")
# install.packages("DHARMa")
# install.packages("performance")
# install.packages("remotes")

#package was too old?? for R version to load the biblical way; install directly from github
remotes::install_github("lightbluetitan/CardioDataSets") 

library(glmmTMB)
library(dplyr)
library(tidyr)
library(ggplot2)
library(broom.mixed)
library(gt)
library(DHARMa)
library(performance)
library(CardioDataSets)

#load the dataset: heartdisease_tbl_df from CardioDataSets package
data <- heartdisease_tbl_df

#selection of the 4 predictor variables and outcome
data.clean <- data |>
  select(Age, # age of the individual
         Sex, # sex of the individual: male or female
         BP, # resting blood pressure
         Cholesterol, # serum cholesterol (mg/dl)
         HeartDisease # heart disease presence yes or no (outcome)
  ) |>
  #remove rows with missing values
  drop_na() |>
  # change values of outcome variables to 0 and 1 in a new variable for reference coding
  mutate(HeartDiseaseBin = case_when(HeartDisease=="No" ~ 0, 
                                     HeartDisease=="Yes" ~ 1,
                                     TRUE ~ NA)) |>
  #convert back to a factor new variable reverts to number vector
  mutate_at(6, as.factor) 

n <- nrow(data.clean)

## Descriptives

descriptives <- data.clean |>
  #get descriptive statistics per continuous variable
  summarize(across(c(Age, BP, Cholesterol), 
                   list(mean = mean, 
                        sd = sd, 
                        min = min, 
                        max = max)
  )) |>
  pivot_longer(     #converts columns into rows (wide to long) 
    everything(),   #for everything in descriptives dataset
    names_to = c("variable", ".value"),   #separates variable names from column value
    names_sep = "_"  #specifies that they are currently separated by an underscore in the descriptives dataframe
  )

descriptives |>
  gt() |> 
  tab_header(
    title = "Table 1: Descriptive Statistics for Age, Blood Pressure, and Cholesterol"
  ) |>#creates a table with descriptives dataframe
  fmt_number(columns = where(is.numeric), decimals = 2) #formats any numeric data with 2 decimals of rounding

n_sex <- data.clean |>
  count(Sex)

data.clean |>
  count(Sex) |>
  gt() |> # creates a table for how many males and females in dataset
  tab_header(
    title = "Table 2: Counts for Males and Females"
  ) 

n_HD <- data.clean |>
  count(HeartDisease)

data.clean |>
  count(HeartDisease) |>  #Uses original HeartDisease varibale with yes/no labels for readability
  gt() |> #creates a table of counts for how many individuals do and do not have Heart Disease
  tab_header(
    title = "Table 3: Counts for Heart Disease Presence Yes or No"
  )

#Fit a generalized linear model with no predictors and a link function
Null <- glmmTMB(HeartDiseaseBin ~ 1,
                data = data.clean,
                family = binomial(link = "logit"))

#Fit a generalized linear model with one predictor and a link function
Model_1 <- glmmTMB(HeartDiseaseBin ~ BP,
                   data = data.clean,
                   family = binomial(link = "logit"))

#Fit a generalized linear model with two predictors and a link function
Model_2 <- glmmTMB(HeartDiseaseBin ~ BP + Cholesterol,
                   data = data.clean,
                   family = binomial(link = "logit"))

#Fit a generalized linear model with three predictors and a link function
Model_3 <- glmmTMB(HeartDiseaseBin ~ BP + Cholesterol + Age,
                   data = data.clean,
                   family = binomial(link = "logit"))

#Fit a generalized linear model with four predictors and a link function
Model_4 <- glmmTMB(HeartDiseaseBin ~ BP + Cholesterol + Age + Sex,
                   data = data.clean,
                   family = binomial(link = "logit"))

# return the summaries and coeffiecients for each model
summary(Null)
summary(Model_1)
summary(Model_2)
summary(Model_3)
summary(Model_4)

#test for nested models
anova <- anova(Null, Model_1, Model_2, Model_3, Model_4)

#test for overall model performance
glance_null <- broom.mixed::glance(Null)
glance1 <- broom.mixed::glance(Model_1)
glance2 <- broom.mixed::glance(Model_2)
glance3 <- broom.mixed::glance(Model_3)
glance4 <- broom.mixed::glance(Model_4)

#combine the performance tests into one dataframe by rows 
performance <- rbind(glance_null,
                     glance1, 
                     glance2, 
                     glance3, 
                     glance4)

#create a list of the model names for the combined table
models <- c(
  "Null: Null",
  "Model 1: BP",
  "Model 2: + Cholesterol",
  "Model 3: + Age",
  "Model 4: + Sex")

#combine the dataframes for the nested and model performance tests by columns
comparison<- cbind(Model = models,
                   performance, 
                   anova) # for some reason anova returns AIC and BIC creating duplicated names at this point

#duplicated columns breaking code at dplyr select in next chunk (requires unique)
comparison <- comparison |>
  janitor::clean_names() |>  #use janitor to create unique names for columns
  select(model,              #select first instance of aic, bic, loglik, and deviance
         log_lik,            #night as well just select needed variables for table below here
         aic,                # two birds with one stone if you will 
         bic,
         deviance,
         df_residual,
         chi_df,
         chisq,
         pr_chisq)

comparison |>
  gt() |>
  tab_header(
    title = "Table 4: Model Comparisons by Overall Performance and incremental Improvements"
  ) |>
  cols_label(
    model = "Model",
    aic = "AIC",
    bic = "BIC",
    log_lik = "Log-likelihood",
    deviance = "Deviance",
    df_residual = "Residual.df",
    chi_df = "Nested df",
    chisq = "Nested F",
    pr_chisq = "Nested p"
  ) |>
  fmt_number(
    columns = c(
      aic,
      bic,
      log_lik,
      deviance,
      chisq
    ),
    decimals = 2
  ) |>
  fmt(
    columns = pr_chisq,
    fns = function(x) {
      ifelse(
        is.na(x),
        "—",
        ifelse(x < .001, "< .001", sprintf("%.3f", x))
      )
    }) |>
  sub_missing(
    columns = c(chi_df, chisq),
    missing_text = "—"
  ) |>
  tab_spanner(
    label="Overall Performance",
    columns = c(aic, bic, log_lik, deviance, df_residual)
  )|>
  tab_spanner(
    label="Incremental Improvements",
    columns = c(chi_df, chisq, pr_chisq)
  )

best.row <- comparison |>
  filter(pr_chisq < .05) |>   # keeps rows where the likelihood ratio test is significant
  slice_tail(n = 1)  # takes the last significant row

#creating an object for inline code calling
best.name <- best.row$model

#matches the best name object to the actual name of the model
best.model <- switch(
  best.name,
  "Null: Null" = Null,
  "Model 1: BP" = Model_1,
  "Model 2: + Cholesterol" = Model_2,
  "Model 3: + Age" = Model_3,
  "Model 4: + Sex" = Model_4
  )

## Assumption Checks

#setting the seed makes sure that it is reproducible as another seed will produce another result
set.seed(9041) 

#checks how well the model fits the data with the DHARMa residuals simulation
residual.sim <- simulateResiduals(Model_4, n = 500, plot = FALSE)

# QQ and residuals vs predicted plots
plot(residual.sim)

#shows correlation between variables using the variance inflation factor
check_collinearity(Model_4)

#variance inflation factor plot
plot(check_collinearity(Model_4))

#uses cooks distance to test for influential outliers

testOutliers(residual.sim)

#calculates events per coefficient and saves to objects for easy inline code
event <- sum(data.clean$HeartDiseaseBin == 1)  #how many individuals had heart disease
nonevent <- sum(data.clean$HeartDiseaseBin == 0)   #how many individuals did not have heart disease
coef <- length(fixef(Model_4)$cond) #finds the number of coefficients

EVP <- event/coef

results <- broom.mixed::tidy(best.model,  #converts to dataframe
                             effects = "fixed",  #because models are not fitted with a random intercept
                             component = "cond",   #because this is a conditional model
                             conf.int = TRUE,   #we want to calculate confidence intervals
                             conf.level = 0.95)  #confidence intervals should be set at 95%

#make a table
results |>
  select(
    term,
    estimate,
    std.error,
    conf.low,
    conf.high,
    p.value
  ) |>
  gt() |>
  tab_header(
    title = "Table 5: Coefficients for Model 4",
  ) |>
  cols_label(
    term = "Predictor",
    estimate = "Estimate",
    std.error = "SE",
    conf.low = "Lower",
    conf.high = "Upper",
    p.value = "p"
  ) |>
  fmt_number(
    columns = c(
      estimate,
      std.error,
      conf.low,
      conf.high
    ), decimals = 2
  ) |>
  fmt(
    columns = p.value,
    fns = function(x) {
      ifelse(
        x < .001,
        "< .001",
        sprintf("%.3f", x)
      )}) |>
  tab_spanner(
    label="95% CI",
    columns = c(conf.low, conf.high)
  )

#transform to log-odds
LO <- fixef(Model_4)  #extracts the fixed effects from the model
LO

#transform to odds ratios
OR <- exp(LO$cond)
OR

#transform confidence intervals to odds ratio scale
OR_CI <- exp(confint(Model_4, parm = "beta_")) 
OR_CI <- as.data.frame(OR_CI) 

#make a list of variables for a variable column
Variables <- c("Intercept", "BP", "Cholesterol", "Age", "Sex:Male") 

#combine the variable column with the odds ratio columns
OR_CI <- cbind(Variables, OR_CI) |>
  #change row names because the "%" in CI column names is throwing an error in the rename function
  janitor::clean_names() 

#okay NOW I can change the cursed CI names
OR_CI <- OR_CI |>
  rename(Variables = variables,   # i can't tell you why I capitalized solely for the arguments
         Low = x2_5_percent, 
         High = x97_5_percent,    
         Estimate = estimate) |>   # and again... vibes, i guess
  slice_tail(n = 4)  #remove the intercept row because I only want predictors in the plot

## Coefficient plot of Odds ratios
ggplot(OR_CI, aes(x = Estimate, y = Variables)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "black") +  # OR = 1 means no effect
  geom_pointrange(aes(xmin = Low, xmax = High)) +
  labs(title = "Figure 4: Odds Ratios for Risk Factors of Heart Disease",
       x = "Odds ratio (Risk of Heart Disease)", 
       y = "Risk Factors") +
  theme_classic() 
