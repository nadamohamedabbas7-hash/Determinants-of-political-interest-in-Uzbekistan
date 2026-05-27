#----------------------------------------------------------
# Load packages
#----------------------------------------------------------
library(readxl)
library(dplyr)
library(DescTools)
library(vcd)
library(ggplot2)
library(forcats)
library(car)
library(pROC)
library(tidyr)

#----------------------------------------------------------
# Import the data
#----------------------------------------------------------
df <- read_excel("D:/CAT.xlsx")
summary(df) # variables are numeric → convert to categorical/factor

#----------------------------------------------------------
# Variable Dictionary (Provided)
#----------------------------------------------------------
# y               → Q199: Interest in politics (independent)
# socialmedia     → Q207: Information source: Social media
# impofdemocracy  → Q250: Importance of democracy
# liberty         → Q234A: How much the political system allows people to have a say
# Income          → Q288R: Income level
# age             → X003R2: Age recoded (3 intervals)
# sex             → Q260: Sex
# education       → Q275R: Highest educational level
# socialclass     → Q287: Social class (subjective)
# employmentstatus→ Q279: Employment status
# urbrural        → H_URBRURAL: Urban–Rural

#==========================================================
# CONVERT VARIABLES TO FACTORS
#==========================================================
df$y <- factor(df$y, 
               levels = c(4,3,2,1,-1,-2,-4,-5),
               labels = c("Not at all interested", "Not very interested",
                          "Somewhat interested", "Very interested",
                          "Don't know", "No answer", "Not asked", "Missing; Not available"),
               ordered = TRUE)

df$socialmedia <- factor(df$socialmedia,
                         levels = c(1,2,3,4,5,-1,-2,-4,-5),
                         labels = c("Daily", "Weekly", "Monthly", "Less than monthly", "Never",
                                    "Don't know", "No answer", "Not asked", "Missing"),
                         ordered = TRUE)

df$impofdemocracy <- factor(df$impofdemocracy,
                            levels = c(1,2,3,4,5,6,7,8,9,10,-1,-2,-4,-5),
                            labels = c("Not at all important", "2", "3", "4", "5", "6", "7", "8", "9",
                                       "Absolutely important", "Don't know", "No answer", 
                                       "Not asked", "Missing"))

df$liberty <- factor(df$liberty,
                     levels = c(1,2,3,4,5,-1,-2,-4,-5), 
                     labels = c("Not at all", "Very little", "Some", "A lot", "A great deal",
                                "Don't know", "No answer", "Not asked", "Missing"),
                     ordered = TRUE)

df$Income <- factor(df$Income,
                    levels = c(1,2,3,-1,-2,-4,-5),
                    labels = c("Low", "Medium", "High",
                               "Don't know", "No answer", "Not asked", "Missing"),
                    ordered = TRUE)

df$age <- factor(df$age,
                 levels = c(1,2,3,-1,-2,-4,-5),
                 labels = c("16-29 years", "30-49 years", "50 years and over",
                            "Don't know", "No answer", "Not asked", 
                            "Missing; Not available; AU: Other"))

df$sex <- factor(df$sex,
                 levels = c(1,2,-2,-4,-5),
                 labels = c("Male", "Female", "No answer", "Not asked",
                            "Missing; Not available; AU: Other"))

df$education <- factor(df$education,
                       levels = c(1,2,3,-1,-2,-4,-5),
                       labels = c("Lower", "Middle", "Higher", "Don't know",
                                  "No answer", "Not asked", "Missing; Not available"),
                       ordered = TRUE)

df$socialclass <- factor(df$socialclass,
                         levels = c(5,4,3,2,1,-1,-2,-4,-5),
                         labels = c("Lower class", "Working class", "Lower middle class",
                                    "Upper middle class", "Upper class",
                                    "Don't know", "No answer", "Not asked", "Missing; Not available"),
                         ordered = TRUE)

df$employmentstatus <- factor(df$employmentstatus,
                              levels = c(1,2,3,4,5,6,7,8,-1,-2,-4,-5),
                              labels = c("Full time (30 hours a week or more)", 
                                         "Part time (less than 30 hours a week)",
                                         "Self employed", "Retired/pensioned",
                                         "Housewife not otherwise employed", "Student",
                                         "Unemployed", "Other", "Don't know", "No answer",
                                         "Not asked", "Missing; Not available"))

df$urbrural <- factor(df$urbrural,
                      levels = c(1,2,-5,-4),
                      labels = c("Urban", "Rural", "No answer; Missing", "Not asked"))

#==========================================================
# FREQUENCY TABLES FOR EACH VARIABLE 
#==========================================================
table(df$y)
table(df$age)
table(df$sex)
table(df$education)
table(df$socialclass)
table(df$employmentstatus)
table(df$urbrural)
table(df$socialmedia)
table(df$impofdemocracy)
table(df$liberty)
table(df$Income)

#==========================================================
# CLEANING: REMOVE NON-SUBSTANTIVE ANSWERS
#==========================================================
categories_to_remove <- c(
  "Don't know", "No answer", "Not asked", "Missing; Not available",
  "Missing; Unknown", "Other", "Missing"
)

df_clean <- df[!apply(df, 1, function(row) any(row %in% categories_to_remove)), ]
df_clean[] <- lapply(df_clean, function(x) if(is.factor(x)) droplevels(x) else x)

#==========================================================
# RECODING
#==========================================================
# Merge lower class categories
df_clean$socialclass <- fct_recode(df_clean$socialclass,
                                   "Working/lower class" = "Lower class",
                                   "Working/lower class" = "Working class")

# Employment status → Two categories
df_clean$employmentstatus <- fct_recode(df_clean$employmentstatus,
                                        "Inside labour force"  = "Full time (30 hours a week or more)",
                                        "Inside labour force"  = "Part time (less than 30 hours a week)",
                                        "Inside labour force"  = "Self employed",
                                        "Inside labour force"  = "Unemployed",
                                        "Outside labour force" = "Retired/pensioned",
                                        "Outside labour force" = "Housewife not otherwise employed",
                                        "Outside labour force" = "Student")

# Combine Monthly + Less than monthly
df_clean$socialmedia <- fct_recode(df_clean$socialmedia,
                                   "Monthly" = "Less than monthly")

# Democracy importance → Two categories
df_clean$impofdemocracy <- fct_recode(df_clean$impofdemocracy,
                                      "Less important" = "Not at all important",
                                      "Less important" = "2",
                                      "Less important" = "3",
                                      "Less important" = "4",
                                      "Less important" = "5",
                                      "Less important" = "6",
                                      "Less important" = "7",
                                      "More important" = "8",
                                      "More important" = "9",
                                      "More important" = "Absolutely important")

# Liberty → Two categories
df_clean$liberty <- fct_recode(df_clean$liberty,
                               "Important" = "A great deal",
                               "Important" = "A lot",
                               "Important" = "Some",
                               "Not important" = "Very little",
                               "Not important" = "Not at all")

#==========================================================
# FREQUENCY TABLES AFTER CLEANING
#==========================================================
table(df_clean$y)
table(df_clean$age)
table(df_clean$sex)
table(df_clean$education)
table(df_clean$socialclass)
table(df_clean$employmentstatus)
table(df_clean$urbrural)
table(df_clean$socialmedia)
table(df_clean$impofdemocracy)
table(df_clean$liberty)
table(df_clean$Income)

#==========================================================
# TWO-WAY CONTINGENCY TABLES + CHI-SQUARE + GAMMA
#==========================================================
table1  <- table(df_clean$y, df_clean$age)
chisq.test(table1, correct = FALSE)
DescTools::GoodmanKruskalGamma(table1, conf.level = 0.95)

table2  <- table(df_clean$y, df_clean$sex)
chisq.test(table2, correct = FALSE)
DescTools::GoodmanKruskalGamma(table2, conf.level = 0.95)

table3  <- table(df_clean$y, df_clean$education)
chisq.test(table3, correct = FALSE)
DescTools::GoodmanKruskalGamma(table3, conf.level = 0.95)

table4  <- table(df_clean$y, df_clean$socialclass)
chisq.test(table4, correct = FALSE)
DescTools::GoodmanKruskalGamma(table4, conf.level = 0.95)

table5  <- table(df_clean$y, df_clean$employmentstatus)
chisq.test(table5, correct = FALSE)
DescTools::GoodmanKruskalGamma(table5, conf.level = 0.95)

table6  <- table(df_clean$y, df_clean$urbrural)
chisq.test(table6, correct = FALSE)
DescTools::GoodmanKruskalGamma(table6, conf.level = 0.95)

table7  <- table(df_clean$y, df_clean$socialmedia)
chisq.test(table7, correct = FALSE)
DescTools::GoodmanKruskalGamma(table7, conf.level = 0.95)

table8 <- table(df_clean$y, df_clean$impofdemocracy)
chisq.test(table8, correct = FALSE)
DescTools::GoodmanKruskalGamma(table8, conf.level = 0.95)

table9 <- table(df_clean$y, df_clean$liberty)
chisq.test(table9, correct = FALSE)
DescTools::GoodmanKruskalGamma(table9, conf.level = 0.95)

table10 <- table(df_clean$y, df_clean$Income)
chisq.test(table10, correct = FALSE)
DescTools::GoodmanKruskalGamma(table10, conf.level = 0.95)

#==========================================================
# THREE-WAY CONTINGENCY (MANTEL-HAENSZEL)
#==========================================================
mantelhaen.test(xtabs(~ y + liberty + age,     data = df_clean))
mantelhaen.test(xtabs(~ y + liberty + Income,  data = df_clean))
mantelhaen.test(xtabs(~ y + liberty + urbrural,data = df_clean))

mantelhaen.test(xtabs(~ y + sex + age,         data = df_clean))
mantelhaen.test(xtabs(~ y + sex + Income,      data = df_clean))
mantelhaen.test(xtabs(~ y + sex + urbrural,    data = df_clean))

#==========================================================
# THREE-WAY CONTINGENCY GRAPHS
#==========================================================
mosaic(
  xtabs(~ y + sex + urbrural, data = df_clean),
  shade = TRUE,
  legend = TRUE,
  labeling_args = list(
    rot_labels = c(45, 0),
    abbreviate = TRUE,
    minlength = 4,
    offset_varnames = 1.5
  ),
  spacing = spacing_equal(unit(2, "mm"))
)

mosaic(
  xtabs(~ y + sex + Income, data = df_clean),
  shade = TRUE,
  legend = TRUE,
  labeling_args = list(
    rot_labels = c(45, 0),
    abbreviate = TRUE,
    minlength = 4,
    offset_varnames = 1.5
  ),
  spacing = spacing_equal(unit(2, "mm"))
)

ggplot(df_clean, aes(x = liberty, fill = forcats::fct_rev(y))) +
  geom_bar(position = "fill") +
  facet_wrap(~ age) +
  ylab("Proportion") +
  ggtitle("Political Interest (y) by Liberty, controlled by Age") +
  labs(fill = "Interest in Politics")

ggplot(df_clean, aes(x = liberty, fill = forcats::fct_rev(y))) +
  geom_bar(position = "fill") +
  facet_wrap(~ urbrural) +
  ylab("Proportion") +
  ggtitle("Political Interest (y) by Liberty, controlled by Urban-Rural") +
  labs(fill = "Interest in Politics")

#==========================================================
# Create Binary Dependent Variable: Political Interest (y_bin)
#==========================================================
df_clean$y_bin <- factor(
  ifelse(df_clean$y %in% c("Somewhat interested", "Very interested"), 1, 0),
  levels = c(0, 1),
  labels = c("Not interested", "Interested")
)

#----------------------------------------------------------
# VARIABLES TO PLOT (ORDINAL)
#----------------------------------------------------------
ordinal_vars <- c("age", "education", "socialclass", "Income", "socialmedia")

#----------------------------------------------------------
# LOOP THROUGH VARIABLES AND PLOT S-SHAPED
#----------------------------------------------------------
for(v in ordinal_vars){
  
  cat("\n===========================\n")
  cat(" Plotting for:", v, "\n")
  cat("===========================\n")
  
  # Drop unused factor levels
  df_clean[[v]] <- droplevels(df_clean[[v]])
  
  # Calculate proportions by category
  prop_data <- df_clean %>%
    group_by(.data[[v]]) %>%
    summarize(
      n_total        = n(),
      n_interested   = sum(y_bin == "Interested"),
      n_not          = sum(y_bin == "Not interested"),
      prop_interested = n_interested / n_total,
      prop_not       = n_not / n_total
    )
  
  # Merge proportions back
  df_clean <- right_join(df_clean, prop_data, by = v)
  
  # Plot proportion of Interested
  print(
    ggplot(prop_data, aes(x = .data[[v]], y = prop_interested)) +
      geom_point(size = 3, color = "blue") +
      geom_line(group = 4, color = "blue") +
      labs(
        title = paste("Proportion of Interested by", v),
        x = v,
        y = "Proportion Interested"
      ) +
      theme_minimal()
  )
}

#----------------------------------------------------------
# Combine Middle class categories
#----------------------------------------------------------

df_clean$socialclass <- fct_recode(
  df_clean$socialclass,
  "Working/lower class" = "Working/lower class",  # keep original
  "Working/lower class" = "Lower middle class",   # merge with lower
  "Middle class"        = "Upper middle class"   # recode upper middle
)

# Drop unused levels
df_clean$socialclass <- droplevels(df_clean$socialclass)

# Calculate proportions by socialclass
prop_data <- df_clean %>%
  group_by(socialclass) %>%
  summarize(
    n_total        = n(),
    n_interested   = sum(y_bin == "Interested"),
    n_not          = sum(y_bin == "Not interested"),
    prop_interested = n_interested / n_total,
    prop_not       = n_not / n_total
  )

# Merge back
df_clean <- right_join(df_clean, prop_data, by = "socialclass")

# Plot
ggplot(prop_data, aes(x = socialclass, y = prop_interested)) +
  geom_point(size = 3, color = "blue") +
  geom_line(group = 4, color = "blue") +
  labs(
    title = "Proportion of Interested by Social Class (Middle combined)",
    x = "Social Class",
    y = "Proportion Interested"
  ) +
  theme_minimal()

#----------------------------------------------------------
# 1. Full Logistic Regression (all predictors)
#----------------------------------------------------------
logistic_model_all <- glm(
  y_bin ~ age + education + socialclass + Income + socialmedia + sex + liberty + impofdemocracy + employmentstatus + urbrural,
  data = df_clean,
  family = binomial
)

summary(logistic_model_all)

#----------------------------------------------------------
# 2. Odds Ratios and 95% CI
#----------------------------------------------------------
options(scipen = 999)  # avoid scientific notation
exp(coef(logistic_model_all))  # OR only
exp(cbind(OR = coef(logistic_model_all), confint(logistic_model_all)))  # OR + 95% CI

#----------------------------------------------------------
# 3. Multicollinearity Check
#----------------------------------------------------------
vif(logistic_model_all)  # VIF for each predictor

#----------------------------------------------------------
# 4. Deviance & Likelihood Ratio Test
#----------------------------------------------------------
dev_diff <- with(logistic_model_all, null.deviance - deviance)
df_diff  <- with(logistic_model_all, df.null - df.residual)
p_value  <- with(logistic_model_all, 1 - pchisq(dev_diff, df_diff))

dev_diff
df_diff
p_value

anova(logistic_model_all, test = "Chisq")  # sequential test

#----------------------------------------------------------
# 5. Predictions & Confusion Matrix (default 0.5 cutoff)
#----------------------------------------------------------
predictions_all <- predict(logistic_model_all, type = "response")
table(df_clean$y_bin, predictions_all > 0.5)

#----------------------------------------------------------
# 6. ROC Curve & AUC (full model)
#----------------------------------------------------------
df_clean$pred_prob_all <- predictions_all
roc_obj_all <- roc(df_clean$y_bin, df_clean$pred_prob_all)
auc_value_all <- round(as.numeric(auc(roc_obj_all)), 3)
auc_value_all

pROC::ggroc(roc_obj_all, legacy.axes = TRUE, linewidth = 1.4, colour = "darkblue") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "gray50", size = 1) +
  labs(
    title = paste("ROC Curve — Full Model — AUC =", auc_value_all),
    x = "False Positive Rate (1 − Specificity)",
    y = "True Positive Rate (Sensitivity)"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold"))

#----------------------------------------------------------
# 7. Sensitivity & Specificity vs Threshold (full model)
#----------------------------------------------------------
roc_data_all <- coords(roc_obj_all, "all", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE) %>% 
  as.data.frame() %>%
  pivot_longer(cols = c(sensitivity, specificity),
               names_to = "metric",
               values_to = "value")

ggplot(roc_data_all, aes(x = threshold, y = value, color = metric)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("sensitivity" = "darkblue", "specificity" = "darkred")) +
  labs(title = "Sensitivity and Specificity by Threshold — Full Model",
       x = "Threshold (predicted probability)",
       y = "Rate",
       color = "") +
  theme_minimal() +
  theme(legend.position = "bottom")

#----------------------------------------------------------
# 8. Reduced Logistic Regression (significant predictors)
#----------------------------------------------------------
logistic_model_sig <- glm(
  y_bin ~ socialmedia + sex + liberty + impofdemocracy,
  data = df_clean,
  family = binomial
)

summary(logistic_model_sig)

# Odds Ratios and 95% CI
exp(coef(logistic_model_sig))
exp(cbind(OR = coef(logistic_model_sig), confint(logistic_model_sig)))

# Deviance & Likelihood Ratio Test
dev_diff_sig <- with(logistic_model_sig, null.deviance - deviance)
df_diff_sig  <- with(logistic_model_sig, df.null - df.residual)
p_value_sig  <- with(logistic_model_sig, 1 - pchisq(dev_diff_sig, df_diff_sig))

dev_diff_sig
df_diff_sig
p_value_sig

anova(logistic_model_sig, test = "Chisq")

# Predictions & Confusion Matrix (default 0.5 cutoff)
predictions_sig <- predict(logistic_model_sig, type = "response")
table(df_clean$y_bin, predictions_sig > 0.5)

# ROC Curve & AUC (reduced model)
df_clean$pred_prob_sig <- predictions_sig
roc_obj_sig <- roc(df_clean$y_bin, df_clean$pred_prob_sig)
auc_value_sig <- round(as.numeric(auc(roc_obj_sig)), 3)
auc_value_sig

pROC::ggroc(roc_obj_sig, legacy.axes = TRUE, linewidth = 1.4, colour = "darkblue") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "gray50", size = 1) +
  labs(
    title = paste("ROC Curve — Reduced Model — AUC =", auc_value_sig),
    x = "False Positive Rate (1 − Specificity)",
    y = "True Positive Rate (Sensitivity)"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold"))

# Sensitivity & Specificity vs Threshold (reduced model)
roc_data_sig <- coords(roc_obj_sig, "all", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE) %>% 
  as.data.frame() %>%
  pivot_longer(cols = c(sensitivity, specificity),
               names_to = "metric",
               values_to = "value")

ggplot(roc_data_sig, aes(x = threshold, y = value, color = metric)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("sensitivity" = "darkblue", "specificity" = "darkred")) +
  labs(title = "Sensitivity and Specificity by Threshold — Reduced Model",
       x = "Threshold (predicted probability)",
       y = "Rate",
       color = "") +
  theme_minimal() +
  theme(legend.position = "bottom")

#----------------------------------------------------------
# 9. Optimal Threshold & Confusion Matrix (Reduced Model)
#----------------------------------------------------------
# Create predicted classes using cutoff 0.78
New_Prediction <- ifelse(df_clean$pred_prob_sig >= 0.78, 1, 0)
df_clean$pred_class_cutoff <- New_Prediction

# Confusion matrix
conf_matrix <- table(Actual = df_clean$y_bin, Predicted = df_clean$pred_class_cutoff)

# Accuracy
accuracy <- sum(diag(conf_matrix)) / sum(conf_matrix)

# Sensitivity (True Positive Rate)
sensitivity <- conf_matrix["Interested","1"] / sum(conf_matrix["Interested",])

# Specificity (True Negative Rate)
specificity <- conf_matrix["Not interested","0"] / sum(conf_matrix["Not interested",])

# Print metrics
accuracy
sensitivity
specificity
