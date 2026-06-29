library(tidyverse)
library(naniar)
library(skimr)
library(visdat)
library(MASS)
library(nlme)
library(lmerTest)
library(gtsummary)
library(gtable)
library(kableExtra)
library(gt)
library(labelled)
library(tidyverse)
library(readxl)
library(lme4)



# Data Transforms and Initial Tables_____________________________________

## Table 1

data <- read.csv("lch.data_2.csv") 
data$edu <- ifelse(data$edu == "HSorLower", "HS or Lower", "College or Higher")

data <- data %>%
  mutate(edu = as.factor(edu)) %>%
  mutate(edu = fct_relevel(edu, c("HS or Lower", "College or Higher"))) %>%
  mutate(income = fct_relevel(income, c("<50k", "50-100k", "100-200k", "200k+"))) %>%
  mutate(treatment = fct_relevel(treatment, c("Intervention", "Control")))



tab_dat_1 <- data %>%
  mutate(gender = ifelse(fem == 1, "Female", "Male"),
         trips.day.0 = trips.wk.0/7,
         race = ifelse(race == "W", "White", "Black")) %>%
  set_variable_labels(gender = "Gender",
                      age = "Age",
                      race = "Race",
                      edu = "Education Level",
                      income = "Income Bracket",
                      trips.day.0 = "Average # of Trips per Day",
                      time.out.0 = "Average # of Minutes Spent Outside the Home per Day",
                      QOL.0 = "WHO QOL Score",
                      sbp.0 = "Systolic Blood Pressure",
                      a1c.0 = "A1C",
                      rhr.0 = "Resting HR"
  ) %>%
  dplyr::select(treatment, age, gender, race, edu, income, trips.day.0, time.out.0, QOL.0, sbp.0, a1c.0, rhr.0)

# Summary table
tbl_summary(tab_dat_1, by = "treatment", statistic = list(all_continuous() ~ "{mean}±{sd}", 
                                                          all_categorical() ~ "{n} ({p}%)")) %>%
  modify_header(all_stat_cols() ~ "**{level} (n = {n})**")  %>%
  add_overall(col_label = "**Overall N = {style_number(N)}**") %>%
  modify_column_alignment(columns = everything(), align = "left") %>%
  modify_spanning_header(all_stat_cols() ~ "**No. (%) of participants**") %>%
  as_gt() %>%
  gt::fmt_markdown(columns = c(label)) %>%
  gt::tab_header(title = md("**Table 1. Baseline Demographic and Clinical Characteristics**")) %>%
  gt::opt_align_table_header(align = "left") #%>%
  #gt::gtsave("table1_2.png")


##  NA Tables/Analysis


data <- read.csv("lch.data_2.csv") 
data$edu <- ifelse(data$edu == "HSorLower", "HS or Lower", "College or Higher")

data <- data %>%
  mutate(edu = as.factor(edu)) %>%
  mutate(edu = fct_relevel(edu, c("HS or Lower", "College or Higher"))) %>%
  mutate(treatment = fct_relevel(treatment, c("Intervention", "Control")))


data_na <- data %>%
  mutate(drop_out = ifelse(is.na(trips.wk.12), "Missing", "Non-Missing"))


tab_dat_na <- data_na %>%
  mutate(gender = ifelse(fem == 1, "Female", "Male"),
         drop_out = as.factor(drop_out),
         race = ifelse(race == "W", "White", "Black")) %>%
  mutate(income = fct_relevel(income, c("<50k", "50-100k", "100-200k", "200k+"))) %>%
  set_variable_labels(gender = "Gender",
                      treatment = "Treatment",
                      age = "Age",
                      race = "Race",
                      edu = "Education Level",
                      income = "Income Bracket",
                      stratum = "Site",
                      trips.wk.0 = "Average # of Trips per Week",
                      time.out.0 = html("Average # of Minutes Spent <br> Outside the Home per Day"),
                      QOL.0 = "WHO QOL Score",
                      sbp.0 = "Systolic Blood Pressure",
                      a1c.0 = "A1C",
                      rhr.0 = "Resting HR"
  ) %>%
  dplyr::select(treatment, drop_out, age, gender, race, edu, income, stratum, trips.wk.0, time.out.0, QOL.0, sbp.0, a1c.0, rhr.0)



tbl_summary(tab_dat_na, by = "drop_out", statistic = list(all_continuous() ~ "{mean}±{sd}", 
                                                          all_categorical() ~ "{n} ({p}%)")) %>%
  modify_header(all_stat_cols() ~ "**{level} (n = {n})**")  %>%
  modify_column_alignment(columns = everything(), align = "left") %>%
  modify_spanning_header(all_stat_cols() ~ "**No. (%) of participants**") %>%
  add_p(list(all_continuous() ~ "t.test", all_categorical() ~ "chisq.test")) %>%
  as_gt() %>%
  gt::fmt_markdown(columns = c(label)) %>%
  gt::tab_header(title = md("**Table 3: Missing vs. Non-Missing**")) %>%
  gt::opt_align_table_header(align = "left") #%>%
  #gt::gtsave("table3_1.png")


data_na %>%
  filter(drop_out == "Missing") %>%
  rename(Treatment = treatment) %>%
  group_by(Treatment) %>%
  summarise(`Number of Dropouts` = n())

data_na %>%
  mutate(drop_out_tab = ifelse(drop_out == "Missing", "Non-Completed", "Completed")) %>%
  dplyr::select(drop_out_tab, treatment) %>%
  set_variable_labels(drop_out_tab = "Dropout") %>%
  rename(Treatment = treatment) %>%
  tbl_summary(by = "Treatment", statistic = list(all_continuous() ~ "{mean}±{sd}", 
                                                 all_categorical() ~ "{n} ({p}%)")) %>%
  modify_header(all_stat_cols() ~ "**{level} (n = {n})**")  %>%
  modify_column_alignment(columns = everything(), align = "left") %>%
  modify_spanning_header(all_stat_cols() ~ "**No. (%) of participants**") %>%
  add_p(list(all_continuous() ~ "t.test", all_categorical() ~ "chisq.test")) %>%
  as_gt() %>%
  gt::fmt_markdown(columns = c(label)) %>%
  gt::tab_header(title = md("**Table 2: Dropout By Treatment Group**")) %>%
  gt::opt_align_table_header(align = "left")


#  Analysis___________________________________

##  Data Prep

data <- read.csv("lch.data_2.csv") %>%
  mutate(treatment = fct_relevel(treatment, c("Intervention", "Control")))

outcomes_6 <- data %>%
  dplyr::select(ends_with("6")) %>%
  colnames()

outcomes_12 <- data %>%
  dplyr::select(ends_with("12")) %>%
  colnames()

outcomes <- data %>%
  dplyr::select(ends_with("12")) %>%
  colnames() %>%
  str_sub(end = -4)

data_list <- list()

for (i in 1:length(outcomes_6)){
  data_list[[i]] <- data %>%
    dplyr::select(id, outcomes_6[i], outcomes_12[i]) %>%
    pivot_longer(cols = -id, names_to = "visit", values_to = outcomes[i]) %>%
    mutate(visit = ifelse(grepl("6$", visit), "visit_6", "visit_12"))
}

data_mod_1 <- bind_cols(data_list) %>%
  rename(id = id...1, visit = visit...11) %>%
  dplyr::select(-starts_with("visit...") & -starts_with("id..."))

data_mod_2 <- data %>%
  dplyr::select(id, stratum, treatment, age, fem, race, edu, income, ends_with(".0")) %>%
  rename(site = stratum)


data_mod <- left_join(data_mod_1, data_mod_2, by = c("id")) %>%
  mutate_if(is.character, as.factor) %>%
  mutate(fem = as.factor(fem), treatment = as.factor(treatment))

## Helper Functions


round_z <- function(x, d, char = TRUE){
  x_dec <- x - trunc(x)
  if(abs(x) >= .1){
    if (char == TRUE){
      return(formatC(x, digits = d, format = "f"))
    }
    else{
      return(round(x, digits = d))
    }
  }
  else{
    #print("small")
    k <- 0
    while(abs(x_dec)*(10^k) < .1){
      k <- k + 1
    }
    if (char == TRUE){
      return(formatC(x, digits = d + k, format = "f"))
    }
    else{
      return(round(x, digits = d + k))
    }
    #print(x_round)
  }
}


p_val_round <- function(p_vec){
  p_out <- rep(NA, 6)
  for (i in 1:length(p_vec)){
    if(p_vec[i] >= .001 & p_vec[i] >= .1){
      p_out[i] <- as.character(round(p_vec[i], 2))
    }
    
    if(p_vec[i] >= .001 & p_vec[i] < .1){
      p_out[i] <- as.character(round(p_vec[i], 3))
    }
    
    if(p_vec[i] < .001){
      p_out[i] <- "p < .001"
    }
  }
  return(p_out)
}

## Main Models

i <- 1
n_vec <- c()
mod_list <- list()
baselines <- data_mod %>%
  dplyr::select(ends_with(".0")) %>%
  colnames()

get_mods <- function(outcomes, baselines){
  if (length(outcomes) != length(baselines)){
    print("ERROR, outcomes and baselines must have a one-to-one correspondance")
  }
  
  all_var_list <- as.list(rep(NA, length(outcomes)))
  
  for (i in 1:length(outcomes)){
    
    formula <- as.formula(paste(outcomes[i], "~", "treatment*visit+age+", baselines[i]))
    mod_list[[i]] <- nlme::lme(formula, random = list(id = ~ 1, site = ~1), data = data_mod, na.action = na.omit)
    
  }
  return(mod_list)
}

mod_list <- get_mods(outcomes, baselines)

## Checking Assumptions

for(i in 1:length(outcomes)){
  resids <- residuals(mod_list[[i]])
  fits <- fitted.values(mod_list[[i]])
  qqnorm(resids)
  plot(fits, resids)
}

## Getting Baseline Stuff for Tables and Figures (not my most efficient code but it was 3am)

baseline_means_0 <- data_mod %>%
  dplyr::select(ends_with(".0") | treatment) %>%
  group_by(treatment) %>%
  mutate_at(vars(ends_with(".0")), ~ mean(., na.rm = TRUE)) %>%
  unique()

baseline_diffs_0 <- baseline_means_0[1, ] - baseline_means_0[2, ]
baseline_diffs <- baseline_diffs_0[1:6]

data_test_control <- data %>%
  filter(treatment == "Control") %>%
  dplyr::select(ends_with(".0"))


data_test_treatment <- data %>%
  filter(treatment == "Intervention") %>%
  dplyr::select(ends_with(".0"))

data_base <- data %>%
  dplyr::select(ends_with(".0"))


lb_base <- rep(NA, 6)
ub_base <- rep(NA, 6)
ests_base_diff <- rep(NA, 6)
ests_base_i <- rep(NA, 6)
ests_base_c <- rep(NA, 6)
base_means <- rep(NA, 6)

for(i in 1:6){
  x <- data_test_treatment[,i]
  y <- data_test_control[,i]
  se_x <- var(x)/length(x)
  se_y <- var(y)/length(y)
  se_comb <- sqrt(se_x + se_y)
  df_all <- min(length(x), length(y))
  ests_base_diff[i] <- round_z(mean(x) - mean(y), 2)
  ests_base_i[i] <- paste0(round_z(mean(x), 2), " (", round_z(sd(x), 2), ")")
  ests_base_c[i] <- paste0(round_z(mean(y), 2), " (", round_z(sd(y), 2), ")")
  base_means[i] <- paste0(round_z(mean(data_base[,i]), 2), " (", round_z(sd(data_base[,i]), 2), ")")
  
  if(outcomes[i] == "trips.wk" | outcomes[i] =="time.out"){
    print(mean(x) - mean(y))
    print(qt(.985, df = df_all))
    print(se_comb)
    print((mean(x) - mean(y)) - qt(.985, df = df_all)*se_comb)
    lb_base[i] <- (mean(x) - mean(y)) - qt(.985, df = df_all)*se_comb
    ub_base[i] <- (mean(x) - mean(y)) + qt(.985, df = df_all)*se_comb
    print(lb_base[i])
    print(ub_base[i])
  }
  
  if(outcomes[i] == "rhr" | outcomes[i] =="a1c" | outcomes[i] =="sbp"){
    lb_base[i] <- (mean(x) - mean(y)) - qt(0.9916667, df = df_all)*se_comb
    ub_base[i] <- (mean(x) - mean(y)) + qt(0.9916667, df = df_all)*se_comb
  }
  
  if(outcomes[i] == "QOL"){
    lb_base[i] <- (mean(x) - mean(y)) - qt(.975, df = df_all)*se_comb
    ub_base[i] <- (mean(x) - mean(y)) + qt(.975, df = df_all)*se_comb
  }

}


## Getting and Formatting Results for Tables and Figures

est_vec_12 <- rep(NA, 6)
lb_vec_12 <- rep(NA, 6)
ub_vec_12 <- rep(NA, 6)

est_vec_6 <- rep(NA, 6)
lb_vec_6 <- rep(NA, 6)
ub_vec_6 <- rep(NA, 6)


p_vec_6 <- rep(NA, 6)
p_vec_12 <- rep(NA, 6)

for(i in 1:length(outcomes)){
  
  EMM<-emmeans(mod_list[[i]], ~ treatment*visit)
  p.EMM<-pairs(EMM,by="visit")
  
  est_vec_6[i] <- as.data.frame(summary(p.EMM))$estimate[2]
  est_vec_12[i] <- as.data.frame(summary(p.EMM))$estimate[1]
  
  p_vec_6[i] <- as.data.frame(summary(p.EMM))$p.value[2]
  p_vec_12[i] <- as.data.frame(summary(p.EMM))$p.value[1]
  
  if(outcomes[i] == "trips.wk" | outcomes[i] =="time.out"){
    
    lb_vec_12[i] <- confint(p.EMM, level = .975)$lower[1]
    ub_vec_12[i] <- confint(p.EMM, level = .975)$upper[1]
    
    lb_vec_6[i] <- confint(p.EMM, level = .975)$lower[2]
    ub_vec_6[i] <- confint(p.EMM, level = .975)$upper[2]
  }
  
  if(outcomes[i] == "rhr" | outcomes[i] =="a1c" | outcomes[i] =="sbp"){
    
    lb_vec_12[i] <- confint(p.EMM, level = .9834)$lower[1]
    ub_vec_12[i] <- confint(p.EMM, level = .9834)$upper[1]
    
    lb_vec_6[i] <- confint(p.EMM, level = .9834)$lower[2]
    ub_vec_6[i] <- confint(p.EMM, level = .9834)$upper[2]
  }
  
  if(outcomes[i] == "QOL"){
    lb_vec_12[i] <- confint(p.EMM)$lower[1]
    ub_vec_12[i] <- confint(p.EMM)$upper[1]
    
    lb_vec_6[i] <- confint(p.EMM)$lower[2]
    ub_vec_6[i] <- confint(p.EMM)$upper[2]
  }
  
  print(summary(p.EMM))
  
  
}


est_vec_12_m_c <- rep(NA, 6)
lb_vec_12_m_c <- rep(NA, 6)
ub_vec_12_m_c <- rep(NA, 6)

est_vec_6_m_c <- rep(NA, 6)
lb_vec_6_m_c <- rep(NA, 6)
ub_vec_6_m_c <- rep(NA, 6)

est_vec_12_m_i <- rep(NA, 6)
lb_vec_12_m_i <- rep(NA, 6)
ub_vec_12_m_i <- rep(NA, 6)

est_vec_6_m_i <- rep(NA, 6)
lb_vec_6_m_i <- rep(NA, 6)
ub_vec_6_m_i <- rep(NA, 6)



for(i in 1:length(outcomes)){
  
  EMM <- emmeans(mod_list[[i]], ~ treatment*visit)
  
  est_vec_12_m_i[i] <- as.data.frame(summary(EMM))$emmean[1]
  est_vec_12_m_c[i] <- as.data.frame(summary(EMM))$emmean[2]
  est_vec_6_m_i[i] <- as.data.frame(summary(EMM))$emmean[3]
  est_vec_6_m_c[i] <- as.data.frame(summary(EMM))$emmean[4]
  
  
  if(outcomes[i] == "trips.wk" | outcomes[i] =="time.out"){
    
    lb_vec_12_m_i[i] <- confint(EMM, level = .975)$lower[1]
    lb_vec_12_m_c[i] <- confint(EMM, level = .975)$lower[2]
    ub_vec_12_m_i[i] <- confint(EMM, level = .975)$upper[1]
    ub_vec_12_m_c[i] <- confint(EMM, level = .975)$upper[2]
    
    lb_vec_6_m_i[i] <- confint(EMM, level = .975)$lower[3]
    lb_vec_6_m_c[i] <- confint(EMM, level = .975)$lower[4]
    ub_vec_6_m_i[i] <- confint(EMM, level = .975)$upper[3]
    ub_vec_6_m_c[i] <- confint(EMM, level = .975)$upper[4]
  }
  
  if(outcomes[i] == "rhr" | outcomes[i] =="a1c" | outcomes[i] =="sbp"){
    
    lb_vec_12_m_i[i] <- confint(EMM, level = .9834)$lower[1]
    lb_vec_12_m_c[i] <- confint(EMM, level = .9834)$lower[2]
    ub_vec_12_m_i[i] <- confint(EMM, level = .9834)$upper[1]
    ub_vec_12_m_c[i] <- confint(EMM, level = .9834)$upper[2]
    
    lb_vec_6_m_i[i] <- confint(EMM, level = .9834)$lower[3]
    lb_vec_6_m_c[i] <- confint(EMM, level = .9834)$lower[4]
    ub_vec_6_m_i[i] <- confint(EMM, level = .9834)$upper[3]
    ub_vec_6_m_c[i] <- confint(EMM, level = .9834)$upper[4]
  }
  
  if(outcomes[i] == "QOL"){
    
    lb_vec_12_m_i[i] <- confint(EMM)$lower[1]
    lb_vec_12_m_c[i] <- confint(EMM)$lower[2]
    ub_vec_12_m_i[i] <- confint(EMM)$upper[1]
    ub_vec_12_m_c[i] <- confint(EMM)$upper[2]
    
    lb_vec_6_m_i[i] <- confint(EMM)$lower[3]
    lb_vec_6_m_c[i] <- confint(EMM)$lower[4]
    ub_vec_6_m_i[i] <- confint(EMM)$upper[3]
    ub_vec_6_m_c[i] <- confint(EMM)$upper[4]
  }
  
  print(summary(EMM))
  
}



est_12_ci_m_i <- rep(NA, 6)
est_12_ci_m_c <- rep(NA, 6)
est_6_ci_m_i <- rep(NA, 6)
est_6_ci_m_c <- rep(NA, 6)
est_12_ci_diff <- rep(NA, 6)
est_6_ci_diff <- rep(NA, 6)

for(i in 1:6){
  est_12_ci_m_i[i] <- paste0(as.character(round_z(est_vec_12_m_i[i], 2)), " (", as.character(round_z(lb_vec_12_m_i[i], 2)),
                             ", ", as.character(round_z(ub_vec_12_m_i[i], 2)), ")")
  est_12_ci_m_c[i] <- paste0(as.character(round_z(est_vec_12_m_c[i], 2)), " (", as.character(round_z(lb_vec_12_m_c[i], 2)),
                             ", ", as.character(round_z(ub_vec_12_m_c[i], 2)), ")")
  
  est_6_ci_m_i[i] <- paste0(as.character(round_z(est_vec_6_m_i[i], 2)), " (", as.character(round_z(lb_vec_6_m_i[i], 2)),
                            ", ", as.character(round_z(ub_vec_6_m_i[i], 2)), ")")
  est_6_ci_m_c[i] <- paste0(as.character(round_z(est_vec_6_m_c[i], 2)), " (", as.character(round_z(lb_vec_6_m_c[i], 2)),
                            ", ", as.character(round_z(ub_vec_6_m_c[i], 2)), ")")
  
  est_12_ci_diff[i] <- paste0(as.character(round_z(est_vec_12[i], 2)), " (", as.character(round_z(lb_vec_12[i], 2)),
                              ", ", as.character(round_z(ub_vec_12[i], 2)), ")")
  est_6_ci_diff[i] <- paste0(as.character(round_z(est_vec_6[i], 2)), " (", as.character(round_z(lb_vec_6[i], 2)),
                             ", ", as.character(round_z(ub_vec_6[i], 2)), ")")
  
}

out_vec <- c("Trips per Week", html("Minutes Spent <br> Out of Home"), "Systolic BP", "A1C", "WHO-QOL Score", "Resting HR", rep("", 6))



p_out_6 <- p_val_round(p_vec_6)
p_out_6[5] <- paste0(p_out_6[5], "*")
p_out_6[6] <- paste0(p_out_6[6], "*")

p_out_12 <- p_val_round(p_vec_12)
p_out_12[1] <- paste0(p_out_12[1], "*")
p_out_12[2] <- paste0(p_out_12[2], "*")
p_out_12[3] <- paste0(p_out_12[3], "*")
p_out_12[5] <- paste0(p_out_12[5], "*")
p_out_12[6] <- paste0(p_out_12[6], "*")

## Making Results Table



tab_dat_1 <- tibble(timepoint = c(rep("6M", 6), rep("12M", 6)), 
                    pval = c(p_out_6, p_out_12),
                    est_ci_diff = c(est_6_ci_diff, est_12_ci_diff),
                    est_marg_i = c(est_6_ci_m_i, est_12_ci_m_i),
                    est_marg_c = c(est_6_ci_m_c, est_12_ci_m_c),
                    outcome = out_vec,
                    base_means = rep(base_means, 2),
                    order = c(1,3,5,7,9,11,2,4,6,8,10,12)
) %>%
  arrange(order)


tab_dat_1 %>%
  dplyr::select(-c(order)) %>%
  dplyr::select(outcome, base_means, timepoint, est_marg_i, est_marg_c, est_ci_diff, pval) %>%
  gt() %>%
  cols_width(
    starts_with("e") ~ px(200),
    starts_with("t") ~ px(100),
    starts_with("p") ~ px(100)
  ) %>%
  cols_label(est_marg_i = html("Mean (95% CI)"), pval = "P-Value", est_marg_c = html("Mean (95% CI)"),
             base_means = html("Baseline Mean (SD)"), timepoint = "Visit", outcome = html("Outcome Measure"),
             est_ci_diff = html("Mean (95% CI)")) %>%
  tab_spanner(
    label = "         ",
    columns = c(
      outcome, base_means, timepoint
    )) %>%
  tab_spanner(
    label = "Intervention",
    columns = c(
      est_marg_i
    )) %>%
  tab_spanner(
    label = "Control",
    columns = c(
      est_marg_c
    )) %>%
  tab_spanner(
    label = "Intervention - Control",
    columns = c(
      est_ci_diff, pval
    )) %>%
  gt::tab_header(title = md("**Table 4. Results**")) %>%
  cols_align(
    align = "left", 
    columns = everything()
  ) %>%
  gt::fmt_markdown(columns = everything()) %>%
  gt::opt_align_table_header(align = "left") #%>%
  #gt::gtsave("table4.png")

## Getting Baseline Stuff Together for Plots

baseline_means_0 <- data_mod %>%
  dplyr::select(ends_with(".0") | treatment) %>%
  group_by(treatment) %>%
  mutate_at(vars(ends_with(".0")), ~ mean(., na.rm = TRUE)) %>%
  unique()

baseline_diffs_0 <- baseline_means_0[1, ] - baseline_means_0[2, ]
baseline_diffs <- baseline_diffs_0[1:6]

data_test_control <- data %>%
  filter(treatment == "Control") %>%
  dplyr::select(ends_with(".0"))


data_test_treatment <- data %>%
  filter(treatment == "Intervention") %>%
  dplyr::select(ends_with(".0"))


lb_base <- rep(NA, 6)
ub_base <- rep(NA, 6)
ests_base <- rep(NA, 6)

for(i in 1:6){
  x <- data_test_treatment[,i]
  y <- data_test_control[,i]
  
  se_x <- var(x)/length(x)
  se_y <- var(y)/length(y)
  se_comb <- sqrt(se_x + se_y)
  
  df_all <- min(length(x), length(y))
  ests_base[i] <- mean(x) - mean(y)
  
  if(outcomes[i] == "trips.wk" | outcomes[i] =="time.out"){
    print(mean(x) - mean(y))
    print(qt(.985, df = df_all))
    print(se_comb)
    print((mean(x) - mean(y)) - qt(.985, df = df_all)*se_comb)
    lb_base[i] <- (mean(x) - mean(y)) - qt(.985, df = df_all)*se_comb
    ub_base[i] <- (mean(x) - mean(y)) + qt(.985, df = df_all)*se_comb
    print(lb_base[i])
    print(ub_base[i])
  }
  
  if(outcomes[i] == "rhr" | outcomes[i] =="a1c" | outcomes[i] =="sbp"){
    lb_base[i] <- (mean(x) - mean(y)) - qt(0.9916667, df = df_all)*se_comb
    ub_base[i] <- (mean(x) - mean(y)) + qt(0.9916667, df = df_all)*se_comb
  }
  
  if(outcomes[i] == "QOL"){
    lb_base[i] <- (mean(x) - mean(y)) - qt(.975, df = df_all)*se_comb
    ub_base[i] <- (mean(x) - mean(y)) + qt(.975, df = df_all)*se_comb
  }

}

## Putting Data Together for Errorbar Plots


est_vec_12 <- rep(NA, 6)
lb_vec_12 <- rep(NA, 6)
ub_vec_12 <- rep(NA, 6)

est_vec_6 <- rep(NA, 6)
lb_vec_6 <- rep(NA, 6)
ub_vec_6 <- rep(NA, 6)



for(i in 1:length(outcomes)){
  
  EMM<-emmeans(mod_list[[i]], ~ treatment*visit)
  p.EMM<-pairs(EMM,by="visit")
  
  est_vec_6[i] <- as.data.frame(summary(p.EMM))$estimate[2]
  est_vec_12[i] <- as.data.frame(summary(p.EMM))$estimate[1]
  
  if(outcomes[i] == "trips.wk" | outcomes[i] =="time.out"){
    
    lb_vec_12[i] <- confint(p.EMM, level = .975)$lower[1]
    ub_vec_12[i] <- confint(p.EMM, level = .975)$upper[1]
    
    lb_vec_6[i] <- confint(p.EMM, level = .975)$lower[2]
    ub_vec_6[i] <- confint(p.EMM, level = .975)$upper[2]
  }
  
  if(outcomes[i] == "rhr" | outcomes[i] =="a1c" | outcomes[i] =="sbp"){
    
    lb_vec_12[i] <- confint(p.EMM, level = .9834)$lower[1]
    ub_vec_12[i] <- confint(p.EMM, level = .9834)$upper[1]
    
    lb_vec_6[i] <- confint(p.EMM, level = .9834)$lower[2]
    ub_vec_6[i] <- confint(p.EMM, level = .9834)$upper[2]
  }
  
  if(outcomes[i] == "QOL"){
    lb_vec_12[i] <- confint(p.EMM)$lower[1]
    ub_vec_12[i] <- confint(p.EMM)$upper[1]
    
    lb_vec_6[i] <- confint(p.EMM)$lower[2]
    ub_vec_6[i] <- confint(p.EMM)$upper[2]
  }
  
  print(summary(p.EMM))
  
}

lowers <- c(lb_base, lb_vec_12, lb_vec_6)
uppers <- c(ub_base, ub_vec_12, ub_vec_6)
ests <- c(ests_base, est_vec_12, est_vec_6)

visit_vec <- c(rep("Baseline Visit", 6), rep("Visit 12", 6), rep("Visit 06", 6))
variables <- c("trips.wk", "time.out", "sbp", "a1c", "QOL", "rhr", "trips.wk", "time.out", "sbp", 
               "a1c", "QOL", "rhr", "trips.wk", "time.out", "sbp", "a1c", "QOL", "rhr")

est_plot_dat <- tibble(lowers=lowers, uppers=uppers, estimates = ests, 
                       visit = visit_vec, variable = variables)

plot_list <- list()
outcomes_nice <- c("Trips per Week", "Minutes Outside of Home per Day", "Systolic Blood Pressure", "A1C", "Quality of Life Score", "Resting Heart Rate")

## Making Errorbar Plots

for(i in 1:6){
  plot_dat_filt <- est_plot_dat %>%
    filter(variable == outcomes[i])
  
  print(plot_dat_filt)
  
  plot_list[[i]] <- ggplot(plot_dat_filt, aes(x = visit, y = estimates, group = 1)) +
    geom_errorbar(aes(ymin = lowers, ymax = uppers)) +
    geom_point() +
    geom_line() +
    labs(x = "Visit", y = "Intervention - Control") +
    ggtitle(outcomes_nice[i]) +
    theme_minimal()
}

plot_list[[1]]
plot_list[[2]]
plot_list[[3]]
plot_list[[4]]
plot_list[[5]]
plot_list[[6]]


## Errorbar Plots Without CI on Baseline


lowers <- c(rep(NA, 6), lb_vec_12, lb_vec_6)
uppers <- c(rep(NA, 6), ub_vec_12, ub_vec_6)
ests <- c(ests_base, est_vec_12, est_vec_6)
#treat <- c()
visit_vec <- c(rep("Baseline Visit", 6), rep("Visit 12", 6), rep("Visit 06", 6))
variables <- c("trips.wk", "time.out", "sbp", "a1c", "QOL", "rhr", "trips.wk", "time.out", "sbp", 
               "a1c", "QOL", "rhr", "trips.wk", "time.out", "sbp", "a1c", "QOL", "rhr")

est_plot_dat <- tibble(lowers=lowers, uppers=uppers, estimates = ests, 
                       visit = visit_vec, variable = variables)

plot_list <- list()
outcomes_nice <- c("Trips per Week", "Minutes Outside of Home per Day", "Systolic Blood Pressure", "A1C", "Quality of Life Score", "Resting Heart Rate")
for(i in 1:6){
  plot_dat_filt <- est_plot_dat %>%
    filter(variable == outcomes[i])
  
  print(plot_dat_filt)
  
  plot_list[[i]] <- ggplot(plot_dat_filt, aes(x = visit, y = estimates, group = 1)) +
    geom_errorbar(aes(ymin = lowers, ymax = uppers)) +
    geom_point() +
    geom_line() +
    labs(x = "Visit", y = "Intervention - Control") +
    ggtitle(outcomes_nice[i]) +
    theme_minimal()
}

plot_list[[1]]
plot_list[[2]]
plot_list[[3]]
plot_list[[4]]
plot_list[[5]]
plot_list[[6]]


## Subgroup Analysis, Gender


data_mod_fem <- data_mod %>%
  filter(visit == "visit_12") %>%
  dplyr::select(-c(visit))

mod_list <- list()
get_mods_fem <- function(outcomes, baselines){
  if (length(outcomes) != length(baselines)){
    print("ERROR, outcomes and baselines must have a one-to-one correspondance")
  }
  
  all_var_list <- as.list(rep(NA, length(outcomes)))
  
  for (i in 1:length(outcomes)){
    
    formula <- as.formula(paste(outcomes[i], "~", "treatment*fem+age+", baselines[i]))
    mod_list[[i]] <- nlme::lme(formula, random = list(id = ~ 1, site = ~1), data = data_mod_fem, na.action = na.omit)
    
  }
  return(mod_list)
}

mod_list_fem <- get_mods_fem(outcomes, baselines)


for(i in 1:length(outcomes)){
  
  print(summary(mod_list_fem[[i]]))
  
}