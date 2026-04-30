library(dplyr)
library(compareGroups)
library(tidyverse)
library(ggplot2)
library(readxl)
library(tableone)
library(corrplot)
library(ltm)
library(survey)
library(twang)
library(FactoMineR)
#library(Factoshiny)
library(devtools)
library(plotly)
library(ggbiplot)
library(factoextra)
library(Hmisc)
library(corrgram)
library(DT)
library(psych)
library(gtsummary)
library(gt)
library(patchwork)
library(ggpubr)
library(ggsignif)

setwd("~/Library/CloudStorage/OneDrive-Personal/Desktop/HOPE 2025/11. UtA")


df = read_excel("UtA-PI_mapped_cycles.xlsx")

df$PI = (df$PI_left+df$PI_right)/2

df$log_PI_left=log(df$PI_left)
df$log_PI_right=log(df$PI_right)
df$log_PI=log(df$PI)


df$group=factor(df$group,levels=c('Nat. conceived','OI/IUI','IVF/FRESH ET','FET+NC','FET+AC'))


df1 = df %>% filter(birth_place=='MD')

sd_gts <- function(data, variable, ...) {
  sd(data[[variable]], na.rm = TRUE)
}



table1 <-
  tbl_summary(
    df,
    include = c(age,wt,ht,
    	bmi,para,PI_left, PI_right,log_PI_left,log_PI_right,NT,CRL),
   	by = group, # split table by group
    missing = "no", # don't list missing data separately
    statistic = list(all_continuous() ~ "{mean} ± {sd}",
    	all_categorical() ~ '{n} ({p}%)'),
      # rFSH_Dose ~ '{median} [{p25}, {p75}]',
      # FSH_Duration ~ '{median} [{p25}, {p75}]',
      # time_inf_year ~ '{median} [{p25}, {p75}]',
      # amh ~ '{median} [{p25}, {p75}]',
      # f12 ~ '{median} [{p25}, {p75}]',
      # f14 ~ '{median} [{p25}, {p75}]',
      # E2 ~ '{median} [{p25}, {p75}]',
      # P4 ~ '{median} [{p25}, {p75}]',
      # opu ~ '{median} [{p25}, {p75}]',
      # icsi ~ '{median} [{p25}, {p75}]',
      # fer ~ '{median} [{p25}, {p75}]',
      # D3 ~ '{median} [{p25}, {p75}]',
      # D3_good ~ '{median} [{p25}, {p75}]',
      # D5_6 ~ '{median} [{p25}, {p75}]',
      # D5_6_good ~ '{median} [{p25}, {p75}]',
      # #frozen ~ '{median} [{p25}, {p75}]',
      # #ohss ~ '{n} ({p}%)',
      # #procedure_comp ~ '{n} ({p}%)',
      # #FSH_khac ~ '{n} ({p}%)',
      # #tang_lieu ~ '{n} ({p}%)',
      # emb_date ~ '{n} ({p}%)',
      # emb_trans~ '{n} ({p}%)',
      # beta_code~ '{n} ({p}%)',
      # clinical~ '{n} ({p}%)',
      # ectopic~ '{n} ({p}%)',
      # miss12~ '{n} ({p}%)',
      # ongoing~ '{n} ({p}%)',
      # miss22~ '{n} ({p}%)',
      # still~ '{n} ({p}%)',
      # lb~ '{n} ({p}%)',
      # twins~ '{n} ({p}%)',single~ '{n} ({p}%)',
      # L28~ '{n} ({p}%)',L34~ '{n} ({p}%)',L37~ '{n} ({p}%)',
      # bweek~ '{mean} ± {sd}',
      # be1~ '{mean} ± {sd}'),
    digits = list(all_continuous() ~ 1, all_categorical() ~ 0)) %>%
  # modify_footnote(all_stat_cols() ~ NA) %>%
  #      add_stat(fns = all_continuous() ~ sd_gts) %>%
  #      modify_fmt_fun(list(add_stat_1 ~ partial(style_number, digits = 2))) %>%
  #      modify_header(list(stat_0 ~ "**Mean**",
  #                         add_stat_1 ~ "**SD**")) %>%
  #add_n() %>% # add column with total number of non-missing observations
  add_p() %>% # test for a difference between groups
  modify_header(label = "**Variable**") %>% # update the column header
  bold_labels()

table1

#save as docx
table1 %>%
  as_gt() %>%
  gt::gtsave(filename = "UtA_PI_table1_Aug 5.docx")


#################################################
table2 <-
  tbl_summary(
    df1,
    include = c(Recurrent_Miscarriage,
      pe_event,pe_ges_age,
      iugr,iugr_ges_age,
      Subclinical_Hypothyroidism,
      dtdtk,ges_age_at_dtdtk,
      Prevent_eclampsia,
      tha_tk,ges_age_at_thatk,
      lb,miss22,still,
      bweek,bweight1,neo_death,neo_dis),
    by = group, # split table by group
    missing = "no", # don't list missing data separately
    statistic = list(all_continuous() ~ "{mean} ± {sd}",
      all_categorical() ~ '{n} ({p}%)'),
      # rFSH_Dose ~ '{median} [{p25}, {p75}]',
      # FSH_Duration ~ '{median} [{p25}, {p75}]',
      # time_inf_year ~ '{median} [{p25}, {p75}]',
      # amh ~ '{median} [{p25}, {p75}]',
      # f12 ~ '{median} [{p25}, {p75}]',
      # f14 ~ '{median} [{p25}, {p75}]',
      # E2 ~ '{median} [{p25}, {p75}]',
      # P4 ~ '{median} [{p25}, {p75}]',
      # opu ~ '{median} [{p25}, {p75}]',
      # icsi ~ '{median} [{p25}, {p75}]',
      # fer ~ '{median} [{p25}, {p75}]',
      # D3 ~ '{median} [{p25}, {p75}]',
      # D3_good ~ '{median} [{p25}, {p75}]',
      # D5_6 ~ '{median} [{p25}, {p75}]',
      # D5_6_good ~ '{median} [{p25}, {p75}]',
      # #frozen ~ '{median} [{p25}, {p75}]',
      # #ohss ~ '{n} ({p}%)',
      # #procedure_comp ~ '{n} ({p}%)',
      # #FSH_khac ~ '{n} ({p}%)',
      # #tang_lieu ~ '{n} ({p}%)',
      # emb_date ~ '{n} ({p}%)',
      # emb_trans~ '{n} ({p}%)',
      # beta_code~ '{n} ({p}%)',
      # clinical~ '{n} ({p}%)',
      # ectopic~ '{n} ({p}%)',
      # miss12~ '{n} ({p}%)',
      # ongoing~ '{n} ({p}%)',
      # miss22~ '{n} ({p}%)',
      # still~ '{n} ({p}%)',
      # lb~ '{n} ({p}%)',
      # twins~ '{n} ({p}%)',single~ '{n} ({p}%)',
      # L28~ '{n} ({p}%)',L34~ '{n} ({p}%)',L37~ '{n} ({p}%)',
      # bweek~ '{mean} ± {sd}',
      # be1~ '{mean} ± {sd}'),
    digits = list(all_continuous() ~ 1, all_categorical() ~ 0)) %>%
  # modify_footnote(all_stat_cols() ~ NA) %>%
  #      add_stat(fns = all_continuous() ~ sd_gts) %>%
  #      modify_fmt_fun(list(add_stat_1 ~ partial(style_number, digits = 2))) %>%
  #      modify_header(list(stat_0 ~ "**Mean**",
  #                         add_stat_1 ~ "**SD**")) %>%
  #add_n() %>% # add column with total number of non-missing observations
  add_p() %>% # test for a difference between groups
  modify_header(label = "**Variable**") %>% # update the column header
  bold_labels()

table2

table2 %>%
  as_gt() %>%
  gt::gtsave(filename = "UtA_PI_table2_Aug 5.docx")


###################################
#bloxplot

# Example: for PI Left
# For PI Left
p_left <- data.frame(
  group1 = c("Nat. conceived", "Nat. conceived", "Nat. conceived", "OI/IUI", "OI/IUI", "OI/IUI", "IVF/FRESH ET", "FET+NC"),
  group2 = c("OI/IUI", "FET+NC", "FET+AC", "IVF/FRESH ET", "FET+NC", "FET+AC", "FET+NC", "FET+AC"),
  y.position = c(3.5, 3.8, 4.1, 4.4, 4.7, 5.0, 5.3, 5.7),
  p.value = c('*', '*', '*', '*', '*', '*', '*', '*')
)

# For PI Right
p_right <- data.frame(
  group1 = c("Nat. conceived", "Nat. conceived", "OI/IUI", "OI/IUI", "IVF/FRESH ET", "IVF/FRESH ET", "FET+NC"),
  group2 = c("FET+NC", "FET+AC", "FET+NC", "FET+AC", "FET+NC", "FET+AC", "FET+AC"),
  y.position = c(3.5, 3.8, 4.1, 4.4, 4.7, 5.0, 5.3),
  p.value = c('*', '*', '*', '*', '*', '*', '*')
)

p1 <- ggplot(df, aes(x = group, y = PI_left, fill = group)) +
  geom_boxplot() +
  labs(title = "A", x = "", y = "UtA Left PI") +
  stat_pvalue_manual(p_left, label = "p.value", tip.length = 0.01) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank(),  # remove minor gridlines
    panel.border = element_blank(),      # remove border completely
    axis.line = element_line(color = "black"), # keep axis lines
    legend.position = "none",
    plot.title = element_text(hjust = 0, size = 12, face = "bold")  # center titles
  ) +
  theme(legend.position = "none")

# Boxplot B: PI Right
p2 <- ggplot(df, aes(x = group, y = PI_right, fill = group)) +
  geom_boxplot() +
  labs(title = "B", x = "", y = "UtA Right PI") +
  stat_pvalue_manual(p_right, label = "p.value", tip.length = 0.01) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank(),  # remove minor gridlines
    panel.border = element_blank(),      # remove border completely
    axis.line = element_line(color = "black"), # keep axis lines
    legend.position = "none",
    plot.title = element_text(hjust = 0, size = 12, face = "bold")  # center titles
  )+
  theme(legend.position = "none")

combined_plot <- p1 | p2

combined_plot


ggsave("PI_boxplots.jpg", combined_plot, width = 12, height = 6, dpi = 300)


###################################
#bloxplot

# Example: for PI
# For PI
p_data <- data.frame(
  group1 = c("Nat. conceived", "Nat. conceived", "OI/IUI", "OI/IUI", "IVF/FRESH ET", "FET+NC"),
  group2 = c("FET+NC", "FET+AC", "FET+NC", "FET+AC", "FET+AC", "FET+AC"),
  y.position = c(5.3, 4.9, 4.2, 4.5, 3.8, 3.4),
  p.value = c('*', '*', '*', '*', '*', '*')
)

p1 <- ggplot(df, aes(x = group, y = PI)) +
  geom_boxplot(fill = "grey70", color = "black") +
  labs(title = "", x = "", y = "UtAPI") +
  stat_pvalue_manual(p_data, label = "p.value", tip.length = 0.01) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank(),  # remove minor gridlines
    panel.border = element_blank(),      # remove border completely
    axis.line = element_line(color = "black"), # keep axis lines
    legend.position = "none",
    plot.title = element_text(hjust = 0, size = 12, face = "bold")  # center titles
  ) +
  theme(legend.position = "none")

p1

ggsave("PI_combined_boxplots.jpg", p1, width = 6, height = 6, dpi = 300)

###################################

# Define group names
groups <- c("Nat. conceived", "OI/IUI", "IVF/FRESH", "FET+NC", "FET+AC")

# Total number in each group
n <- c(2947, 42, 30, 124, 1069)

# Events for each variable
pre_eclampsia <- c(29, 0, 0, 2, 29)
subclinical_hypothyroid <- c(122, 3, 3, 5, 75)
gestational_diabetes <- c(54, 0, 0, 4, 26)
gestational_htn <- c(30, 0, 0, 2, 32)
livebirths <- c(2934, 42, 30, 123, 1046)
neonatal_mortality <- c(15, 0, 0, 0, 0)
prevent_pe <- c(1, 0, 0, 0, 1)


# Function to run pairwise Fisher's test
pairwise_fisher <- function(event, total, variable_name) {
  result <- data.frame()
  for (i in 1:(length(event)-1)) {
    for (j in (i+1):length(event)) {
      matrix <- matrix(
        c(event[i], total[i] - event[i],
          event[j], total[j] - event[j]),
        nrow = 2, byrow = TRUE)
      test <- fisher.test(matrix)
      result <- rbind(result, data.frame(
        Variable = variable_name,
        Group1 = groups[i],
        Group2 = groups[j],
        p_value = round(test$p.value, 4)
      ))
    }
  }
  return(result)
}

# Combine all tests
results <- rbind(
  pairwise_fisher(pre_eclampsia, n, "Pre-eclampsia"),
  pairwise_fisher(subclinical_hypothyroid, n, "Subclinical Hypothyroidism"),
  pairwise_fisher(gestational_diabetes, n, "Gestational Diabetes"),
  pairwise_fisher(gestational_htn, n, "Gestational Hypertension"),
  pairwise_fisher(livebirths, n, "Livebirths"),
  pairwise_fisher(neonatal_mortality, n, "Neonatal Mortality"),
  pairwise_fisher(prevent_pe, n, "Prevent PE")
)

print(results)

write.csv(results, "pairwise_fisher_results.csv", row.names = FALSE)



###################################
#Univariate


#Multivariate
m1 = glm(PI~group+age+bmi+para, family = "gaussian", data = df)

mul1 <- ShowRegTable(m1)

write.csv(mul1,"mul_pi_left.csv")

m2 = glm(PI_right~group+age+bmi+para, family = "gaussian", data = df)

mul2 <- ShowRegTable(m2)

write.csv(mul2,"mul_pi_right.csv")

##################
ref_model <- lm(
    log(PI) ~ Gestational_age+CRL+age+bmi,
    data = df %>% filter(group == "FET+AC")
)

df <- df %>%
    mutate(
        expected_PI = exp(predict(ref_model, newdata = df)),
        PI_MoM = PI / expected_PI,
        log10_MoM = log10(PI_MoM)
    )

fit=lm(log10_MoM ~ group, data = df)

betas <- coef(fit)[grep("^group", names(coef(fit)))]
pct <- (exp(betas) - 1) * 100
round(pct, 1)

# model coefficients
b <- coef(fit)

# 95% CI on log scale
ci <- confint(fit)

b_g  <- b[grep("^group", names(b))]
ci_g <- ci[grep("^group", rownames(ci)), , drop = FALSE]


pct  <- (exp(-b_g) - 1) * 100
lo   <- (exp(-ci_g[,2]) - 1) * 100
hi   <- (exp(-ci_g[,1]) - 1) * 100
