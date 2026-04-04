install.packages("tidyverse")
install.packages("survey")
install.packages("gtsummary")
install.packages("flextable")
install.packages("officer")
install.packages("janitor")
install.packages("readr")
library(tidyverse)
library(survey)
library(gtsummary)
library(flextable)
library(officer)
library(janitor)
library(readr)
setwd("~/Desktop/Sono curto e distress psicologico/Arquivos iniciais")
getwd()
list.files()
adult <- read_csv("adult24.csv")
dim(adult)
names(adult)
analytic <- adult %>%
  select(
    WTFA_A, PPSU, PSTRAT,
    AGEP_A, SEX_A, HISPALLP_A,
    SLPHOURS_A, K6SPD_A,
    PHSTAT_A, POVRATTC_A
  ) %>%
  filter(AGEP_A >= 18, AGEP_A <= 34)
  dim(analytic)
  analytic <- analytic %>%
mutate(

  short_sleep = ifelse(SLPHOURS_A < 7, 1, 0),

  sleep_cat = case_when(
    SLPHOURS_A < 7 ~ "<7 h",
    SLPHOURS_A >= 7 & SLPHOURS_A <= 9 ~ "7-9 h",
    SLPHOURS_A > 9 ~ ">9 h",
    TRUE ~ NA_character_
  ),

  spd = case_when(
    K6SPD_A == 1 ~ 1,
    K6SPD_A == 2 ~ 0,
    TRUE ~ NA_real_
  ),

  sex = case_when(
    SEX_A == 1 ~ "Male",
    SEX_A == 2 ~ "Female",
    TRUE ~ NA_character_
  ),

  self_rated_health = case_when(
    PHSTAT_A == 1 ~ "Excellent",
    PHSTAT_A == 2 ~ "Very good",
    PHSTAT_A == 3 ~ "Good",
    PHSTAT_A == 4 ~ "Fair",
    PHSTAT_A == 5 ~ "Poor",
    TRUE ~ NA_character_
  )

)
table(analytic$short_sleep)
table(analytic$sleep_cat)
table(analytic$spd)
analytic <- analytic %>%
mutate(
  race_eth = case_when(
    HISPALLP_A == 1 ~ "Hispanic",
    HISPALLP_A == 2 ~ "Non-Hispanic White",
    HISPALLP_A == 3 ~ "Non-Hispanic Black",
    TRUE ~ "Other"
  )
)
table(analytic$race_eth)
analytic <- analytic %>%
  mutate(
    short_sleep = ifelse(SLPHOURS_A < 7, 1, 0),

    sleep_cat = case_when(
      SLPHOURS_A < 7 ~ "<7 h",
      SLPHOURS_A >= 7 & SLPHOURS_A <= 9 ~ "7-9 h",
      SLPHOURS_A > 9 ~ ">9 h",
      TRUE ~ NA_character_
    ),

    spd = case_when(
      K6SPD_A == 1 ~ 1,
      K6SPD_A == 2 ~ 0,
      TRUE ~ NA_real_
    ),

    sex = case_when(
      SEX_A == 1 ~ "Male",
      SEX_A == 2 ~ "Female",
      TRUE ~ NA_character_
    ),

    race_eth = case_when(
      HISPALLP_A == 1 ~ "Hispanic",
      HISPALLP_A == 2 ~ "Non-Hispanic White",
      HISPALLP_A == 3 ~ "Non-Hispanic Black",
      TRUE ~ "Other"
    ),

    self_rated_health = case_when(
      PHSTAT_A == 1 ~ "Excellent",
      PHSTAT_A == 2 ~ "Very good",
      PHSTAT_A == 3 ~ "Good",
      PHSTAT_A == 4 ~ "Fair",
      PHSTAT_A == 5 ~ "Poor",
      TRUE ~ NA_character_
    )
  )
  table(analytic$sleep_cat)
table(analytic$spd)
table(analytic$sex)
table(analytic$race_eth)
table1 <- analytic %>%
  select(
    sleep_cat,
    age = AGEP_A,
    sex,
    race_eth,
    self_rated_health,
    spd
  ) %>%
  tbl_summary(
    by = sleep_cat,
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    missing = "no"
  ) %>%
  add_p(
    test = list(
      all_continuous() ~ "kruskal.test",
      all_categorical() ~ "chisq.test"
    )
  ) %>%
  bold_labels()
  table1
  library(flextable)

table1 %>%
  as_flex_table() %>%
  save_as_docx(path = "Table1.docx")
  Desktop/Sono curto e distress psicologico/Arquivos iniciais
  table1 %>%
  as_flex_table() %>%
  save_as_docx(
    path = "/Users/brenoherculano/Desktop/Sono curto e distress psicologico/Arquivos iniciais/Table1.docx"
  )
  analytic_cc <- analytic %>%
  filter(
    !is.na(short_sleep),
    !is.na(spd),
    !is.na(AGEP_A),
    !is.na(sex),
    !is.na(race_eth),
    !is.na(self_rated_health),
    !is.na(POVRATTC_A),
    !is.na(WTFA_A),
    !is.na(PPSU),
    !is.na(PSTRAT)
  )
  dim(analytic_cc)
  options(survey.lonely.psu = "adjust")

design_cc <- svydesign(
  ids = ~PPSU,
  strata = ~PSTRAT,
  weights = ~WTFA_A,
  nest = TRUE,
  data = analytic_cc
)
design_cc
model_crude <- svyglm(
  spd ~ short_sleep,
  design = design_cc,
  family = quasibinomial()
)
summary(model_crude)
exp(coef(model_crude))
exp(confint(model_crude))
analytic_cc <- analytic_cc %>%
  mutate(
    sex = factor(sex),
    race_eth = factor(race_eth)
  )
  design_cc <- svydesign(
  ids = ~PPSU,
  strata = ~PSTRAT,
  weights = ~WTFA_A,
  nest = TRUE,
  data = analytic_cc
)
model_adj <- svyglm(
  spd ~ short_sleep + AGEP_A + sex + race_eth + POVRATTC_A,
  design = design_cc,
  family = quasibinomial()
)
summary(model_adj)
exp(coef(model_adj))
exp(confint(model_adj))
analytic_cc2 <- analytic_cc %>%
  mutate(
    sex = factor(sex),
    HISPALLP_A = factor(HISPALLP_A)
  )
  design_cc2 <- svydesign(
  ids = ~PPSU,
  strata = ~PSTRAT,
  weights = ~WTFA_A,
  nest = TRUE,
  data = analytic_cc2
)
model_adj2 <- svyglm(
  spd ~ short_sleep + AGEP_A + sex + HISPALLP_A + POVRATTC_A,
  design = design_cc2,
  family = quasibinomial()
)
summary(model_adj2)
exp(coef(model_adj2))
exp(confint(model_adj2))
analytic_fix <- adult %>%
  select(
    WTFA_A, PPSU, PSTRAT,
    AGEP_A, SEX_A, HISPALLP_A,
    SLPHOURS_A, K6SPD_A,
    PHSTAT_A, POVRATTC_A
  ) %>%
  filter(AGEP_A >= 18, AGEP_A <= 34) %>%
  mutate(
    SLPHOURS_A = ifelse(SLPHOURS_A %in% c(97, 98, 99), NA, SLPHOURS_A),
    K6SPD_A = ifelse(K6SPD_A %in% c(7, 8, 9), NA, K6SPD_A),
    SEX_A = ifelse(SEX_A %in% c(7, 8, 9), NA, SEX_A),
    PHSTAT_A = ifelse(PHSTAT_A %in% c(7, 8, 9), NA, PHSTAT_A),
    POVRATTC_A = ifelse(POVRATTC_A %in% c(99.97, 99.98, 99.99), NA, POVRATTC_A),

    short_sleep = case_when(
      SLPHOURS_A < 7 ~ 1,
      SLPHOURS_A >= 7 ~ 0,
      TRUE ~ NA_real_
    ),

    sleep_cat = case_when(
      SLPHOURS_A < 7 ~ "<7 h",
      SLPHOURS_A >= 7 & SLPHOURS_A <= 9 ~ "7-9 h",
      SLPHOURS_A > 9 ~ ">9 h",
      TRUE ~ NA_character_
    ),

    spd = case_when(
      K6SPD_A == 1 ~ 1,
      K6SPD_A == 2 ~ 0,
      TRUE ~ NA_real_
    ),

    sex = case_when(
      SEX_A == 1 ~ "Male",
      SEX_A == 2 ~ "Female",
      TRUE ~ NA_character_
    ),

    race_eth = case_when(
      HISPALLP_A == 1 ~ "Hispanic",
      HISPALLP_A == 2 ~ "Non-Hispanic White",
      HISPALLP_A == 3 ~ "Non-Hispanic Black",
      TRUE ~ "Other"
    ),

    self_rated_health = case_when(
      PHSTAT_A == 1 ~ "Excellent",
      PHSTAT_A == 2 ~ "Very good",
      PHSTAT_A == 3 ~ "Good",
      PHSTAT_A == 4 ~ "Fair",
      PHSTAT_A == 5 ~ "Poor",
      TRUE ~ NA_character_
    )
  )
  analytic_fix_cc <- analytic_fix %>%
  filter(
    !is.na(short_sleep),
    !is.na(spd),
    !is.na(AGEP_A),
    !is.na(sex),
    !is.na(race_eth),
    !is.na(self_rated_health),
    !is.na(POVRATTC_A),
    !is.na(WTFA_A),
    !is.na(PPSU),
    !is.na(PSTRAT)
  ) %>%
  mutate(
    sex = factor(sex),
    race_eth = factor(race_eth),
    self_rated_health = factor(self_rated_health)
  )
  dim(analytic_fix_cc)
table(analytic_fix_cc$short_sleep, useNA = "ifany")
table(analytic_fix_cc$sleep_cat, useNA = "ifany")
design_fix <- svydesign(
  ids = ~PPSU,
  strata = ~PSTRAT,
  weights = ~WTFA_A,
  nest = TRUE,
  data = analytic_fix_cc
)
model_crude_fix <- svyglm(
  spd ~ short_sleep,
  design = design_fix,
  family = quasibinomial()
)
model_adj_fix <- svyglm(
  spd ~ short_sleep + AGEP_A + sex + race_eth + POVRATTC_A,
  design = design_fix,
  family = quasibinomial()
)
model_health_fix <- svyglm(
  spd ~ short_sleep + AGEP_A + sex + race_eth + POVRATTC_A + self_rated_health,
  design = design_fix,
  family = quasibinomial()
)
exp(coef(model_crude_fix))
exp(confint(model_crude_fix))

exp(coef(model_adj_fix))
exp(confint(model_adj_fix))

exp(coef(model_health_fix))
exp(confint(model_health_fix))
c(
  crude_or = exp(coef(model_crude_fix))["short_sleep"],
  crude_lci = exp(confint(model_crude_fix))["short_sleep", 1],
  crude_uci = exp(confint(model_crude_fix))["short_sleep", 2],

  adj_or = exp(coef(model_adj_fix))["short_sleep"],
  adj_lci = exp(confint(model_adj_fix))["short_sleep", 1],
  adj_uci = exp(confint(model_adj_fix))["short_sleep", 2],

  health_or = exp(coef(model_health_fix))["short_sleep"],
  health_lci = exp(confint(model_health_fix))["short_sleep", 1],
  health_uci = exp(confint(model_health_fix))["short_sleep", 2]
)
results_main <- c(
  crude_or = exp(coef(model_crude_fix))["short_sleep"],
  crude_lci = exp(confint(model_crude_fix))["short_sleep", 1],
  crude_uci = exp(confint(model_crude_fix))["short_sleep", 2],

  adj_or = exp(coef(model_adj_fix))["short_sleep"],
  adj_lci = exp(confint(model_adj_fix))["short_sleep", 1],
  adj_uci = exp(confint(model_adj_fix))["short_sleep", 2],

  health_or = exp(coef(model_health_fix))["short_sleep"],
  health_lci = exp(confint(model_health_fix))["short_sleep", 1],
  health_uci = exp(confint(model_health_fix))["short_sleep", 2]
)

results_main
analytic_fix_cc <- analytic_fix_cc %>%
  mutate(
    sleep_cat = factor(sleep_cat, levels = c("7-9 h", "<7 h", ">9 h"))
  )
  design_fix <- svydesign(
  ids = ~PPSU,
  strata = ~PSTRAT,
  weights = ~WTFA_A,
  nest = TRUE,
  data = analytic_fix_cc
)
model_3cat_fix <- svyglm(
  spd ~ sleep_cat + AGEP_A + sex + race_eth + POVRATTC_A + self_rated_health,
  design = design_fix,
  family = quasibinomial()
)
summary(model_3cat_fix)
exp(coef(model_3cat_fix))
exp(confint(model_3cat_fix))
nrow(adult)
adult %>% filter(AGEP_A >= 18, AGEP_A <= 34) %>% nrow()
nrow(analytic_fix_cc)
n_total <- nrow(adult)
n_18_34 <- adult %>% filter(AGEP_A >= 18, AGEP_A <= 34) %>% nrow()

n_missing_sleep <- sum(is.na(adult$SLPHOURS_A))
n_missing_spd <- sum(is.na(adult$K6SPD_A))
n_missing_cov <- sum(is.na(adult$POVRATTC_A) | is.na(adult$PHSTAT_A) | is.na(adult$SEX_A) | is.na(adult$HISPALLP_A))

n_final <- nrow(analytic_fix_cc)
n_total <- nrow(adult)
n_total
adult_18_34 <- adult %>%
  filter(AGEP_A >= 18, AGEP_A <= 34)

n_18_34 <- nrow(adult_18_34)
n_18_34
adult_18_34_clean <- adult_18_34 %>%
  mutate(
    SLPHOURS_A = ifelse(SLPHOURS_A %in% c(97, 98, 99), NA, SLPHOURS_A),
    K6SPD_A = ifelse(K6SPD_A %in% c(7, 8, 9), NA, K6SPD_A),
    SEX_A = ifelse(SEX_A %in% c(7, 8, 9), NA, SEX_A),
    PHSTAT_A = ifelse(PHSTAT_A %in% c(7, 8, 9), NA, PHSTAT_A),
    POVRATTC_A = ifelse(POVRATTC_A %in% c(99.97, 99.98, 99.99), NA, POVRATTC_A)
  )
  n_missing_sleep <- sum(is.na(adult_18_34_clean$SLPHOURS_A))
n_missing_sleep
n_missing_spd <- sum(is.na(adult_18_34_clean$K6SPD_A))
n_missing_spd
n_missing_cov <- sum(
  is.na(adult_18_34_clean$SEX_A) |
  is.na(adult_18_34_clean$PHSTAT_A) |
  is.na(adult_18_34_clean$POVRATTC_A) |
  is.na(adult_18_34_clean$HISPALLP_A)
)
n_missing_cov
n_final <- nrow(analytic_fix_cc)
n_final
nrow(analytic_fix_cc)
names(analytic_fix_cc)
colSums(is.na(analytic_fix_cc))
flow_check <- adult_18_34_clean %>%
  mutate(
    short_sleep = case_when(
      SLPHOURS_A < 7 ~ 1,
      SLPHOURS_A >= 7 ~ 0,
      TRUE ~ NA_real_
    ),
    spd = case_when(
      K6SPD_A == 1 ~ 1,
      K6SPD_A == 2 ~ 0,
      TRUE ~ NA_real_
    ),
    sex = case_when(
      SEX_A == 1 ~ "Male",
      SEX_A == 2 ~ "Female",
      TRUE ~ NA_character_
    ),
    race_eth = case_when(
      HISPALLP_A == 1 ~ "Hispanic",
      HISPALLP_A == 2 ~ "Non-Hispanic White",
      HISPALLP_A == 3 ~ "Non-Hispanic Black",
      TRUE ~ "Other"
    ),
    self_rated_health = case_when(
      PHSTAT_A == 1 ~ "Excellent",
      PHSTAT_A == 2 ~ "Very good",
      PHSTAT_A == 3 ~ "Good",
      PHSTAT_A == 4 ~ "Fair",
      PHSTAT_A == 5 ~ "Poor",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(
    !is.na(short_sleep),
    !is.na(spd),
    !is.na(AGEP_A),
    !is.na(sex),
    !is.na(race_eth),
    !is.na(self_rated_health),
    !is.na(POVRATTC_A),
    !is.na(WTFA_A),
    !is.na(PPSU),
    !is.na(PSTRAT)
  )
  nrow(flow_check)
  setdiff(names(analytic_fix_cc), names(flow_check))
setdiff(names(flow_check), names(analytic_fix_cc))
nrow(analytic_fix_cc)
nrow(flow_check)
model_crude_final <- svyglm(
  spd ~ short_sleep,
  design = design_fix,
  family = quasibinomial()
)

model_adj_final <- svyglm(
  spd ~ short_sleep + AGEP_A + sex + race_eth + POVRATTC_A,
  design = design_fix,
  family = quasibinomial()
)

model_health_final <- svyglm(
  spd ~ short_sleep + AGEP_A + sex + race_eth + POVRATTC_A + self_rated_health,
  design = design_fix,
  family = quasibinomial()
)

model_3cat_final <- svyglm(
  spd ~ sleep_cat + AGEP_A + sex + race_eth + POVRATTC_A + self_rated_health,
  design = design_fix,
  family = quasibinomial()
)
exp(coef(model_crude_final))
exp(confint(model_crude_final))

exp(coef(model_adj_final))
exp(confint(model_adj_final))

exp(coef(model_health_final))
exp(confint(model_health_final))

exp(coef(model_3cat_final))
exp(confint(model_3cat_final))
analytic_fix_cc %>%
  mutate(
    pov_cat = case_when(
      POVRATTC_A < 1 ~ "<1.0",
      POVRATTC_A >= 1 & POVRATTC_A < 2 ~ "1.0–1.99",
      POVRATTC_A >= 2 & POVRATTC_A < 4 ~ "2.0–3.99",
      POVRATTC_A >= 4 ~ "≥4.0",
      TRUE ~ NA_character_
    )
  ) %>%
  group_by(sleep_cat, pov_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(sleep_cat) %>%
  mutate(percent = round(100*n/sum(n), 1))
  chisq.test(table(analytic_fix_cc$pov_cat, analytic_fix_cc$sleep_cat))
  analytic_fix_cc <- analytic_fix_cc %>%
  mutate(
    pov_cat = case_when(
      POVRATTC_A < 1 ~ "<1.0",
      POVRATTC_A >= 1 & POVRATTC_A < 2 ~ "1.0–1.99",
      POVRATTC_A >= 2 & POVRATTC_A < 4 ~ "2.0–3.99",
      POVRATTC_A >= 4 ~ "≥4.0",
      TRUE ~ NA_character_
    )
  )
  analytic_fix_cc %>%
  group_by(sleep_cat, pov_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(sleep_cat) %>%
  mutate(percent = round(100*n/sum(n), 1))
  chisq.test(table(analytic_fix_cc$pov_cat, analytic_fix_cc$sleep_cat))
  analytic_fix_cc %>%
  group_by(sleep_cat, pov_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(sleep_cat) %>%
  mutate(percent = round(100*n/sum(n), 1)) %>%
  ungroup()
  analytic_fix_cc %>%
  group_by(sleep_cat, pov_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(sleep_cat) %>%
  mutate(percent = round(100*n/sum(n), 1)) %>%
  ungroup() %>%
  as.data.frame()
  svymean(~short_sleep, design_fix, na.rm = TRUE)
  svymean(~spd, design_fix, na.rm = TRUE)
  svymean(~factor(sleep_cat), design_fix, na.rm = TRUE)
  model_pr_main <- svyglm(
  spd ~ short_sleep + AGEP_A + sex + race_eth + POVRATTC_A,
  design = design_fix,
  family = quasipoisson(link = "log")
)

summary(model_pr_main)
exp(coef(model_pr_main))
exp(confint(model_pr_main))
model_pr_health <- svyglm(
  spd ~ short_sleep + AGEP_A + sex + race_eth + POVRATTC_A + self_rated_health,
  design = design_fix,
  family = quasipoisson(link = "log")
)

summary(model_pr_health)
exp(coef(model_pr_health))
exp(confint(model_pr_health))
analytic_fix_cc$sleep_cat <- factor(
  analytic_fix_cc$sleep_cat,
  levels = c("7-9 h", "<7 h", ">9 h")
)

design_fix <- svydesign(
  ids = ~PPSU,
  strata = ~PSTRAT,
  weights = ~WTFA_A,
  nest = TRUE,
  data = analytic_fix_cc
)

model_pr_cat <- svyglm(
  spd ~ sleep_cat + AGEP_A + sex + race_eth + POVRATTC_A,
  design = design_fix,
  family = quasipoisson(link = "log")
)

summary(model_pr_cat)
exp(coef(model_pr_cat))
exp(confint(model_pr_cat))
exp(coef(model_pr_main))
exp(confint(model_pr_main))
exp(coef(model_pr_health))
exp(confint(model_pr_health))
exp(coef(model_pr_cat))
exp(confint(model_pr_cat))
summary(model_pr_cat)
exp(coef(model_pr_cat))
exp(confint(model_pr_cat))
exp(coef(model_pr_cat))[c("sleep_cat<7 h", "sleep_cat>9 h")]

exp(confint(model_pr_cat))[c("sleep_cat<7 h", "sleep_cat>9 h"), ]
nrow(analytic_fix_cc)
table(analytic_fix_cc$sleep_cat)
library(dplyr)

# Sexo
tab_sex <- analytic_fix_cc %>%
  count(sleep_cat, sex) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))

# Raça/etnia
tab_race <- analytic_fix_cc %>%
  count(sleep_cat, race_eth) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))

# Poverty-to-income ratio categorizada
analytic_fix_cc <- analytic_fix_cc %>%
  mutate(
    pov_cat = case_when(
      POVRATTC_A < 1 ~ "<1.0",
      POVRATTC_A >= 1 & POVRATTC_A < 2 ~ "1.0-1.99",
      POVRATTC_A >= 2 & POVRATTC_A < 4 ~ "2.0-3.99",
      POVRATTC_A >= 4 ~ "≥4.0",
      TRUE ~ NA_character_
    )
  )

tab_pov <- analytic_fix_cc %>%
  count(sleep_cat, pov_cat) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))

# Self-rated health
tab_srh <- analytic_fix_cc %>%
  count(sleep_cat, self_rated_health) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))

# SPD
tab_spd <- analytic_fix_cc %>%
  count(sleep_cat, spd) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))
  tab_age <- analytic_fix_cc %>%
  group_by(sleep_cat) %>%
  summarise(
    mean_age = round(mean(AGEP_A, na.rm = TRUE), 1),
    sd_age = round(sd(AGEP_A, na.rm = TRUE), 1)
  )
  # Idade
kruskal.test(AGEP_A ~ sleep_cat, data = analytic_fix_cc)

# Sexo
chisq.test(table(analytic_fix_cc$sex, analytic_fix_cc$sleep_cat))

# Raça/etnia
chisq.test(table(analytic_fix_cc$race_eth, analytic_fix_cc$sleep_cat))

# Poverty-to-income ratio categorizada
chisq.test(table(analytic_fix_cc$pov_cat, analytic_fix_cc$sleep_cat))

# Self-rated health
chisq.test(table(analytic_fix_cc$self_rated_health, analytic_fix_cc$sleep_cat))

# SPD
chisq.test(table(analytic_fix_cc$spd, analytic_fix_cc$sleep_cat))
table(analytic_fix_cc$sleep_cat)
sum(table(analytic_fix_cc$sleep_cat))
table(analytic_fix_cc$sex, analytic_fix_cc$sleep_cat)
sum(is.na(analytic_fix_cc$sex))
table(is.na(analytic_fix_cc$sex), analytic_fix_cc$sleep_cat)
tab_race <- analytic_fix_cc %>%
  count(sleep_cat, race_eth) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))

tab_race
analytic_fix_cc <- analytic_fix_cc %>%
  mutate(
    pov_cat = case_when(
      POVRATTC_A < 1 ~ "<1.0",
      POVRATTC_A >= 1 & POVRATTC_A < 2 ~ "1.0-1.99",
      POVRATTC_A >= 2 & POVRATTC_A < 4 ~ "2.0-3.99",
      POVRATTC_A >= 4 ~ "≥4.0",
      TRUE ~ NA_character_
    )
  )
  tab_pov <- analytic_fix_cc %>%
  count(sleep_cat, pov_cat) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))

tab_pov
tab_srh <- analytic_fix_cc %>%
  count(sleep_cat, self_rated_health) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))

tab_srh
tab_spd <- analytic_fix_cc %>%
  count(sleep_cat, spd) %>%
  group_by(sleep_cat) %>%
  mutate(pct = round(100 * n / sum(n), 1))

tab_spd
tab_age <- analytic_fix_cc %>%
  group_by(sleep_cat) %>%
  summarise(
    mean_age = round(mean(AGEP_A, na.rm = TRUE), 1),
    sd_age = round(sd(AGEP_A, na.rm = TRUE), 1)
  )

tab_age
kruskal.test(AGEP_A ~ sleep_cat, data = analytic_fix_cc)
chisq.test(table(analytic_fix_cc$sex, analytic_fix_cc$sleep_cat))
chisq.test(table(analytic_fix_cc$race_eth, analytic_fix_cc$sleep_cat))
chisq.test(table(analytic_fix_cc$pov_cat, analytic_fix_cc$sleep_cat))
chisq.test(table(analytic_fix_cc$self_rated_health, analytic_fix_cc$sleep_cat))
chisq.test(table(analytic_fix_cc$spd, analytic_fix_cc$sleep_cat))
library(survey)
library(dplyr)
analytic_fix_cc <- analytic_fix_cc %>%
  mutate(
    pov_cat = case_when(
      POVRATTC_A < 1 ~ "<1.0",
      POVRATTC_A >= 1 & POVRATTC_A < 2 ~ "1.0-1.99",
      POVRATTC_A >= 2 & POVRATTC_A < 4 ~ "2.0-3.99",
      POVRATTC_A >= 4 ~ "≥4.0",
      TRUE ~ NA_character_
    ),
    spd_label = ifelse(spd == 1, "Yes", "No")
  )
  design_fix <- svydesign(
  ids = ~PPSU,
  strata = ~PSTRAT,
  weights = ~WTFA_A,
  nest = TRUE,
  data = analytic_fix_cc
)
table(analytic_fix_cc$sleep_cat)
sum(table(analytic_fix_cc$sleep_cat))
svyby(
  ~AGEP_A,
  ~sleep_cat,
  design_fix,
  svymean,
  vartype = c("se"),
  na.rm = TRUE
)
svyby(
  ~AGEP_A,
  ~sleep_cat,
  design_fix,
  svyvar,
  na.rm = TRUE
)
age_mean <- svyby(~AGEP_A, ~sleep_cat, design_fix, svymean, na.rm = TRUE)
age_var  <- svyby(~AGEP_A, ~sleep_cat, design_fix, svyvar, na.rm = TRUE)

data.frame(
  sleep_cat = age_mean$sleep_cat,
  mean = round(age_mean$AGEP_A, 1),
  sd = round(sqrt(age_var$AGEP_A), 1)
)
reg_age <- svyglm(AGEP_A ~ sleep_cat, design = design_fix)
regTermTest(reg_age, ~sleep_cat)
weighted_tab <- function(varname) {
  f <- as.formula(paste0("~", varname, "+sleep_cat"))
  tab <- svytable(f, design_fix)
  prop <- prop.table(tab, margin = 2) * 100
  list(
    counts = table(analytic_fix_cc[[varname]], analytic_fix_cc$sleep_cat),
    weighted_perc = round(prop, 1)
  )
}
sex_tab <- weighted_tab("sex")
sex_tab$counts
sex_tab$weighted_perc
svychisq(~sex + sleep_cat, design_fix)
race_tab <- weighted_tab("race_eth")
race_tab$counts
race_tab$weighted_perc
svychisq(~race_eth + sleep_cat, design_fix)
pov_tab <- weighted_tab("pov_cat")
pov_tab$counts
pov_tab$weighted_perc
svychisq(~pov_cat + sleep_cat, design_fix)
srh_tab <- weighted_tab("self_rated_health")
srh_tab$counts
srh_tab$weighted_perc
svychisq(~self_rated_health + sleep_cat, design_fix)
spd_tab <- weighted_tab("spd_label")
spd_tab$counts
spd_tab$weighted_perc
svychisq(~spd_label + sleep_cat, design_fix)
analytic_fix_cc <- analytic_fix_cc %>%
  mutate(
    educ_cat = factor(EDUC_A),
    employ_cat = factor(EMPSTAT_A),
    marital_cat = factor(MARITAL_A),
    smoke_cat = factor(SMOKESTATUS_A),
    alcohol_cat = factor(ALCSTAT_A),
    phys_act_cat = factor(PHYS_ACT_A),
    chronic_cat = factor(CHRONIC_A),
    mental_hist_cat = factor(MENTAL_A)
  )
  names(analytic_fix_cc)
summary(model_or_cat)
exp(coef(model_or_cat))
exp(confint(model_or_cat))
ls()
summary(model_3cat_final)

cbind(
  OR = exp(coef(model_3cat_final)),
  exp(confint(model_3cat_final))
)
summary(model_pr_cat)

cbind(
  PR = exp(coef(model_pr_cat)),
  exp(confint(model_pr_cat))
  
)
library(dplyr)

vars_used <- c(
  "SLPHOURS_A",
  "K6SPD_A",
  "AGEP_A",
  "SEX_A",
  "HISPALLP_A",
  "POVRATTC_A",
  "PHSTAT_A"
)

missing_table <- data.frame(
  variable = vars_used,
  n_missing = sapply(analytic_fix[vars_used], function(x) sum(is.na(x))),
  pct_missing = sapply(analytic_fix[vars_used], function(x) round(100 * mean(is.na(x)), 2))
)

missing_table
ls()
names(analytic3)
dim(analytic3)
vars_used <- c(
  "SLPHOURS_A",
  "K6SPD_A",
  "AGEP_A",
  "SEX_A",
  "HISPALLP_A",
  "POVRATTC_A",
  "PHSTAT_A"
)

missing_table <- data.frame(
  variable = vars_used,
  n_missing = sapply(analytic3[vars_used], function(x) sum(is.na(x))),
  pct_missing = sapply(analytic3[vars_used], function(x) round(100 * mean(is.na(x)), 2))
)

missing_table
analytic3 <- analytic3 %>%
  mutate(
    included_cc = ifelse(
      !is.na(SLPHOURS_A) &
      !is.na(K6SPD_A) &
      !is.na(AGEP_A) &
      !is.na(SEX_A) &
      !is.na(HISPALLP_A) &
      !is.na(POVRATTC_A),
      "Included",
      "Excluded"
    )
  )

table(analytic3$included_cc)