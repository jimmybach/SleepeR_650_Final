library(tidyverse)

#read data
data <- read_csv("data/full_data.csv")

#checking data is filtered correctly
nrow(data)
range(data$RIDAGEYR, na.rm = TRUE)
names(data)

for (v in c("DLQ140", "DLQ100", "DMDEDUC2", "DUQ219", "DUQ220U",
            "OCQ670", "OCQ210", "SMDANY", "DUQ200")) {
  cat("\n---", v, "---\n")
  print(table(data[[v]], useNA = "ifany"))
}

#fixing order for factored variables, need to match coding in NHANES
freq_levels  <- c("Never", "A few times a year", "Monthly", "Weekly", "Daily")

educ_levels  <- c("Less than 9th grade",
                  "9-11th grade (Includes 12th grade with no diploma)",
                  "High school graduate/GED or equivalent",
                  "Some college or AA degree",
                  "College graduate or above")

joint_levels <- c("0 per day", "1 per day", "2 per day",
                  "3-5 per day", "Six or more per day")

prep <- data |>
  mutate(
    #factors in correct order
    DLQ140   = factor(DLQ140,   levels = freq_levels),
    DLQ100   = factor(DLQ100,   levels = freq_levels),
    DMDEDUC2 = factor(DMDEDUC2, levels = educ_levels),
    DUQ219   = factor(DUQ219,   levels = joint_levels),
    RIAGENDR = factor(RIAGENDR),
    RIDRETH3 = factor(RIDRETH3),
    SMDANY   = factor(SMDANY),
    mj_past_month = as.integer(DUQ220U == "Past Month"),

    #scores: equal spacing (_eq) vs. real-unit approximations
    dep_eq    = as.numeric(DLQ140),
    dep_freq  = c(0, 3, 12, 52, 365)[as.numeric(DLQ140)],     # times per year
    anx_eq    = as.numeric(DLQ100),
    anx_freq  = c(0, 3, 12, 52, 365)[as.numeric(DLQ100)],     # times per year
    educ_eq   = as.numeric(DMDEDUC2),
    educ_yrs  = c(8, 10.5, 12, 14, 16)[as.numeric(DMDEDUC2)], # approx. years
    joints_eq = as.numeric(DUQ219) - 1,
    joints_n  = c(0, 1, 2, 4, 7)[as.numeric(DUQ219)]          # midpoints; 6+ -> 7
  )

#sanity check: each score should line up with its factor levels
table(prep$DLQ140,   prep$dep_freq,  useNA = "ifany")
table(prep$DMDEDUC2, prep$educ_yrs,  useNA = "ifany")
table(prep$DUQ219,   prep$joints_n,  useNA = "ifany")



model_vars <- c("SLD012", "RIDAGEYR", "RIAGENDR", "RIDRETH3", "SMDANY",
                "mj_past_month", "DLQ140", "DLQ100", "DMDEDUC2", "DUQ219")

cc <- prep |> drop_na(all_of(model_vars))
nrow(cc)


#factor vs. score comparisons
#for each ordinal variable: fit full model with it as a factor, then with a
#score in its place (everything else fixed). F-test + AIC.


base   <- "SLD012 ~ RIDAGEYR + RIAGENDR + RIDRETH3 + SMDANY + mj_past_month"
ordvar <- c("DLQ140", "DLQ100", "DMDEDUC2", "DUQ219")

compare_scores <- function(var, score) {
  rest  <- paste(setdiff(ordvar, var), collapse = " + ")
  m_fac <- lm(as.formula(paste(base, "+", rest, "+", var)),   data = cc)
  m_sc  <- lm(as.formula(paste(base, "+", rest, "+", score)), data = cc)
  a <- anova(m_sc, m_fac)
  data.frame(variable   = var,
             score      = score,
             F          = round(a$F[2], 2),
             df         = a$Df[2],
             p          = signif(a$`Pr(>F)`[2], 3),
             AIC_factor = round(AIC(m_fac), 1),
             AIC_score  = round(AIC(m_sc), 1))
}

pairs <- list(c("DLQ140",   "dep_eq"),    c("DLQ140",   "dep_freq"),
              c("DLQ100",   "anx_eq"),    c("DLQ100",   "anx_freq"),
              c("DMDEDUC2", "educ_eq"),   c("DMDEDUC2", "educ_yrs"),
              c("DUQ219",   "joints_eq"), c("DUQ219",   "joints_n"))

results <- do.call(rbind, lapply(pairs, \(p) compare_scores(p[1], p[2])))
results
