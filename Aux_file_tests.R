# WeightIt, klassische SE, Modell OHNE Konvergenzproblem
mod02_wit <- multinom_weightit(  #####  lll###
  sundayquestion ~ smoke + alcohol + sugar,
  data = mn.df, vcov = "const"
)
mnlog02 <- mlogit::mlogit(
  sundayquestion ~ 1 | smoke + alcohol + sugar,
  data = df_idx, hessian = TRUE, reflevel = base.cat
)

# SE direkt vergleichen
sqrt(diag(vcov(mod02_wit)))
sqrt(diag(vcov(mnlog02)))



library(nnet)

fit_start <- multinom(
  sundayquestion ~ smoke + alcohol + sugar + inc_num + age + gender + east,
  data = mn.df, trace = FALSE
)

modelsummary(fit_start, 
exponentiate = T, shape = term ~ model + response, statistic = "conf.int")

start_vals <- as.vector(t(coef(fit_start)))

mnlog01 <- mlogit::mlogit(
  sundayquestion ~ 1 |
    smoke + alcohol + sugar + inc_num + age + gender + east,
  data = df_idx,
  hessian = TRUE,
  reflevel = base.cat
)

mod01_default <- multinom_weightit(
  sundayquestion ~ smoke + alcohol + sugar + inc_num + age + gender + east,
  data = mn.df, vcov = "HC0"
)

mod01_fixed <- multinom_weightit(
  sundayquestion ~ smoke + alcohol + sugar + inc_num + age + gender + east,
  data = mn.df, vcov = "HC0", start = start_vals
)

logLik(mod01_fixed)
logLik(mnlog01)
probs_wit <- predict(mod01_fixed, type = "response")  # ggf. type-Argument anpassen, siehe unten

# Log-Likelihood: Summe der log-Wahrscheinlichkeit der TATSAECHLICH beobachteten Kategorie
loglik_wit <- sum(log(probs_wit[cbind(seq_len(nrow(probs_wit)), 
                                        match(mn.df$sundayquestion, colnames(probs_wit)))]))
loglik_wit


broom::tidy(mod01_fixed, exponentiate = T)
modelsummary(list("default" = mod01_default, "start_vals" = mod01_fixed), 
  exponentiate = T, 
  statistic = "conf.int", 
  shape = term ~ model + response,
  stars = T)
modelsummary(mod01_fixed, 
  exponentiate = T, 
  statistic = "conf.int", 
  shape = term ~ model + response,
  stars = T)
modelsummary(mnlog02, 
  exponentiate = T, 
  statistic = "conf.int", 
  stars = T, coef_omit = "Intercept")



tidy_check <- broom::tidy(mod01_fixed, exponentiate = TRUE) %>%
  mutate(
    se_log = log(estimate) / statistic,
    ci_low_check  = exp(log(estimate) - 1.96 * se_log),
    ci_high_check = exp(log(estimate) + 1.96 * se_log)
  )

tidy_check %>% select(term, estimate, ci_low_check, ci_high_check)

tidy_check02 <- broom::tidy(mnlog02) %>%
  mutate(se_log = estimate / statistic,
  ci_low_check  = exp(estimate) - 1.96 * se_log,
  ci_high_check = exp(estimate) + 1.96 * se_log)
tidy_check02

modelsummary(mnlog02, exponentiate = T)
