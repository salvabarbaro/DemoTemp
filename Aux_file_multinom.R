
## Achtung: mlogit berechnete HC-korrekturen nicht richtig, gibt aber keine
## Warnmeldung. Deshalb klare Empfehlung: nutze 
## Klare Empfehlung: bei baseline-multinom immer über mlogit::mlogit gehen
## eine dfidx-Umgebung bilden und in formula ~1 | (bedeutet: baseline)

library(WeightIt)
library(mlogit)
library(mclogit)
library(modelsummary)
library(tidyverse)
library(sandwich)
library(lmtest)
library(nnet)


g.df <- readRDS("data/germanydf.rds")
g.df <- g.df %>% mutate(inc_num = as.numeric(inc)) %>% filter(!is.na(id))
alc.cat <- read.csv("data/alcoholfavorite_classified.csv", 
  header = T, na = c("", "NA"))
alcprods_of_interest <- c("Beer", "Cocktail/Mixed drink", "Spirits", "Wine", "Sparkling wine")
g.df <- g.df %>%
  left_join(x = ., y = alc.cat %>% dplyr::select(., c("id", "alcohol_category")), by = "id")


### Lösungsansatz 01: WeightIt
### Standard-Lösung: WeightIt mit bootrap-KI
df.wit <- g.df %>%
  drop_na(alcohol_category, inc_num, age, gender, east) %>%     # remove NA-rows
  mutate(across(c(alcohol_category, gender, east), as.factor)) %>%  # WeightIt needs factos explicity
  dplyr::filter(., alcohol_category %in% alcprods_of_interest) %>% 
  droplevels() %>%
  mutate(alcohol_category = relevel(alcohol_category, ref = "Sparkling wine"))

set.seed(55234)
mn.wit = multinom_weightit(
  alcohol_category ~ inc_num + age + gender + east, 
  data = df.wit,
  vcov = "HC0",   #"const", "none", "HC0", "fwb"
  R = 500  # 500 default
)

cm <- c(
  "inc_num" = "Income",
  "age"     = "Age",
  "genderM" = "Gender-Male",
  "east1"    = "Eastern-Germ."
)

modelsummary(
  list("WeightIt" = mn.wit),
  exponentiate = TRUE, statistic = "conf.int",  
  shape = term ~ model + response,
  stars = TRUE, coef_omit = "Intercept", coef_map = cm)

modelplot(mn.wit, exponentiate = T, coef_omit = "Inter", coef_map = cm, shape = term ~ model + response) +
  theme_gray(base_size = 20) + scale_color_viridis_d(end = 0.8) + theme(legend.position = "bottom") +
  geom_vline(xintercept = 1, linetype = "dashed")

### Lösungsansatz 02: classical multinomial with nnet
### robust SE via car::Boot()
mn.multinom <- multinom(
  alcohol_category ~ inc_num + age + gender + east,
  data = df.wit
)
# without robust SE
modelsummary(mn.multinom, shape = term ~ model + response, exponentiate = T, stars = T, statistic = "conf.int")
##
## with sandwich (>=3.12)https://sandwich.r-forge.r-project.org/news/
mn.hc0 <- sandwich::sandwich((mn.multinom))
#mn.fwb <- sandwich::vcovBS(mn.multinom)
modelsummary(mn.multinom, 
  shape = term ~ model + response, exponentiate = T, stars = T, 
  coef_map = cm, statistic = "conf.int",
  vcov = mn.hc0)

modelsummary(
  list("wit.hc0" = mn.wit, "nnet.hc0" = mn.multinom, "nnet.none" = mn.multinom),
  shape = term ~ model + response, 
  exponentiate = T, stars = T, 
  coef_map = cm, statistic = "conf.int",
  vcov = list(NULL, mn.hc0, NULL))


# Bootstrapping
boot_multinom <- car::Boot(mn.multinom, R = 1000)
# BCa-Konfidenzintervalle
ci_boot <- confint(boot_multinom, type = "bca")
exp(ci_boot)
### wir müssen nun aufwändig eine Tabelle neu erzeugen...
tidy_boot <- data.frame(
  term      = names(boot_multinom$t0),
  estimate  = as.vector(boot_multinom$t0),
  std.error = apply(boot_multinom$t, 2, sd, na.rm = TRUE),
  conf.low  = ci_boot[, 1],
  conf.high = ci_boot[, 2],
  row.names = NULL
)  %>% separate(term, into = c("group", "term"), sep = "\\.", extra = "merge")

model_manual <- list(
  tidy   = tidy_boot,
  glance = data.frame(nobs = nobs(mn.multinom))
)
class(model_manual) <- "modelsummary_list"

modelsummary(
  list("nnet" = model_manual),
  exponentiate = TRUE,
  shape = term ~ model + group,
  statistic = "conf.int",
  coef_omit = "\\(Intercept\\)",
  coef_rename = c(
    "inc_num" = "Einkommen",
    "age"     = "Alter",
    "genderM" = "Geschlecht (männl.)",
    "east"    = "Ost"
  )
)

## we now compare the results from WeightIt and multinom # car-Bootstrapping: 
tidy_wit <- get_estimates(mn.wit) %>%
  mutate(group = response)
model_manual_wit <- list(
  tidy   = tidy_wit,
  glance = data.frame(nobs = nobs(mn.wit))
)
class(model_manual_wit) <- "modelsummary_list"

modelsummary(
  list("nnet (Bootstrap)" = model_manual, "WeightIt" = model_manual_wit),
 # exponentiate = TRUE,
  shape = term ~ model + group,
  statistic = "conf.int",
  coef_omit = "\\(Intercept\\)",
  coef_map = cm)

### Zwischenfazit: WeightIt ist dann einfacher, wenn man robuste SE in einem modelsummary berücksichtigen will. 
# Wir vergleichen die Effekte verschiedener HC-Verfahren bei WeightIn-Package
vcov.alt <- c("const", "HC0", "bs", "fwb")
mn.wit.fun <- function(v){
  mn.reg <- multinom_weightit(alcohol_category ~ inc_num + age + gender + east, 
  data = df.wit, vcov = v, R = 500 )
  return(mn.reg)
}

library(future.apply)
library(future)

plan(multisession, workers = 6)

wit.res <- future_lapply(vcov.alt, mn.wit.fun)
#wit.res <- lapply(vcov.alt, mn.wit.fun)
names(wit.res) <- vcov.alt
plan(sequential)  # Cluster wieder schließen

modelsummary(wit.res,
  exponentiate = TRUE, statistic = "conf.int",  
  shape = term ~ model + response,
  stars = TRUE, coef_omit = "Intercept", coef_map = cm
)

mn.wit = multinom_weightit(
  alcohol_category ~ inc_num + age + gender + east, 
  data = df.wit,
  vcov = "fwb",   #"const", "none", "HC0", "fwb"
  R = 500  # 500 default
)



### Weniger gut funktionierende Verfahren

### Multinomiale Logits
## mlogit::mlogit
df_idx.2 <- dfidx::dfidx(df.wit, shape = "wide", choice = "alcohol_category", idx = "id" )
#
mn.alc.mlogit <- mlogit::mlogit(
  alcohol_category ~ 0 | inc_num + age + gender + east,
  data = df_idx.2,
  hessian = TRUE,
  reflevel = "Sparkling wine"
)
summary(mn.alc.mlogit)

#lmtest::coeftest(mn.alc.mlogit, vcov. = "HC0")
vc0 <- sandwich::sandwich(mn.alc.mlogit)
vc1 <- sandwich::vcovHC(mn.alc.mlogit, type = "HC1")
vc3 <- sandwich::vcovHC(mn.alc.mlogit, type = "HC3")
# vc1 and vc3 yield nonsense results
modelsummary(
  list("NULL" = mn.alc.mlogit, "hc1" = mn.alc.mlogit, "hc3" = mn.alc.mlogit), 
  exponentiate = T, 
  vcov = list(NULL, vc1, vc3), 
  stars = T)
###############################################################
### mclogit
###############################################################
# für mclogit und VGAM
df_wide.2 <- g.df %>% 
  filter(alcohol_category %in% alcprods_of_interest) %>%
  mutate(alcohol_category = relevel(factor(alcohol_category), ref = "Sparkling wine")) %>%
  filter(!is.na(inc_num), !is.na(age), !is.na(gender), !is.na(east), !is.na(alcohol_category))


mn.alc.mblogit <- mblogit(
  alcohol_category ~ inc_num + age + gender + east,
  data = df_wide.2
)

vc0 <- sandwich::sandwich(mn.alc.mlogit)
modelsummary(mn.alc.mblogit, exponentiate = T, vcov = vc0, stars = T)

getSummary.mblogit(mn.alc.mblogit) 
#vcov_mblogit <- vcovHC(mn.alc.mblogit, type = "HC0")

#broom::tidy(mn.alc.mblogit) %>% names()
#broom::tidy(mn.alc.mblogit, exponentiate=T) %>% head(5)
#coeftest(mn.alc.mblogit, vcov. = vcovHC(mn.alc.mblogit, type = "HC1"))
set.seed(55234)
boot_mblogit <- car::Boot(mn.alc.mblogit, R = 200) #, ncores = 16
summary(boot_mblogit)
ci_boot <- confint(boot_mblogit, type = "perc")
tidy_boot <- data.frame(
  term      = names(coef(mn.alc.mblogit)),
  estimate  = coef(mn.alc.mblogit),
  conf.low  = ci_boot[, 1],
  conf.high = ci_boot[, 2],
  std.error = summary(boot_mblogit)$bootSE   # optional, falls Sie SE zusätzlich zeigen wollen
) %>%
  separate(term, into = c("term", "group"), sep = "~", extra = "merge")

model_manual_boot <- list(
  tidy   = tidy_boot,
  glance = data.frame(nobs = nobs(mn.alc.mblogit))
)
class(model_manual_boot) <- "modelsummary_list"

modelsummary(
  list("mblogit (Bootstrap-CI)" = model_manual_boot),
  exponentiate = TRUE,
  shape = term ~ model + group,
#  statistic = "conf.int",
  coef_omit = "\\(Intercept\\)"
)


#######################################################################
### VGAM
library(VGAM)

fit_vgam <- vglm(
  alcohol_category ~ inc_num + age + gender + east,
  family = multinomial(refLevel = "Sparkling wine"),
  data = df_wide.2
)

summary(fit_vgam)
matplot(df_wide.2$alcohol_category, fitted(fit_vgam), type = "l", las = 1, lwd = 2)


# Example 3: The response is a factor.
nn <- 10
dframe3 <- data.frame(yfac = gl(3, nn, labels = c("Ctrl",
                                "Trt1", "Trt2")),
                      x2   = runif(3 * nn))
myrefLevel <- with(dframe3, yfac[12])
fit3a <- vglm(yfac ~ x2, multinomial(refLevel = myrefLevel), dframe3)
fit3b <- vglm(yfac ~ x2, multinomial(refLevel = 2), dframe3)
coef(fit3a, matrix = TRUE)  # "Trt1" is the reference level
coef(fit3b, matrix = TRUE)  # "Trt1" is the reference level
margeff(fit3b)


### Export für Python
# Sicherstellen, dass Faktoren als Character exportiert werden (robuster für Python)
g.df_export <- g.df %>%
  mutate(across(where(is.factor), as.character))

write.csv(g.df_export, "g_df_export.csv", row.names = FALSE, na = "")

## python - Beer
# y=1       coef    std err          z      P>|z|      [0.025      0.975]
#------------------------------------------------------------------------------
#const          1.0964      0.980      1.119      0.263      -0.825       3.017
#inc_num       -0.0411      0.062     -0.659      0.510      -0.163       0.081
#age           -0.0072      0.010     -0.722      0.470      -0.027       0.012
#east           0.0188      0.395      0.048      0.962      -0.756       0.793
#gender_M       3.1465      0.408      7.715      0.000       2.347       3.946
exp(-0.0411)
exp(-0.163)
exp(0.081)




#######################################################
## Vermuteter Fehler bei sandwich, weil hatvalues(mn.alc.mlogit) nicht geht.

vc0 <- vcovHC(mn.alc.mlogit, type = "HC0")
vc1 <- vcovHC(mn.alc.mlogit, type = "HC1")
vc3 <- vcovHC(mn.alc.mlogit, type = "HC3")

# Volle Präzision, nicht auf 3 Nachkommastellen gerundet
sqrt(diag(vc0))
sqrt(diag(vc1))
sqrt(diag(vc3))

# Direkter numerischer Vergleich
all.equal(vc0, vc3)   # TRUE würde exakte Übereinstimmung bestätigen
max(abs(vc0 - vc3))   # Größe der tatsächlichen Differenz


###########################################################
## WeightIT 
library(WeightIt)
#sapply(g.df, class)
# Cleaning alcohol category

g.df %<>%
  mutate(
    alcohol_category = trimws(alcohol_category)) %>%
  filter(alcohol_category %in% c(
   "Beer", "Cocktail/Mixed", "Spirits", "Wine", "Sparkling wine" ) )




g.df %<>% mutate(
  gender = factor(gender),
  east = factor(east),
  alcohol_category = factor(alcohol_category)
  )
g.df$alcohol_category  = relevel(
 g.df$alcohol_category, ref = "Sparkling wine")
levels(g.df$alcohol_category)
#
g.df %<>% filter(complete.cases(
  alcohol_category, inc, age, gender, east ) )
#
model = multinom_weightit(
  alcohol_category ~ inc_num + age + gender + east, 
  data = g.df,
  vcov = "bs",   #"const", "none", "HC0", "fwb"
  R = 500  # 500 default
)
summary(model)

modelsummary(
  list("WeightIt" = model),
#  exponentiate = TRUE,
  statistic = "conf.int",
  shape = term ~ model + response,
  stars = TRUE,
  coef_omit = "Intercept"
)


#### nnet
library(nnet)
library(sandwich)
library(boot)

# 1. Sicherstellen, dass die Zielvariable ein Faktor ist
mn.df$sundayquestion <- as.factor(mn.df$sundayquestion)

# 2. Modell schätzen (trace = FALSE unterdrückt unnötige Konsolen-Ausgaben)
mod <- multinom(sundayquestion ~ smoke + alcohol + sugar + inc_num + age + gender + east, 
                data = mn.df, trace = FALSE)

# 3. Robuste Varianz-Kovarianz-Matrix berechnen
# HC0 ist der klassische Sandwich-Schätzer. HC3 ist oft etwas konservativer.
vc <- sandwich::vcovHC(mod, type = "HC0")
vc <- sandwich::sandwich(mod)
# 4. Ergebnisse mit robusten Standardfehlern darstellen
broom::tidy(mod, exponentiate = T)

bootstrap_fn <- function(daten, indices) {
  d <- daten[indices, ]
  d$sundayquestion <- droplevels(d$sundayquestion)
  fit <- multinom(sundayquestion ~ smoke + alcohol + sugar + inc_num + age + gender + east, 
                  data = d, trace = FALSE)
  return(as.vector(coef(fit)))
}
set.seed(55234)
# R=100 ist schnell zur Demonstration, R=1000 für finale Ergebnisse
res_boot <- boot(data = mn.df, statistic = bootstrap_fn, R = 1000)
vcov_boot <- cov(res_boot$t)

modelsummary(
  list("plain" = mod, "hc0" = mod, "boot" = mod), 
  shape = model + term ~ response, 
  exponentiate = T, statistic = "conf.int",
  vcov = list(NULL, vc, vcov_boot),
  coef_omit = "Interc"
)
