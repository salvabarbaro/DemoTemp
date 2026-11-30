##Belgium
#Descriptiv data analysis and economic model

library(tidyverse)
library(countrycode)
library(modelsummary)
library(fixest)

tax_rev.df <- read_csv("data/belgium.csv") 
wap.df <- read_csv("data/WAP_adj.csv")
tobacco_tax.df <- read_csv("data/tax_belgium16_26.csv")
altern.prods.df <- read.csv("data/neverused.csv", header = T) #year 2023
  #https://europa.eu/eurobarometer/api/deliverable/download/file?deliverableId=92697
dist.df <- readRDS("data/dist_cepii.RDS")
popsize.df <- readRDS("data/popsize.RDS")

## Ansatz mit Prävalenzen aus WHO-Datensatz
## start lines that explain who who.tobacco is generated
#who_indicator <- function(code) {
#  url <- paste0("https://ghoapi.azureedge.net/api/",code)
#  fromJSON(url)$value %>%
#    as_tibble() %>% mutate(indicator = code)
#}
#
#codes <- c(
#  tobacco   = "M_Est_tob_curr_std",
#  smoking   = "M_Est_smk_curr_std",
#  cigarette = "M_Est_cig_curr_std"
#)
#
#who.tobacco <- map_dfr(codes, who_indicator, .id = "type" )
#saveRDS(who.tobacco, file = "data/who_tobacco.RDS")
who.tobacco.df <- readRDS(file = "data/who_tobacco.RDS")
CC.df <- readRDS("data/CCdata.RDS")


#wap2025
geo.data <- gisco_get_nuts(nuts_level = 0)
plot.data <- geo.data %>%
  left_join(
    x = .,
    y = df %>% rename("NUTS_ID" = "iso2c"),
    by = "NUTS_ID"  
  )

#WAP 2024 in Europa
d_nb <- readRDS("data/dnb.RDS")
wap25 <- d_nb %>%
  filter(year == 2024) %>%
  select(iso2c, wap_pkg)

map_wap <- ccplot.data %>%
  left_join(wap25, by = c("NUTS_ID" = "iso2c"))

ggplot(data = map_wap %>% drop_na(wap_pkg)) +
  geom_sf(aes(fill = wap_pkg), color = "white", linewidth = 0.2) +
  scale_fill_gradient(low = "#FDB863", high = "#542788",
                      name = "WAP price per pack (2024)") +
  coord_sf(xlim = c(-12, 32), ylim = c(35, 71), expand = FALSE) +
  theme_void(base_size = 20) +
  theme(legend.position = "bottom",
        legend.title = element_text(margin = margin(r = 10))) +
  guides(fill = guide_colorbar(direction = "horizontal",
                               title.position = "left",
                               title.vjust = 0.8,
                               barwidth = unit(8, "cm"),
                               barheight = unit(0.5, "cm")))

ggsave("Results/wap24.pdf", width = 16, height = 9)


ggplot(data = plot.data) +
  geom_sf(aes(fill = CC2025)) + 
  scale_fill_distiller(palette = "YlOrRd", direction = 1 ) +
  coord_sf(    xlim = c(-12, 32), ylim = c(35, 71), expand = FALSE ) +
  theme_void()
ggsave(filename = "Results/CC2025.pdf", width = 16, height = 9)


#Descriptiv
be.df <- wap.df %>%
  filter(iso2c == "BE", Year > 2018) %>%
  transmute(year = Year, wap_pkg = wap_eur_per_1000 / 50) %>%
  left_join(select(tax_rev.df, year = Year, tobacco_tax_revenue_mio_eur), by = "year") %>%
  drop_na()

scale_factor <- max(be.df$tobacco_tax_revenue_mio_eur, na.rm = TRUE) /
  max(be.df$wap_pkg, na.rm = TRUE)

ggplot(be.df %>% filter(., year > 2018),  aes(x = year)) +
  geom_line(aes(y = tobacco_tax_revenue_mio_eur, color = "Tobacco tax revenue"), linewidth = 1.2 ) +  
  geom_point(aes(y = tobacco_tax_revenue_mio_eur, color = "Tobacco tax revenue" ), size = 3) +
  geom_line(aes(y = wap_pkg * scale_factor, color = "Weighted average price"), linewidth = 1.2) +
  geom_point(aes(y = wap_pkg * scale_factor, color = "Weighted average price"), size = 3 ) +
  scale_y_continuous(
    name = "Tobacco tax revenue (million EUR)",
    labels = scales::label_number(big.mark = ",", decimal.mark = "." ),
    sec.axis = sec_axis(transform = ~ . / scale_factor,
    name = "Weighted average price (EUR per pack)" ) ) + 
  scale_x_continuous(breaks = sort(unique(be.df$year)) ) +
  scale_color_manual(values = c(
      "Tobacco tax revenue" = "#0072B2",
      "Weighted average price" = "#D55E00" ) ) +  
  labs(x = "Year", color = NULL ) +  
  theme_minimal(base_size = 20) +
  theme(
    axis.title.y.left = element_text(color = "#0072B2"),
    axis.text.y.left = element_text(color = "#0072B2"),
    axis.title.y.right = element_text(color = "#D55E00"),
    axis.text.y.right = element_text(color = "#D55E00"),
    legend.position = "bottom"
  )
#ggsave("Results/belgiumpic.pdf", width = 12, height = 6.5, dpi = 300, bg = "white")

#Gegenüberstellung CC, tob.prev, wap_pkg
des.df <- CC.df %>%
  filter(iso2c == "BE") %>%
  select(year, CC, tob.prev, wap_pkg) %>%
  pivot_longer(cols = c(CC, tob.prev, wap_pkg),
               names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(variable, levels = c("CC", "tob.prev", "wap_pkg")))

ggplot(des.df, aes(x = year, y = value)) +
  geom_line(color = "red") +
  facet_wrap(~ variable, scales = "free_y", nrow = 1,
             labeller = as_labeller(c(CC       = "Illicit cigarette share",
                                      tob.prev = "WHO tobacco\nsmoking prevalence",
                                      wap_pkg  = "Weighted average\nprice"))) +
  scale_x_continuous(breaks = seq(2017, 2025, by = 2)) +
  theme_bw(base_size = 20)

ggsave("Results/belgiumCCTWAP.pdf", width = 12, height = 6.5, dpi = 300, bg = "white")


###Black market development
# convert to a panel object to include a time lag
df.pnl <- fixest::panel(CC.df, panel.id = ~ Country + year )
###########################################
main.lm     <- feols(CC ~ log(wap_pkg / wap_nb) + log(market_size) | Country + year, 
                      data = CC.df, vcov = ~Country )
main.loglog <- feols(log(CC) ~ log(wap_pkg / wap_nb) + log(market_size) | Country + year, 
                        data = CC.df, vcov= ~Country)
main.tlag   <- feols(CC ~ l(log(wap_pkg / wap_nb), 2) + log(market_size) | Country + year, 
                        data = df.pnl, vcov = ~Country)
##########################################################################################
##Robustnesschecks
robust.lm  <- feols(CC ~ log(wap_pkg) + log(wap_nb) + log(market_size) | Country + year, 
                      data = CC.df, vcov = ~Country )
robust.t1lag <- feols(CC ~ l(log(wap_pkg / wap_nb), 1) + log(market_size) | Country + year, 
                        data = df.pnl, vcov = ~Country)
robust.t3lag <- feols(CC ~ l(log(wap_pkg / wap_nb), 3) + log(market_size) | Country + year, 
                        data = df.pnl, vcov = ~Country)

# Gemeinsamer Wald-Test: H0: beta_log(wap_pkg) = beta_log(wap_nb) = 0
wald(robust.lm, keep = "wap_pkg|wap_nb")

## Display Results
# 1. Rename coefficient names
cm <- c(
  "log(wap_pkg/wap_nb)" = "Relative Log-Price",
   "log(market_size)" = "Market size (log)",
  "l(log(wap_pkg/wap_nb), 2)" = "Relative Log-Price"
)

modelsummary(
  models = list("Main" = main.lm, "TimeLag" = main.tlag, "LogLog" = main.loglog),
  coef_map = cm,
  gof_omit = "AIC|BIC|RMSE", stars = T
)

## Result visualisation
modelplot(
  models = list("Main" = main.lm, "TimeLag" = main.tlag),
  coef_map = cm
) + theme_bw(base_size = 20) +
  geom_vline(xintercept = 0, linetype = "dashed") 

##Anwendung auf Belgien
belgium24 <- CC.df %>% filter(., iso2c == "BE") %>% dplyr::select(c("year", "CC", "wap_pkg")) %>% distinct(.)
coef_wap <- coef(main.lm)[1]
CC_24 <- belgium24$CC[belgium24$year==2024]
WAP_24 <- belgium24$wap_pkg[belgium24$year==2024]
x <- 0.1   ### Prozentuale Erhöhung des Preises
delta_WAP <- log((WAP_24*(1+x))/WAP_24)
diff_CC  <- coef_wap * delta_WAP
delta_CC <- diff_CC / CC_24   # Prozentualer Anstieg des Schwarzmarktes bei einer x-prozentigen Erhöhung
delta_CC
