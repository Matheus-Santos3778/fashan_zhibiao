library(dplyr)
library(tidyr)
library(ggplot2)

setwd(this.path::here())
#raw_country <- read.csv('wdi_data/WDICountry.csv')
raw_wdi <- read.csv('wdi_data/WDICSV.csv')

raw_country[raw_country$Country.Code == 'BRA', ]
raw_bra = raw_wdi[raw_wdi$Country.Code == 'BRA', ]

percentage_nas <- colMeans(is.na(raw_wdi)) * 100

hist(percentage_nas, breaks=(seq(0, 100, 5)))

wide_wdi <- raw_wdi %>%
  pivot_longer(
    cols = -c(1, 2, 3, 4),   # mantém pais e indicador fixos
    names_to = "ano",
    values_to = "valor"
  )

faltantes_por_indicador <- wide_wdi %>%
  group_by(Indicator.Code) %>%
  summarise(
    total = n(),
    faltantes = sum(is.na(valor)),
    perc_faltantes = 100 * faltantes / total
  ) %>%
  arrange(desc(perc_faltantes))

faltantes_por_indicador_ano <- wide_wdi %>%
  group_by(Indicator.Code, ano) %>%
  summarise(
    total = n(),
    faltantes = sum(is.na(valor)),
    perc_faltantes = 100 * faltantes / total
  ) %>%
  arrange(desc(perc_faltantes))

faltantes_por_pais <- wide_wdi %>%
  group_by(Country.Name) %>%
  summarise(
    total = n(),
    faltantes = sum(is.na(valor)),
    perc_faltantes = 100 * faltantes / total
  ) %>%
  arrange(desc(perc_faltantes))

faltantes_por_ano <- wide_wdi %>%
  group_by(ano) %>%
  summarise(
    total = n(),
    faltantes = sum(is.na(valor)),
    perc_faltantes = 100 * faltantes / total
  ) %>%
  arrange(ano)

unique(raw_wdi$Country.Name)

pais = 'Brazil'
indicador = 'EG.CFT.ACCS.ZS'
wide_wdi %>%
  filter(Country.Name == pais, Indicator.Code == indicador) %>%
  ggplot(aes(x = ano, y = valor)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue") +
  labs(
    title = paste(indicador, "ao longo do tempo -", pais),
    x = "Ano",
    y = indicador
  ) +
  theme_minimal()
?substr
substr("abcdef", 2, 4)
wide_wdi$ano <- substr(wide_wdi$ano, nchar(wide_wdi$ano) - 1, nchar(wide_wdi$ano))
