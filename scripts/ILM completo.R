##### ILM - Creación de bases de datos por vértice #####

if (!require("pacman")) install.packages("pacman")

pacman::p_load (dplyr
                , haven
                , readxl
                , tidyverse
                , tidyr
                , ggplot2
                , lfe
                , foreign
                , fixest
                , car
                , causaldata
                , estimatr
                , cobalt
                , AER
                , stargazer
                , stringr
                , plm
                , sandwich
                , ggrepel
                , janitor)


### Graficos índice ####

### Necesario para gráficas: 
ampl_fact <- 6
library(sysfonts)
library(showtextdb)
library(showtext)

ruta_fuentes <- "Helvetica/"
font_add("Helv-Regular", regular = paste0(ruta_fuentes, "HelveticaNeueLight.otf"))
font_add("Helv-Medium", regular = paste0(ruta_fuentes, "HelveticaNeueMedium.otf"))
font_add("Helv-Bold", regular = paste0(ruta_fuentes, "HelveticaNeueBold.otf"))
showtext_auto()

#### Mantener países iguales en las bases ####

# HFI #

HFI <- read_xlsx("datos/2025-human-freedom-index.xlsx")

# V-DEM #

load("datos/vdem.RData")

vdem <- vdem %>% 
  filter(year>1999)

summary (unique (HFI$Country) %in% unique (vdem$country_name)) 
unique (HFI$Country)[(unique (HFI$Country) %in% unique (vdem$country_name))==FALSE]

HFI <- HFI %>% 
  mutate(
    Country = case_when(
      Country == "Congo, Dem. Rep." ~ "Democratic Republic of the Congo",
      Country == "Congo, Rep." ~ "Republic of the Congo",
      Country == "Hong Kong SAR, China" ~ "Hong Kong",
      Country == "Myanmar" ~ "Burma/Myanmar",
      Country == "United States" ~ "United States of America",
      Country == "Cote d'Ivoire" ~ "Ivory Coast",
      Country == "Iran, Islamic Rep." ~ "Iran",
      Country == "Russian Federation" ~ "Russia",
      Country == "Venezuela, RB" ~ "Venezuela",
      Country == "Czech Republic" ~ "Czechia",
      Country == "Korea, Rep." ~ "South Korea",
      Country == "Slovak Republic" ~ "Slovakia",
      Country == "Yemen, Rep." ~ "Yemen",
      Country == "Cabo Verde" ~ "Cape Verde",
      Country == "Egypt, Arab Rep." ~ "Egypt",
      Country == "Kyrgyz Republic" ~ "Kyrgyzstan",
      Country == "Syrian Arab Republic" ~ "Syria",
      Country == "Gambia, The" ~ "The Gambia",
      Country == "Lao PDR" ~ "Laos",
      Country == "Turkey" ~ "Türkiye",
      TRUE ~ Country  ))

unique(vdem$country_name)

## Países base: México, EE.UU., Colombia, Suecia, Venezuela, El Salvador. 

## Base HFI_base solo con los países a usar. 
HFI_base <- HFI %>% 
  filter(Country %in% c("Mexico","United States of America","Colombia", "Sweden", "Venezuela", "El Salvador"))

## Base V-DEM solo con los países a usar. 
vdem_base <- vdem %>% 
  filter(country_name %in% c("Mexico","United States of America","Colombia", "Sweden", "Venezuela", "El Salvador"))

## Países base
paises_base <- c(
  "Mexico","United States of America","Colombia", "Sweden", "Venezuela", "El Salvador")

#### Base 7. - Libertad para crear riqueza ####

HFI_lib_riq <- HFI_base %>% 
  select("Year","ISO", "Country","Ei Credit market regulation","Eii Labor market regulations", "Eiii Business regulation") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(`Eiii Business regulation`,
                  `Eii Labor market regulations`,
                  `Ei Credit market regulation`),
                ~ round(. * 10, 2)))

## Promedio por país
HFI_lib_riq <- HFI_lib_riq %>% 
  mutate(
    `7. Libertad para crear riqueza` = round(
      rowMeans(select(., `Ei Credit market regulation`,
                      `Eii Labor market regulations`,
                      `Eiii Business regulation`),na.rm = TRUE),2))

#### Base 5. - Enseñanza e investigación ####

vdem_ens_inv <- vdem_base %>% 
  select("year", "country_name", "country_text_id",
         "v2clacfree_osp", "v2xca_academ", "v2cainsaut_osp") %>% 
  filter(year %in% c(2013, 2018, 2023)) %>% 
  mutate(across(c(v2clacfree_osp, v2cainsaut_osp), ~ round(.x * 25, 2))) %>% 
  mutate(v2xca_academ = round(v2xca_academ * 100, 2))

vdem_ens_inv <- vdem_ens_inv %>% 
  mutate(
    `5. Enseñanza e investigación` = round(rowMeans(select(., v2clacfree_osp, v2xca_academ, v2cainsaut_osp), na.rm = TRUE),2))

#### Base 3. - Asociación, participación y religión #### 

## Dos bases distintas ## 

# 1 Vdem
vdem_asoc_par_reg <- vdem_base %>% 
  select("year","country_name", "country_text_id","v2cseeorgs_osp","v2csreprss_osp", "v2psbars_osp","v2psparban_osp","v2psoppaut_osp","v2clrelig_osp","v2csrlgrep_osp") %>% 
  filter(year %in% c(2013,2018,2023)) %>% 
  mutate(across(c("v2cseeorgs_osp", "v2csreprss_osp", 
                  "v2psbars_osp", "v2psparban_osp",
                  "v2psoppaut_osp", "v2clrelig_osp",
                  "v2csrlgrep_osp"), 
                ~ round(.x * 25, 2))) %>% 
  mutate(
    freedom_pp = round(
      rowMeans(select(., v2psbars_osp, v2psparban_osp, v2psoppaut_osp), 
               na.rm = TRUE),2))

# 2 CLD
cld <- read_xls("datos/CLD_2.9.xls")


cld <- cld %>% 
  mutate(
    Country = case_when(
      Country == "United States" ~ "United States of America", 
      TRUE ~ Country  ))

cld_base <- cld %>% 
  filter(Country %in% c("Mexico","United States of America","Colombia", "Sweden", "Venezuela", "El Salvador"))

cld_asoc <- cld_base %>% 
  select(Country, YEAR, frerel, freass) %>% 
  filter(YEAR %in% c(2013,2018,2023)) %>% 
  mutate(frerel = round(frerel * 25, 2)) %>% 
  mutate(freass = round(freass * 25, 2))

# Unir ambas bases V-DEM y CLD 

asos_par_reg <- left_join(vdem_asoc_par_reg, cld_asoc, 
                          by = c("country_name" = "Country", "year" = "YEAR"))

# La variable freedom of religion es un promedio de Vdem y CLD: 

asos_par_reg <- asos_par_reg %>% 
  mutate(freerel_av = round(rowMeans(select(., frerel, v2clrelig_osp), na.rm = TRUE),2))

# Después de hacer todos los promedios necesarios, solo tomar las variables que finalmente conforman el indicador: 

asos_par_reg <- asos_par_reg %>% 
  select("year","country_name", "country_text_id","v2cseeorgs_osp","v2csreprss_osp", "freass", "freedom_pp", "freerel_av","v2csrlgrep_osp")

asos_par_reg <- asos_par_reg %>% 
  mutate(
    `3. Asociación, part y religión` = round(rowMeans(select(., v2cseeorgs_osp:v2csrlgrep_osp), na.rm = TRUE),2))

#### Base 4. - Libertad de movimiento y tránsito ####

## Dos bases distintas ## 

# 1 Vdem
vdem_mov_tran <- vdem_base %>% 
  select("year","country_name", "country_text_id","v2clfmove_osp","v2cldmovem_osp","v2cldmovew_osp") %>% 
  filter(year %in% c(2013,2018,2023)) %>% 
  mutate(across(c("v2clfmove_osp","v2cldmovem_osp","v2cldmovew_osp"), ~ round(.x * 25,2)))

# 2 CLD

cld_mov <- cld_base %>% 
  select(Country, YEAR, fremov) %>% 
  filter(YEAR %in% c(2013,2018,2023)) %>% 
  mutate(fremov=round(fremov*25,2))

# Unir ambas bases

mov_trans <- left_join(vdem_mov_tran, cld_mov, 
                          by = c("country_name" = "Country", "year" = "YEAR"))

# Promedio
mov_trans <- mov_trans %>% 
  mutate(
    `4. Movimiento y tránsito` = round(rowMeans(select(., v2clfmove_osp:fremov), na.rm = TRUE),2))

#### Base 9. - Uso y protección de la propiedad  ####

#  4 variables: 
#  1) Biii Property rights 2) Giii Inheritance Rights
#  3) Real property rights / Contracts: promedio de (Bvii. Real property + Bvi. Contracts)
## 4) IPRI

# Datos de HFI 

HFI_der_prop <- HFI_base %>% 
  select("Year","ISO", "Country","Biii  Property rights", "Giii Inheritance Rights", "Bvii Real property", "Bvi Contracts") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(`Biii  Property rights`,
                  `Giii Inheritance Rights`,
                  `Bvii Real property`, 
                  `Bvi Contracts`),
                ~ round(. * 10, 2)))

## Resolviendo NA de Colombia para 2013: 
HFI_base %>%
  filter(Country == "Colombia") %>%
  select(Year, Country, `Bvii Real property`) %>%
  arrange(Year) %>% 
  print(n=24) # no hay datos sino hasta el 2014, por lo que para este caso se usará ese valor. 
# Colombia en 2014 es = 6.93

# Añadiendo dato de Colombia para que no quede vacío. 

HFI_der_prop <- HFI_der_prop %>%
  mutate(
    `Bvii Real property` = replace(
      `Bvii Real property`,
      Country == "Colombia" & Year == 2013,
      69.30
    )
  )

## La variable Real property rights/contracts, es un promedio de Bvii. Real property + Bvi. Contracts: 

HFI_der_prop <- HFI_der_prop %>% 
  mutate(realprop_contr = round(rowMeans(select(., `Bvii Real property`,`Bvi Contracts`), na.rm = TRUE),2))


# IPRI a 2023 

# Al cargar los datos, aparecen en otra unidad a la escala 0-100, por lo que se divide entre 100 para que estén en su versión correcta. 
ipri <- read_xlsx("datos/IPRI.xlsx")

ipri <- ipri %>% 
  mutate(IPRI=IPRI/100)

ipri <- ipri %>% 
  mutate(IPRI=as.numeric(IPRI))


# Uniondo IPRI con el resto de las variables de HFI
HFI_der_prop <- left_join(HFI_der_prop, ipri, 
                       by = c("Country","Year"))


# Seleccionando variables y sacando promedio
HFI_der_prop <- HFI_der_prop %>% 
  mutate(
    `9. Uso y protección de la propiedad` = round(rowMeans(select(., `Biii  Property rights`,`Giii Inheritance Rights`,realprop_contr,IPRI), na.rm = TRUE),2))


# Dejando solo las variables finales
HFI_der_prop<-HFI_der_prop %>% 
  select(Year, ISO, Country,`Biii  Property rights`, `Giii Inheritance Rights`, realprop_contr, IPRI,`9. Uso y protección de la propiedad` )


#### Base 8. - Libertad económica general ####

## Datos de HFI 

# Base 1

HFI_libeco <- HFI_base %>% 
  select("Year","ISO", "Country","C Sound Money", "D Freedom to trade internationally", "A Size of Government") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(`C Sound Money`,
                  `D Freedom to trade internationally`,
                  `A Size of Government`),
                ~ round(. * 10,2)))

#Base 2 

Fraser <- read_xlsx("datos/Fraser.xlsx")

fraser_libeco <- Fraser %>% 
  select("Year","Countries", "5D Freedom to enter markets and compete") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  filter(Countries %in% c("Mexico","United States","Colombia", "Sweden", "Venezuela, RB", "El Salvador")) %>% 
  mutate(`5D Freedom to enter markets and compete`=round(`5D Freedom to enter markets and compete`*10,2)) %>% 
  mutate(
    Countries = case_when(
      Countries == "United States" ~ "United States of America",
      Countries == "Venezuela, RB" ~ "Venezuela",
      TRUE ~ Countries  ))


# Uniendo bases

lib_eco <- left_join(HFI_libeco, fraser_libeco, 
                     by = c("Country" = "Countries", "Year"))

## Promedio 
lib_eco <- lib_eco %>% 
  mutate(
    `8. Libertad económica general`  = round(rowMeans(select(., `C Sound Money`:`5D Freedom to enter markets and compete`), na.rm = TRUE),2))

#### Base 2. - Libertad de expresión y medios ####

#1 HFI: Fi. Direct attacks on the press

HFI_libexp <- HFI_base %>% 
  select("Year","ISO", "Country","Fi Direct Attacks on Press") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(`Fi Direct Attacks on Press`),
                ~ round(. * 10,2)))

# 2 Freedom house: FREEDOM OF EXPRESSION AND BELIEF: Are there free and independent media?

FH <- read_xlsx("datos/All_data_FIW_2013-2026.xlsx", sheet = 2)

FH <- FH %>% 
  mutate(
    `Country/Territory` = case_when(
      `Country/Territory` == "United States" ~ "United States of America",
      TRUE ~ `Country/Territory`))

FH_base <- FH %>% 
  filter(`Country/Territory` %in% c("Mexico","United States of America","Colombia", "Sweden", "Venezuela", "El Salvador"))

FH_libexp <- FH_base %>% 
  select(`Country/Territory`,"Edition", "D1") %>% 
  filter(Edition %in% c(2013,2018,2023)) %>% 
  mutate(across(c("D1"),
                ~ round(. * 25,2)))

# 3 CLD - Freedom of Expression

cld_libexp <- cld_base %>% 
  select(Country, YEAR, freexp) %>% 
  filter(YEAR %in% c(2013,2018,2023)) %>% 
  mutate(freexp=round(freexp*25,2))


#### Uniendo todo 

lib_exp <- HFI_libexp %>%
  left_join(FH_libexp,
            by = c("Year" = "Edition",
                   "Country" = "Country/Territory")) %>%
  left_join(cld_libexp,
            by = c("Year" = "YEAR",
                   "Country" = "Country"))

lib_exp <- lib_exp %>% 
  mutate(
    `2. Libertad de expresión y medios`  = round(rowMeans(select(., `Fi Direct Attacks on Press`:freexp), na.rm = TRUE),2))


#### Base 1. - Edo de derecho, seguridad y protección ####

# 1): WJP (4.2,4.3 y 4.6) - promedio de esos puntajes

WJP_13 <- read_xlsx("datos/wjp.xlsx", sheet = 2)

WJP_13pj <- WJP_13 %>% 
  select("Country", "Colombia","Mexico","Sweden","United States","Venezuela, RB", "El Salvador") %>% 
  slice(c(22, 23, 26))

WJP_13pj <- WJP_13pj %>%
  column_to_rownames("Country") %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column(var = "Country") %>%  # pasa los nombres de fila a una columna
  rename(
    "4.2 right to life" = `4.2 The right to life and security of the person is effectively guaranteed`,
    "4.3 due process" = `4.3 Due process of law and rights of the accused`,
    "4.6 freedom from arbitrary interference" = `4.6 Freedom from arbitrary interference with privacy is effectively guaranteed`) %>% 
  mutate(across(c("4.2 right to life","4.3 due process","4.6 freedom from arbitrary interference"),
    as.numeric)) %>% 
  mutate(
    Prom_procjust = round(rowMeans(select(., `4.2 right to life`,`4.3 due process`,`4.6 freedom from arbitrary interference`),
        na.rm = TRUE)* 100,2)) %>%
  mutate(year = 2013)
  
  
# Para 2018  
WJP_18 <- read_xlsx("datos/wjp.xlsx", sheet = 6)

WJP_18pj <- WJP_18 %>% 
  slice(c(2, 26, 27, 30)) %>% 
  select("...25", "...66","...98","...108","...111", "...35") %>% 
  rename(c("Colombia" = "...25", 
           "Mexico" = "...66", 
           "Sweden" = "...98",
           "United States" = "...108", 
           "Venezuela, RB" = "...111", 
           "El Salvador" = "...35")) 

WJP_18pj <- WJP_18pj[-1, ]

WJP_18pj <- as.data.frame(t(WJP_18pj))

WJP_18pj$Country <- rownames(WJP_18pj)
rownames(WJP_18pj) <- NULL

WJP_18pj <- WJP_18pj[, c("Country", names(WJP_18pj)[1:3])]

colnames(WJP_18pj) <- c("Country", "4.2 right to life", "4.3 due process", "4.6 freedom from arbitrary interference")

WJP_18pj <- WJP_18pj %>% 
   mutate(across(-Country, ~ round(as.numeric(.x), 2))) %>% 
   mutate(Prom_procjust = round(rowMeans(
     select(., "4.2 right to life", "4.3 due process", "4.6 freedom from arbitrary interference"), na.rm = TRUE)* 100,2)) %>%
  mutate(year = 2018)

# Para 2023 
WJP_23 <- read_xlsx("datos/wjp.xlsx", sheet = 11)

WJP_23pj <- WJP_23 %>% 
  select("Country","Colombia","Mexico","Sweden","United States","Venezuela, RB","El Salvador") %>% 
  slice(c(24,25,28))

WJP_23pj <- WJP_23pj %>%
  column_to_rownames("Country") %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column(var = "Country") %>%  # pasa los nombres de fila a una columna
  rename(
    "4.2 right to life" = `4.2 The right to life and security of the person is effectively guaranteed`,
    "4.3 due process" = `4.3 Due process of the law and rights of the accused`,
    "4.6 freedom from arbitrary interference" = `4.6 Freedom from arbitrary interference with privacy is effectively guaranteed`) %>% 
  mutate(across(c("4.2 right to life","4.3 due process","4.6 freedom from arbitrary interference"),
                as.numeric)) %>% 
  mutate(across(-Country, ~ round(as.numeric(.x), 2))) %>% 
  mutate(Prom_procjust = round(rowMeans(
    select(., "4.2 right to life", "4.3 due process", "4.6 freedom from arbitrary interference"),  na.rm = TRUE)* 100,2)) %>% 
  mutate(year = 2023)

# Total 
WJP_procjtotal <- rbind(WJP_13pj, WJP_18pj,WJP_23pj)

WJP_procjtotal <- WJP_procjtotal %>% 
  mutate(Country = case_when(
    Country == "United States" ~ "United States of America",
    Country == "Venezuela, RB" ~ "Venezuela", 
    TRUE ~ Country))


# 2): WJP Factor 7 Civil justice 

# Para 2013 

WJP_cj13 <- WJP_13 %>% 
  select("Country", "Colombia","Mexico","Sweden","United States","Venezuela, RB","El Salvador") %>% 
  slice(c(40)) 

WJP_cj13 <- WJP_cj13 %>% 
    select(-1) %>%  
    pivot_longer(
      cols = everything(),
      names_to = "Country",
      values_to = "Value") %>% 
  rename("Factor 7 civil justice"="Value") %>% 
  mutate(year = 2013, "Factor 7 civil justice" = round(as.numeric(`Factor 7 civil justice`) *100,2))

# 2018 

WJP_cj18 <- WJP_18 %>% 
  slice(c(2, 43)) %>% 
  select("...25", "...66","...98","...108","...111","...35") %>% 
  rename(c("Colombia" = "...25", 
           "Mexico" = "...66", 
           "Sweden" = "...98",
           "United States" = "...108", 
           "Venezuela, RB" = "...111",
           "El Salvador" = "...35")) %>% 
  slice(2) %>% 
  t() %>% 
  as.data.frame()

colnames(WJP_cj18) <- "Factor 7 civil justice"

WJP_cj18$Country <- rownames(WJP_cj18)

rownames(WJP_cj18) <- NULL

WJP_cj18 <- WJP_cj18 %>% 
  select(Country,"Factor 7 civil justice") %>% 
  mutate(year = 2018, "Factor 7 civil justice" = round(as.numeric(`Factor 7 civil justice`)*100,2))

# Para 2023 

WJP_cj23 <- WJP_23 %>% 
  select("Country","Colombia","Mexico","Sweden","United States", "Venezuela, RB","El Salvador") %>% 
  slice(c(41))

WJP_cj23 <- WJP_cj23 %>% 
  select(-1) %>%  # elimina la columna del factor
  pivot_longer(
    cols = everything(),
    names_to = "Country",
    values_to = "Value") %>% 
  rename("Factor 7 civil justice"="Value") %>% 
  mutate(year = 2023, "Factor 7 civil justice" = round(as.numeric(`Factor 7 civil justice`)*100,2))

## Base con los tres años
WJP_civiljtotal <- rbind(WJP_cj13, WJP_cj18,WJP_cj23)

WJP_civiljtotal <- WJP_civiljtotal %>% 
  mutate(Country = case_when(
    Country == "United States" ~ "United States of America",
    Country == "Venezuela, RB" ~ "Venezuela", 
    TRUE ~ Country))


# 3): WJP Factor 8 Criminal justice

# Para 2013

WJP_crimj13 <- WJP_13 %>% 
  select("Country", "Colombia","Mexico","Sweden","United States","Venezuela, RB","El Salvador") %>% 
  slice(c(48)) 

WJP_crimj13 <- WJP_crimj13 %>% 
  select(-1) %>%  # elimina la columna del factor
  pivot_longer(
    cols = everything(),
    names_to = "Country",
    values_to = "Value") %>% 
  rename("Factor 8 criminal justice"="Value") %>% 
  mutate(year = 2013, "Factor 8 criminal justice" = round(as.numeric(`Factor 8 criminal justice`)*100,2))

# Para 2018

WJP_crimj18 <- WJP_18 %>% 
  slice(c(2, 51)) %>% 
  select("...25", "...66","...98","...108","...111","...35") %>% 
  rename(c("Colombia" = "...25", 
           "Mexico" = "...66", 
           "Sweden" = "...98",
           "United States" = "...108", 
           "Venezuela, RB" = "...111",
           "El Salvador" = "...35")) %>% 
  slice(2) %>% 
  t() %>% 
  as.data.frame()

colnames(WJP_crimj18) <- "Factor 8 criminal justice"

WJP_crimj18$Country <- rownames(WJP_crimj18)

rownames(WJP_crimj18) <- NULL

WJP_crimj18 <- WJP_crimj18 %>% 
  select(Country,"Factor 8 criminal justice") %>% 
  mutate(year = 2018, "Factor 8 criminal justice" = round(as.numeric(`Factor 8 criminal justice`)*100,2))

# Para 2023

WJP_crimj23 <- WJP_23 %>% 
  select("Country","Colombia","Mexico","Sweden","United States", "Venezuela, RB","El Salvador") %>% 
  slice(c(49))

WJP_crimj23 <- WJP_crimj23 %>% 
  select(-1) %>%  # elimina la columna del factor
  pivot_longer(
    cols = everything(),
    names_to = "Country",
    values_to = "Value") %>% 
  rename("Factor 8 criminal justice"="Value") %>% 
  mutate(year = 2023, "Factor 8 criminal justice" = round(as.numeric(`Factor 8 criminal justice`)*100,2))


WJP_crimjtotal <- rbind(WJP_crimj13, WJP_crimj18,WJP_crimj23)

WJP_crimjtotal <- WJP_crimjtotal %>% 
  mutate(Country = case_when(
         Country == "United States" ~ "United States of America",
         Country == "Venezuela, RB" ~ "Venezuela", 
         TRUE ~ Country))


# Datos de HFI 

# 4): HFI Bi. Judicial independence
# 5): HFI Bviii. Police and crime (pendiente que respondan si algo de UNODC entra o no)
# 6): Bi. Homicide 
# 7): Bii. Disappearances, conflicts, and terrorism
# 8): Bv. Integrity of the legal system
# 9): Biv. Military interference

HFI_edoder <- HFI_base %>% 
  select("Year","ISO", "Country","Bi  Judicial independence","Bviii Police and crime", "Bi Homicide", `Bii Disappearances, Conflicts, and Terrorism`,
         "Bv Legal integrity", "Biv Military interference") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c("Bi  Judicial independence",
                  "Bviii Police and crime",
                  "Bi Homicide", 
                  `Bii Disappearances, Conflicts, and Terrorism`, 
                  "Bv Legal integrity",
                  "Biv Military interference"),
                ~ round(. * 10, 2)))

#### Unir bases para poder hacer promedio de Estado de Derecho 

edo_derecho <- HFI_edoder %>%
  left_join(WJP_civiljtotal, by = c("Country", "Year" = "year")) %>%
  left_join(WJP_crimjtotal, by = c("Country", "Year" = "year")) %>%
  left_join(select(WJP_procjtotal,Country,year,Prom_procjust),
            by = c("Country", "Year" = "year"))

edo_derecho <- edo_derecho %>% 
  mutate(`1. Estado de derecho, seg y protección` = round(rowMeans(
    select(.,"Bi  Judicial independence":"Prom_procjust"), na.rm = TRUE),2))

#### Base 6. - Libertad como no dominicación #### 

# 10 variables (7 VDEM, 2 WJP, Uneso + UNDP), Ya en el indice con promedios: 8

# 1): v2mecenefm_osp (escala 0-4) 
# 2): v2meslfcen_osp (escala 0-3)
# 3) WJP 1.3 Government powers are effectively limited by the judiciary + (v2jucomp_osp) compliance judiciary +  (v2clrspct_osp) rigourous impartial law enforcement
# 4) WJP 1.2 Government powers are effectively limited by the legislature
# 5) (v2x_cspart)
# 6) (v2clkill_osp) (escala 0-4) 
# 7)  Vdem - Labor/trade union organization engagement v2catrauni
# 8) Competenecias educativas (unesco + undp)

# Nuevo compontente: competencias educativas - promedio de media de años en escuela y preparación para el futuro (matematicas y lectura)

# Se extraen las variables de V-DEM (7) 

vdem_libnodom <- vdem_base %>% 
  select("year","country_name", "country_text_id","v2mecenefm_osp","v2meslfcen_osp", "v2jucomp_osp","v2clrspct_osp", "v2x_cspart","v2clkill_osp", "v2catrauni_osp") %>% 
  filter(year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(v2mecenefm_osp), ~ .x * 25)) %>% 
  mutate(across(c(v2meslfcen_osp), ~ (.x / 3) * 100)) %>% 
  mutate(across(c(v2jucomp_osp), ~ .x * 25)) %>% 
  mutate(across(c(v2clrspct_osp), ~ .x * 25)) %>% 
  mutate(v2x_cspart=v2x_cspart* 100) %>%
  mutate(across(c(v2clkill_osp), ~ .x * 25)) %>% 
  mutate(across(c(v2catrauni_osp), ~ .x * 25)) %>% 
  mutate(
    across(
      -c(year, country_name, country_text_id),
      ~ round(.x, 2)))

# Se extraen las variables de WJP - limits legislature y limits judiciary

# 2013 

WJP_limpow13 <- WJP_13 %>% 
  select("Country", "Colombia","Mexico","Sweden","United States","Venezuela, RB","El Salvador") %>% 
  slice(c(5,6))


WJP_limpow13 <- WJP_limpow13 %>%
  column_to_rownames("Country") %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column(var = "Country") %>% 
  rename(
    "Gvt powers limited leg" = `1.2 Government powers are effectively limited by the legislature`, 
    "Gvt powers limited jud" = `1.3 Government powers are effectively limited by the judiciary`
  ) %>% 
  mutate(
    `Gvt powers limited leg` = round(as.numeric(`Gvt powers limited leg`) * 100, 2),
    `Gvt powers limited jud` = round(as.numeric(`Gvt powers limited jud`) * 100, 2),
    year = 2013
  )

# 2018 

WJP_limpow18 <- WJP_18 %>% 
  slice(c(8, 9)) %>% 
  select("...25", "...66","...98","...108","...111","...35",`PLEASE NOTE: The scores for the 2015, 2016, and 2017-18 indices were updated to account for methodological changes made in the 2017-2018 Index. Older versions of these scores might not match the revised versions.`) %>% 
  rename(c("Colombia" = "...25", 
           "Mexico" = "...66", 
           "Sweden" = "...98",
           "United States" = "...108", 
           "Venezuela, RB" = "...111",
           "El Salvador" = "...35")) 

WJP_limpow18 <- as.data.frame(t(WJP_limpow18))

WJP_limpow18$Country <- rownames(WJP_limpow18)
rownames(WJP_limpow18) <- NULL

colnames(WJP_limpow18) <- c("Gvt powers limited leg", "Gvt powers limited jud", "Country")

WJP_limpow18 <- WJP_limpow18[-7, ]

WJP_limpow18 <- WJP_limpow18 %>% 
  mutate(
    across(-Country, ~ as.numeric(.x)),
    `Gvt powers limited leg` = round(`Gvt powers limited leg` * 100, 2),
    `Gvt powers limited jud` = round(`Gvt powers limited jud` * 100, 2),
    year = 2018
  )
  
WJP_limpow18 <- WJP_limpow18 %>% 
  select(Country, `Gvt powers limited leg`, `Gvt powers limited jud`, year)

# 2023 

WJP_limpow23 <- WJP_23 %>% 
  select("Country", "Colombia","Mexico","Sweden","United States","Venezuela, RB","El Salvador") %>% 
  slice(c(6,7))

WJP_limpow23 <- WJP_limpow23 %>%
  column_to_rownames("Country") %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column(var = "Country") %>% 
  rename(
    "Gvt powers limited leg" = `1.1 Government powers are effectively limited by the legislature`, 
    "Gvt powers limited jud" = `1.2 Government powers are effectively limited by the judiciary`
  ) %>% 
  mutate(
    `Gvt powers limited leg` = round(as.numeric(`Gvt powers limited leg`) * 100, 2),
    `Gvt powers limited jud` = round(as.numeric(`Gvt powers limited jud`) * 100, 2),
    year = 2023
  )

WJP_limpow_total <- rbind(WJP_limpow13,WJP_limpow18,WJP_limpow23)

WJP_limpow_total <- WJP_limpow_total %>% 
  mutate(Country = case_when(
    Country == "United States" ~ "United States of America",
    Country == "Venezuela, RB" ~ "Venezuela", 
    TRUE ~ Country))

### Uniendo las dos bases 

nodom_total <- left_join(vdem_libnodom, WJP_limpow_total,
                            by = c("country_name" = "Country", "year"))


# Promedio para obtener la variable tres de la base - Contrapesos judiciales al ejecutivo

# 1)  WJP 1.3 Government powers are effectively limited by the judiciary
# 2  (v2jucomp_osp) compliance judiciary 
# 3) (v2clrspct_osp) rigourous impartial public administration

nodom_total<-nodom_total %>% 
  mutate(
    Contrap_jud_ejec = round(
      rowMeans(select(.,`Gvt powers limited jud`, v2jucomp_osp, v2clrspct_osp),na.rm = TRUE),2))

##Quitando las variables del promedio para no generar ruido
nodom_total<-nodom_total %>% 
  select(-c(`Gvt powers limited jud`, v2jucomp_osp, v2clrspct_osp))

### Promedio para obtener la variable de competencias educativas 

# 1) media de años escolares
undp <- read_xlsx("datos/undp.xlsx")

undp <- undp %>% 
  select(countryIsoCode,year,country,`escala 0-100`)

undp <- undp %>%
  mutate(
    country = case_when(
      country == "United States" ~ "United States of America",
      country == "Venezuela (Bolivarian Republic of)" ~ "Venezuela", 
      TRUE ~ country), year = as.numeric(year),`escala 0-100` = round(`escala 0-100`, 2)) %>% 
  filter(year %in% c(2013, 2018, 2023))
  
# 2) preparación para el futuro en matemáticas y lectura

unesco <- read_csv("datos/future_unesco.csv")

unesco <- unesco %>% 
  filter(year %in% c(2012, 2018, 2022)) %>% 
  mutate(value = round(value, 2), year = as.numeric(year))

# Cambiando los años solo para que coincidan con el resto 2012=2013 y 2022=2023

unesco <- unesco %>%
  mutate(
    year = case_when(
      year == 2012 ~ 2013,
      year == 2022  ~ 2023,
      TRUE ~ year
    )
  )

### Promedio de valores en unesco 

unesco_com <- unesco %>%
  filter(indicatorId %in% c("PREPFUTURE.2.READ", "PREPFUTURE.2.MATH")) %>%
  group_by(geoUnit,year) %>%
  summarise(
    promedio_mate_lec = round(mean(value, na.rm = TRUE),2),
    .groups = "drop"
  )

###Uniendo las dos bases
educ_nodom <- left_join(undp, unesco_com,
                         by = c("countryIsoCode" = "geoUnit", "year"))


#### seleccionando variables y obteniendo promedio final 

## Escala 0-100 (media años escolares)
## Value (promedio de preparación en matematicas y lectura)

educ_nodom <- educ_nodom %>%
  rename(
    ymedia_escolar = `escala 0-100`,
    prep_futuro = promedio_mate_lec
  )

### Dado que para venezuela no hay datos de preparación apra el futuro en matematicas y lectura, su valor para esta variable solo considera la media de años en escuela. 

educ_nodom <- educ_nodom %>%
  mutate(ymedia_escolar = as.numeric(ymedia_escolar)) %>% 
  mutate(prep_edu = round(rowMeans(cbind(ymedia_escolar, prep_futuro), na.rm = TRUE),2))

### Uniendo con el resto de no dominación 

nodom_total <- nodom_total %>%
  left_join(
    educ_nodom %>% select(country, year, prep_edu),
    by = c("country_name"="country", "year")
  )

## Calculando el promedio total para libertad como no dominación

nodom_total<-nodom_total %>% 
  mutate(
    `6. No dominación` = round(
      rowMeans(select(.,"v2mecenefm_osp":"prep_edu"),na.rm = TRUE),2))

### Bases con vertices que calculan el índice ####

HFI_lib_riq  <- HFI_lib_riq  %>% rename(year = Year, iso = ISO, country = Country)
lib_eco      <- lib_eco      %>% rename(year = Year, iso = ISO, country = Country)
lib_exp      <- lib_exp      %>% rename(year = Year, iso = ISO, country = Country)
edo_derecho  <- edo_derecho  %>% rename(year = Year, iso = ISO, country = Country)
HFI_der_prop  <- HFI_der_prop  %>% rename(year = Year, iso = ISO, country = Country)

vdem_ens_inv <- vdem_ens_inv %>% rename(iso = country_text_id, country = country_name)
asos_par_reg <- asos_par_reg %>% rename(iso = country_text_id, country = country_name)
mov_trans    <- mov_trans    %>% rename(iso = country_text_id, country = country_name)
nodom_total  <- nodom_total  %>% rename(iso = country_text_id, country = country_name)

base_final <- list(
  edo_derecho  %>% select(year, iso, country, `1. Estado de derecho, seg y protección`),
  lib_exp      %>% select(year, iso, country, `2. Libertad de expresión y medios`),
  asos_par_reg %>% select(year, iso, country, `3. Asociación, part y religión`),
  mov_trans    %>% select(year, iso, country, `4. Movimiento y tránsito`),
  vdem_ens_inv %>% select(year, iso, country, `5. Enseñanza e investigación`),
  nodom_total  %>% select(year, iso, country, `6. No dominación`),
  HFI_lib_riq  %>% select(year, iso, country, `7. Libertad para crear riqueza`),
  lib_eco      %>% select(year, iso, country, `8. Libertad económica general`),
  HFI_der_prop  %>% select(year, iso, country,  `9. Uso y protección de la propiedad`)
) %>%
  reduce(full_join, by = c("year", "iso", "country"))


### Índice total ###

indice <- base_final %>%
  mutate(
    # Índice político (60%)
    indice_politico = round(rowMeans(
      cbind(
        `1. Estado de derecho, seg y protección`,
        `2. Libertad de expresión y medios`,
        `3. Asociación, part y religión`,
        `4. Movimiento y tránsito`,
        `5. Enseñanza e investigación`,
        `6. No dominación`
      ),
      na.rm = TRUE),2),
    
    # Índice económico (40%)
    indice_economico = round(rowMeans(
      cbind(
        `7. Libertad para crear riqueza`,
        `8. Libertad económica general`,
        `9. Uso y protección de la propiedad`
      ),
      na.rm = TRUE),2),
    
    # Índice final ponderado
    indice_total = round((indice_politico * 0.6) + 
      (indice_economico * 0.4),2))



###### PRUEBAS RIESGO #####

###### PRUEBA 1. Correlaciones#######

variables_componentes <- list(
  C1 = edo_derecho  %>% select(-year, -iso, -country, -`1. Estado de derecho, seg y protección`),
  C2 = lib_exp      %>% select(-year, -iso, -country, -`2. Libertad de expresión y medios`),
  C3 = asos_par_reg %>% select(-year, -iso, -country, -`3. Asociación, part y religión`),
  C4 = mov_trans    %>% select(-year, -iso, -country, -`4. Movimiento y tránsito`),
  C5 = vdem_ens_inv %>% select(-year, -iso, -country, -`5. Enseñanza e investigación`),
  C6 = nodom_total  %>% select(-year, -iso, -country, -`6. No dominación`),
  C7 = HFI_lib_riq  %>% select(-year, -iso, -country, -`7. Libertad para crear riqueza`),
  C8 = lib_eco      %>% select(-year, -iso, -country, -`8. Libertad económica general`),
  C9 = HFI_der_prop %>% select(-year, -iso, -country, - `9. Uso y protección de la propiedad`)
)

### Nombres cortos de variables: 

tabla_nombres <- imap_dfr(variables_componentes, function(x, k) {
  tibble(componente = k,
         nombre_corto = paste0(seq_along(x), "_c", sub("C", "", k)),
         variable_original = names(x))
})
print(tabla_nombres, n = Inf)

write.csv(tabla_nombres, "robustez/tabla_nombres_variables.csv", row.names = FALSE)


## Preparación de datos
nombres <- setNames(names(indice)[4:12], names(variables_componentes))  # C1..C9 -> nombre largo
pol <- nombres[1:6]; eco <- nombres[7:9]

bases <- list(C1 = edo_derecho, C2 = lib_exp, C3 = asos_par_reg, C4 = mov_trans, C5 = vdem_ens_inv,
              C6 = nodom_total, C7 = HFI_lib_riq, C8 = lib_eco, C9 = HFI_der_prop)

clasif <- function(r) case_when(is.na(r) ~ "sin variación", r > 0.92 ~ "REDUNDANTE",
                                r >= 0.30 ~ "buena", r >= 0 ~ "DÉBIL", TRUE ~ "NEGATIVA")

pares <- function(x) {                       # un renglón por par de variables
  m <- cor(x, use = "pairwise.complete.obs"); m[is.nan(m)] <- NA
  as.data.frame(as.table(m)) %>%
    filter(as.character(Var1) < as.character(Var2)) %>%
    transmute(var1 = Var1, var2 = Var2, r = round(Freq, 2), clasificacion = clasif(Freq))
}
rk  <- function(x, y) ave(-x, y, FUN = rank)                                    # ranking por año
idx <- function(d) 0.6 * rowMeans(d[pol], na.rm = TRUE) + 0.4 * rowMeans(d[eco], na.rm = TRUE)

## Correlación interna, caso por caso 
pares_internos <- imap_dfr(variables_componentes, ~ pares(.x) %>% mutate(componente = .y, .before = 1))
print(pares_internos %>% arrange(componente, desc(r)))     # todos los pares
print(pares_internos %>% filter(clasificacion != "buena")) # solo los problemáticos
print(count(pares_internos, componente, clasificacion))    # resumen

## entre componentes e índice
comps <- indice %>% select(all_of(nombres), indice_total) %>% setNames(c(names(nombres), "Índice"))
print(pares(comps) %>% arrange(desc(r)))

#### Heatmaps
heat <- function(m, titulo) {
  as.data.frame(as.table(round(m, 2))) %>%
    mutate(color = case_when(
      Freq == 1.00 ~ "Blanco",
      Freq > 0.92  ~ "Verde intenso",
      Freq >= 0    ~ "Verde claro",
      Freq < 0     ~ "Rojo",
      TRUE ~ NA_character_
    )) %>%
    ggplot(aes(Var1, Var2, fill = color)) +
    geom_tile(color = "white") +
    geom_text(aes(label = sprintf("%.2f", Freq)), size = ampl_fact*2, family = "Helv-Regular", na.rm = TRUE) +
    scale_fill_manual(
      values = c(
        "Rojo" = "#d73027",
        "Verde claro" = "#d9f0d3",
        "Verde intenso" = "#1a9850",
        "Blanco" = "#FFFFFF"
      ),
      na.value = "white",
      name = "r"
    ) +
    scale_y_discrete(limits = rev) +
    labs(title = titulo, x = NULL, y = NULL) +
    theme_minimal(base_family = "Helv-Regular") +
    theme(legend.position = "none",
          axis.text.x = element_text(angle = 0, hjust = 0.5,size = ampl_fact*3.5),
          axis.text.y = element_text(angle = 0, hjust = 0.5,size = ampl_fact*3.5),
          plot.title = element_text(family = "Helv-Bold", hjust = -0.03,size = ampl_fact*6))
}
h <- heat(cor(comps, use = "pairwise.complete.obs"), "Componentes e índice total")
print(h); ggsave("imagenes/Heatmap_componentes.png", h, width = 9, height = 8, dpi = 300)
for (k in names(variables_componentes)) {
  x <- variables_componentes[[k]]
  colnames(x) <- tabla_nombres$nombre_corto[tabla_nombres$componente == k]
  h <- heat(cor(x, use = "pairwise.complete.obs"), paste("Correlación interna", k))
  print(h)
  ggsave(paste0("imagenes/Heatmap_interno_", k, ".png"), h, width = 7, height = 6, dpi = 300)
}

#### Preparación de datos para quitar una variable a la vez#####

bases <- list(C1 = edo_derecho, C2 = lib_exp, C3 = asos_par_reg, C4 = mov_trans,
              C5 = vdem_ens_inv, C6 = nodom_total, C7 = HFI_lib_riq,
              C8 = lib_eco, C9 = HFI_der_prop)

# Calcula el índice quitando una variable 
calc <- function(quitar = NULL, w_pol = 0.6) {
  imap(bases, function(d, k) {
    vars <- setdiff(names(variables_componentes[[k]]), quitar)
    tibble(year = d$year, country = d$country,
           !!k := rowMeans(as.matrix(d[vars]), na.rm = TRUE))
  }) %>%
    reduce(full_join, by = c("year", "country")) %>%
    mutate(indice = round(w_pol       * rowMeans(select(., C1:C6), na.rm = TRUE) +
                            (1 - w_pol) * rowMeans(select(., C7:C9), na.rm = TRUE), 2)) %>%
    group_by(year) %>%
    mutate(rank = rank(-indice, ties.method = "min")) %>%
    ungroup() %>%
    select(year, country, indice, rank)
}

base <- calc() %>% rename(indice_base = indice, rank_base = rank)   

tabla_nombres <- imap_dfr(variables_componentes, function(x, k) {
  tibble(componente = k,
         nombre_corto = paste0(seq_along(x), "_c", sub("C", "", k)),
         variable_original = names(x))
})


#### PRUEBA 2. Quitar una variable a la vez ####

loo <- map2_dfr(tabla_nombres$componente, tabla_nombres$variable_original, function(k, v) {
  calc(quitar = v) %>% mutate(componente = k, variable_original = v)
}) %>%
  left_join(tabla_nombres, by = c("componente", "variable_original")) %>%
  left_join(base, by = c("year", "country")) %>%
  mutate(dif_puntos = round(indice - indice_base, 2),
         dif_rank   = rank - rank_base)

# Resumen por variable quitada
resumen_loo <- loo %>%
  group_by(componente, nombre_corto, variable_original) %>%
  summarise(
    dif_media_abs   = round(mean(abs(dif_puntos), na.rm = TRUE), 2),
    dif_max_abs     = round(max(abs(dif_puntos),  na.rm = TRUE), 2),
    obs_cambia_rank = sum(dif_rank != 0, na.rm = TRUE),
    max_cambio_rank = max(abs(dif_rank), na.rm = TRUE),
    .groups = "drop") %>%
  arrange(desc(dif_media_abs))

print(resumen_loo, n = Inf)
write.csv(resumen_loo, "robustez/Prueba1_quitar_variable.csv", row.names = FALSE)

# Casos donde cambia el ranking
print(loo %>% filter(dif_rank != 0) %>%
        select(year, country, nombre_corto, rank_base, rank, dif_puntos), n = Inf)
loo %>%
  filter(dif_rank != 0) %>%
  select(year, country, nombre_corto, rank_base, rank, dif_puntos) %>%
  write.csv("robustez/Prueba1_cambios_ranking.csv", row.names = FALSE)


iso_paises <- c("Colombia" = "COL", "El Salvador" = "SLV", "Mexico" = "MEX",
                "Sweden" = "SWE", "United States of America" = "USA", "Venezuela" = "VEN")
#heatmap

g1 <- ggplot(loo, aes(iso_paises[country],
                      factor(nombre_corto, levels = rev(tabla_nombres$nombre_corto)),
                      fill = dif_puntos)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.1f", dif_puntos)), size = ampl_fact*1.5, family = "Helv-Regular") +
  scale_fill_gradient2(low = "#d73027", mid = "white", high = "#1a9850", name = "Δ puntos") +
  facet_wrap(~ year) +
  labs(title = "Cambio en el índice al quitar cada variable", x = NULL, y = NULL) +
  theme_minimal(base_family = "Helv-Regular") +
  theme(plot.title  = element_text(family = "Helv-Bold", hjust = -0.03,size = ampl_fact*4),
        strip.text  = element_text(family = "Helv-Bold",size = ampl_fact*3.5),
        axis.text.x = element_text(family = "Helv-Bold", size = ampl_fact*3.5),
        axis.text.y = element_text(family = "Helv-Bold", size = ampl_fact*3.5))
ggsave("imagenes/Prueba1_quitar_variable.png", g1, width = 10, height = 9, dpi = 300)

#### PRUEBA 3. Ponderaciones distintas a 60/40 ####

indice_pond <- base_final %>%
  mutate(
    indice_politico  = round(rowMeans(select(., `1. Estado de derecho, seg y protección`:`6. No dominación`), na.rm = TRUE), 2),
    indice_economico = round(rowMeans(select(., `7. Libertad para crear riqueza`:`9. Uso y protección de la propiedad`), na.rm = TRUE), 2),
    i_70_30   = round(0.7 * indice_politico + 0.3 * indice_economico, 2),
    i_60_40   = round(0.6 * indice_politico + 0.4 * indice_economico, 2),
    i_50_50   = round(0.5 * indice_politico + 0.5 * indice_economico, 2),
    i_40_60   = round(0.4 * indice_politico + 0.6 * indice_economico, 2),
    i_9simple = round(rowMeans(select(., `1. Estado de derecho, seg y protección`:`9. Uso y protección de la propiedad`), na.rm = TRUE), 2)
  ) %>%
  group_by(year) %>%
  mutate(across(starts_with("i_"), ~ rank(-.x, ties.method = "min"),
                .names = "rank_{sub('i_', '', .col)}")) %>%
  ungroup()

# Tabla completa
tabla_resultado <- indice_pond %>%
  select(year, country, starts_with("i_"), starts_with("rank_")) %>%
  arrange(year, rank_60_40)
write.csv(tabla_resultado, "robustez/Prueba2_ponderaciones_detalle.csv", row.names = FALSE)

# Resumen frente al 60/40
resumen_pond <- tibble(
  ponderacion = c("70/30", "50/50", "40/60", "9 componentes iguales (≈66.7/33.3)"),
  casos_cambian_lugar = with(indice_pond, c(sum(rank_70_30 != rank_60_40), sum(rank_50_50 != rank_60_40),
                                            sum(rank_40_60 != rank_60_40), sum(rank_9simple != rank_60_40))),
  dif_max_puntos = with(indice_pond, round(c(max(abs(i_70_30 - i_60_40)), max(abs(i_50_50 - i_60_40)),
                                             max(abs(i_40_60 - i_60_40)), max(abs(i_9simple - i_60_40))), 2))
)
print(resumen_pond)
write.csv(resumen_pond, "robustez/Prueba2_ponderaciones_resumen.csv", row.names = FALSE)

##### Gráfico libertad para crear riqueza #####

plot_V7<- ggplot(HFI_lib_riq) +
  geom_line(aes(x = year, y = `7. Libertad para crear riqueza`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = `7. Libertad para crear riqueza`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel( data = HFI_lib_riq %>% filter(!(country == "Colombia" & year == 2018)),
    aes(x = year, y = `7. Libertad para crear riqueza`, label = round(`7. Libertad para crear riqueza`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 1,
    box.padding = 0.35,
    point.padding = 0.4,
    min.segment.length = Inf)+
  labs(y = "", x = "", title = "Libertad para crear riqueza",caption="Fuente: elaboración propia con datos de Human Freedom Index.") + 
  scale_x_continuous(breaks = unique(HFI_lib_riq$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6* ampl_fact,hjust = 0),
    legend.key.spacing.y = unit(0.1, "cm"),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/L. crear riqueza.png", 
       plot = plot_V7,  
       width = 16, 
       height = 8, 
       dpi = 300)

##### Gráfico Enseñanza e investigación #####

plot_V5<- ggplot(vdem_ens_inv) +
  geom_line(aes(x = year, y =  `5. Enseñanza e investigación`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = `5. Enseñanza e investigación`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    data = vdem_ens_inv %>% filter(!(country %in% c("Mexico", "Sweden") & year == 2018)),
    aes(x = year, y = `5. Enseñanza e investigación`, label = round(`5. Enseñanza e investigación`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 25,
    box.padding = 0.3,
    point.padding = 0.4,
    min.segment.length = Inf) +
  geom_text_repel(
    data = vdem_ens_inv %>% filter(country == "Mexico" & year == 2018),
    aes(x = year, y = `5. Enseñanza e investigación`, label = round(`5. Enseñanza e investigación`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    nudge_y = 0.9,
    nudge_x = 0.3,
    direction = "y",
    segment.color = NA) +
  labs(y = "", x = "", title = "Enseñanza e investigación",caption="Fuente: elaboración propia con datos de Varieties of Democracy (V-Dem).") + 
  scale_x_continuous(breaks = unique(vdem_ens_inv$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.key.spacing.y = unit(0.1, "cm"),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/Enseñanza e inv.png", 
       plot = plot_V5,  
       width = 16, 
       height = 8, 
       dpi = 300)

##### Gráfico Asociación, part y religión ##### 

plot_V3<- ggplot(asos_par_reg) +
  geom_line(aes(x = year, y = `3. Asociación, part y religión`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y =`3. Asociación, part y religión`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    data = asos_par_reg %>% filter(
      !(country == "Colombia" & year == 2018),
      !(country == "Sweden" & year %in% c(2013, 2018, 2023))),
    aes(x = year, y = `3. Asociación, part y religión`, label = round(`3. Asociación, part y religión`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 15,
    box.padding = 0.3,
    point.padding = 0.4,
    min.segment.length = Inf) +
  labs(y = "", x = "", title = "Asociación, participación y religión",caption= "Fuente: elaboración propia con datos de Varieties of Democracy (V-Dem) y Civil Liberty Dataset.") + 
  scale_x_continuous(breaks = unique(asos_par_reg$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.key.spacing.y = unit(0.1, "cm"),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/Asoc, par, reg.png", 
       plot = plot_V3,  
       width = 16, 
       height = 8, 
       dpi = 300)

##### Gráfico Libertad de movimiento y tránsito ####

plot_V4 <- ggplot(mov_trans) +
  geom_line(aes(x = year, y = `4. Movimiento y tránsito`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = `4. Movimiento y tránsito`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    data = mov_trans %>% 
      filter(
        !(country %in% c("Colombia", "United States of America", "El Salvador") & year == 2013),
        !(country == "Sweden" & year == 2018)),
     aes(x = year, y = `4. Movimiento y tránsito`, label = round(`4. Movimiento y tránsito`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 9,
    box.padding = 0.3,
    point.padding = 0.6,
    min.segment.length = Inf) +
   geom_text_repel(
    data = mov_trans %>% filter(country == "El Salvador" & year == 2013),
    aes(x = year, y = `4. Movimiento y tránsito`, label = round(`4. Movimiento y tránsito`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    nudge_y = -2,
    nudge_x = 0.25,
    direction = "y",
    segment.color = NA) +
  labs(y = "", x = "", title = "Libertad de movimiento y tránsito", caption="Fuente: elaboración propia con datos de Varieties of Democracy (V-Dem) y Civil Liberty Dataset.") + 
  scale_x_continuous(breaks = unique(mov_trans$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    legend.key.spacing.y = unit(0.1, "cm"),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/L. mov y trans.png", 
       plot = plot_V4,  
       width = 16, 
       height = 8, 
       dpi = 300)

##### Gráfico Uso y protección de la propiedad  ####

plot_V9<- ggplot(HFI_der_prop) +
  geom_line(aes(x = year, y =  `9. Uso y protección de la propiedad`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y =  `9. Uso y protección de la propiedad`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    aes(x = year, y =  `9. Uso y protección de la propiedad`, label = round( `9. Uso y protección de la propiedad`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 39,
    box.padding = 0.35,
    point.padding = 0.3,
    min.segment.length = Inf) +
  labs(y = "", x = "", title = "Uso y protección de la propiedad",caption="Fuente: elaboración propia con datos de Human Freedom Index e International Property Rights Index.") + 
  scale_x_continuous(breaks = unique(HFI_der_prop$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    legend.key.spacing.y = unit(0.1, "cm"),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/Uso y protección propiedad.png", 
       plot = plot_V9,  
       width = 16, 
       height = 8, 
       dpi = 300)

#### Gráfico Libertad económica general ####

plot_V8<- ggplot(lib_eco) +
  geom_line(aes(x = year, y =   `8. Libertad económica general`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y =   `8. Libertad económica general`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    data = lib_eco %>% 
      filter(!(country %in% c("Mexico", "Sweden") & year == 2018),
             !(country == "El Salvador" & year == 2023)),
    aes(x = year, y = `8. Libertad económica general`, label = round(`8. Libertad económica general`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 5,
    box.padding = 0.3,
    point.padding = 0.4,
    min.segment.length = Inf) +
  geom_text_repel(
    data = lib_eco %>% filter(country == "Mexico" & year == 2018),
    aes(x = year, y = `8. Libertad económica general`, label = round(`8. Libertad económica general`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    nudge_y = -2.5,
    nudge_x = 0.1,
    direction = "y",
    segment.color = NA) +
  labs(y = "", x = "", title = "Libertad económica general",caption="Fuente: elaboración propia con datos de Human Freedom Index y Economic Freedom of the World.") + 
  scale_x_continuous(breaks = unique(lib_eco$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.key.spacing.y = unit(0.1, "cm"),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/L. económica general.png", 
       plot = plot_V8,  
       width = 16, 
       height = 8, 
       dpi = 300)

#### Gráfico Libertad de expresión y medios #####

plot_V2<- ggplot(lib_exp) +
  geom_line(aes(x = year, y = `2. Libertad de expresión y medios`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = `2. Libertad de expresión y medios`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    data = lib_exp %>% filter(!(country == "El Salvador" & year == 2018),
                             !(country == "Sweden" & year == 2013)),
    aes(x = year, y = `2. Libertad de expresión y medios`, label = round(`2. Libertad de expresión y medios`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 24,
    box.padding = 0.4,
    point.padding = 0.3,
    min.segment.length = Inf) +
  labs(y = "", x = "", title = "Libertad de expresión y medios",caption="Fuente: elaboración propia con datos de Human Freedom Index, Freedom in the World y Civil Liberty Dataset.") + 
  scale_x_continuous(breaks = unique(lib_exp$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.key.spacing.y = unit(0.1, "cm"),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/L. expresión y medios.png", 
       plot = plot_V2,  
       width = 16, 
       height = 8, 
       dpi = 300)

#### Gráfico Edo de derecho, seguridad y protección #####

plot_V1<- ggplot(edo_derecho) +
  geom_line(aes(x = year, y = `1. Estado de derecho, seg y protección`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = `1. Estado de derecho, seg y protección`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    aes(x = year, y = `1. Estado de derecho, seg y protección`, label = round(`1. Estado de derecho, seg y protección`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 42,
    box.padding = 0.4,
    point.padding = 0.3,
    min.segment.length = Inf) +
  labs(y = "", x = "", title = "Estado de derecho, seguridad y protección",caption="Fuente: elaboración propia con datos de World Justice Project y Human Freedom Index.") + 
  scale_x_continuous(breaks = unique(edo_derecho$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.key.spacing.y = unit(0.1, "cm"),
    
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/Edo derecho, seg y protección.png", 
       plot = plot_V1,  
       width = 16, 
       height = 8, 
       dpi = 300)

#### Gráfico Libertad como no domininación #####

plot_V6<- ggplot(nodom_total) +
  geom_line(aes(x = year, y = `6. No dominación`, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = `6. No dominación`, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    data = nodom_total %>% filter(!(country == "Mexico" & year == 2018)),
    aes(x = year, y = `6. No dominación`, label = round(`6. No dominación`, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 42,
    box.padding = 0.4,
    point.padding = 0.3,
    min.segment.length = Inf) +
  labs(y = "", x = "", title = "Libertad como no dominación",caption="Fuente: elaboración propia con datos de Varieties of Democracy (V-Dem), World Justice Project, UNESCO y UNDP.") + 
  scale_x_continuous(breaks = unique(nodom_total$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c("Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c("Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    legend.key.spacing.y = unit(0.1, "cm"),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/L. como no dominación.png", 
       plot = plot_V6,  
       width = 16, 
       height = 8, 
       dpi = 300)


##### Gráfico completo  ##### 

plot_idl <- ggplot(indice) +
  geom_line(aes(x = year, y = indice_total, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = indice_total, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    aes(x = year, y = indice_total, label = round(indice_total, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 38,
    box.padding = 0.4,
    point.padding = 0.3,
    min.segment.length = Inf) +
  labs(y = "", x = "", title = "Índice de la Libertad",caption="Fuente: elaboración propia con datos de 9 indicadores creados con bases internacionales. Ver anexo metodológico.") + 
  scale_x_continuous(breaks = unique(indice$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    legend.key.spacing.y = unit(0.1, "cm"),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/Índice total.png", 
       plot = plot_idl,  
       width = 16, 
       height = 8, 
       dpi = 300)

##### Plot político  ##### 

plot_idl_pol <- ggplot(indice) +
  geom_line(aes(x = year, y = indice_politico, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = indice_politico, fill = country, color = country),
             shape = 21, size = 4.5, color = "white") +
  geom_text_repel(
    aes(x = year, y = indice_politico, label = round(indice_politico, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 41,
    box.padding = 0.4,
    point.padding = 0.3,
    min.segment.length = Inf) +
  labs(y = "", x = "", title = "Índice de la Libertad\n(Libertades políticas)", caption="Fuente: elaboración propia con datos de 6 indicadores creados con bases internacionales. Ver anexo metodológico.") + 
  scale_x_continuous(breaks = unique(indice$year)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c("Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    legend.key.spacing.y = unit(0.1, "cm"),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    panel.border = element_blank())

ggsave("imagenes/Índice político.png", 
       plot = plot_idl_pol,  
       width = 16, 
       height = 8, 
       dpi = 300)

##### Plot económico  ##### 

plot_idl_eco <- ggplot(indice) +
  geom_line(aes(x = year, y = indice_economico, color = country, group = country), 
            linewidth = 1.8, key_glyph = "point") + 
  geom_point(aes(x = year, y = indice_economico, fill = country, color = country),
             shape = 21, size = 5, color = "white") +
  geom_text_repel(
    data = indice %>% filter(
      !(country == "El Salvador" & year == 2023),
      !(country == "Colombia" & year == 2018)),
    aes(x = year, y = indice_economico, label = round(indice_economico, 1), color = country),
    size = 2.2 * ampl_fact,
    family = "Helv-Regular",
    show.legend = FALSE,
    seed = 25,
    box.padding = 0.5,
    point.padding = 0.3,
    force = 2,
    max.overlaps = Inf,
    min.segment.length = Inf,
    xlim = c(NA, max(indice$year) + 1.5)) +
  labs(y = "", x = "", title = "Índice de la Libertad\n(Libertades económicas)",caption="Fuente: elaboración propia con datos de 3 indicadores creados con bases internacionales. Ver anexo metodológico.") + 
  scale_x_continuous(breaks = unique(indice$year), 
                     expand = expansion(mult = c(0.05, 0.1))) + # más margen a la derecha del área de dibujo
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20))+
  scale_color_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" = "#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    labels = c("Colombia" = "Colombia", "El Salvador" = "El Salvador", "United States of America" = "Estados Unidos",
               "Mexico" = "México", "Sweden" = "Suecia", "Venezuela" = "Venezuela")) +
  scale_fill_manual(
    breaks = c("Colombia", "El Salvador", "United States of America", "Mexico", "Sweden", "Venezuela"),
    values = c(
      "Colombia" = "#f2774a", "El Salvador" ="#6783bb", "United States of America" = "#8064A2",
      "Mexico" = "#3a696fff", "Sweden" = "#6F9562", "Venezuela" = "#C0922D"),
    guide = "none") +
  guides(color = guide_legend(override.aes = list(
    shape = 21, size = 6,
    fill = c("#f2774a", "#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D"),
    color = c("#f2774a","#6783bb", "#8064A2", "#3a696fff", "#6F9562", "#C0922D")))) +
  theme_classic() +  
  labs(color = "") + 
  theme(
    legend.justification = "top",
    legend.key.size = unit(0.5, "cm"),
    legend.key.height = unit(0.5, "cm"), 
    legend.box.spacing = unit(0.5, "cm"), 
    axis.ticks.x = element_line(color = "black"),
    plot.title = element_text(margin = margin(b = 20), family = "Helv-Bold", size = 9 * ampl_fact, hjust = 0.5, lineheight = 0.4),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact), 
    axis.text.x = element_text(family = "Helv-Regular", size = 7 * ampl_fact, angle = 0, hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact, color = "black"),
    axis.title.y = element_text(family = "Helv-Bold", size = 8 * ampl_fact, lineheight = 0.4),
    legend.key.spacing.y = unit(0.1, "cm"),
    legend.text = element_text(family = "Helv-Regular", size = 8 * ampl_fact, color = "black", margin = margin(l = 2), lineheight = 0.25),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = 0),
     panel.border = element_blank())

ggsave("imagenes/Índice económico.png", 
       plot = plot_idl_eco,  
       width = 16, 
       height = 8, 
       dpi = 300)
