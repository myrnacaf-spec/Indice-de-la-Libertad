### ILM países extra de comparación + heatmaps ####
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
                , janitor
                , ggimage
                ,png
                ,patchwork)


### Gráficos ###
ampl_fact <- 6
library(sysfonts)
library(showtextdb)
library(showtext)

ruta_fuentes <- "Helvetica/"
font_add("Helv-Regular", regular = paste0(ruta_fuentes, "HelveticaNeueLight.otf"))
font_add("Helv-Medium", regular = paste0(ruta_fuentes, "HelveticaNeueMedium.otf"))
font_add("Helv-Bold", regular = paste0(ruta_fuentes, "HelveticaNeueBold.otf"))
showtext_auto()
ruta_banderas <- "Banderas/"

# Bases de datos #

# HFI #

HFI <- read_xlsx("datos/2025-human-freedom-index.xlsx")

# V-DEM 

load("datos/vdem.RData")

## Convirtiendo igual HFI y VDEM ##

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

## 2. Libertad de expresión y medios ####

#1 HFI: Fi. Direct attacks on the press

HFI_extraV2 <- HFI %>% 
  filter(Country %in% c("Mexico","Switzerland","Pakistan","Syria"))

HFI_extraV2 <- HFI_extraV2 %>% 
  select("Year","ISO", "Country","Fi Direct Attacks on Press") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(`Fi Direct Attacks on Press`),
                ~ round(. * 10,2)))


#2 Freedom house: FREEDOM OF EXPRESSION AND BELIEF: Are there free and independent media?

FH <- read_xlsx("datos/All_data_FIW_2013-2026.xlsx", sheet = 2)

FH_extraV2 <- FH %>% 
  filter(`Country/Territory` %in% c("Mexico","Switzerland","Pakistan","Syria"))

FH_extraV2 <- FH_extraV2 %>% 
  select(`Country/Territory`,"Edition", "D1") %>% 
  filter(Edition %in% c(2013,2018,2023)) %>% 
  mutate(across(c("D1"),
                ~ round(. * 25,2)))

#3 CLD - Freedom of Expression

cld <- read_xls("datos/CLD_2.9.xls")

cld_extraV2 <- cld %>% 
  select(Country, YEAR, freexp) %>% 
  filter(YEAR %in% c(2013,2018,2023)) %>% 
  mutate(freexp=round(freexp*25,2))

#### Uniendo todo 

lib_exp_extra <- HFI_extraV2 %>%
  left_join(FH_extraV2,
            by = c("Year" = "Edition",
                   "Country" = "Country/Territory")) %>%
  left_join(cld_extraV2,
            by = c("Year" = "YEAR",
                   "Country" = "Country"))

lib_exp_extra <- lib_exp_extra %>% 
  mutate(
    `2. Libertad de expresión y medios`  = round(rowMeans(select(., `Fi Direct Attacks on Press`:freexp), na.rm = TRUE),2))

#### Heatmap lib expresión ####

lib_exp_extra <- lib_exp_extra %>%
  select(Year, Country, `2. Libertad de expresión y medios`) %>%
  mutate(
    Year = as.numeric(as.character(Year)),
    Pais = dplyr::recode(
      Country,
      Mexico = "México",
      Pakistan = "Pakistán",
      Switzerland = "Suiza",
      Syria = "Siria"),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Suiza", "Pakistán", "Siria"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))

# Heatmap

plot_mexicoV2 <- ggplot(
  subset(lib_exp_extra, Pais == "México"),
  aes(
    x = Year,
    y = Pais,
    fill = `2. Libertad de expresión y medios`)) +
  geom_tile(
    color = "white",linewidth = 1) +
    geom_text(aes(label = round(`2. Libertad de expresión y medios`, 1)),
    size = 2.5 * ampl_fact,family = "Helv-Bold") +
  geom_image(
    aes(x = min(Year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "Libertad de expresión y medios",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(
    xlim = c(2008, 2025.2),
    clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

## OTROS
plot_otrosV2 <- ggplot(
  subset(lib_exp_extra, Pais != "México"),
  aes(x = Year,y = Pais,fill = `2. Libertad de expresión y medios`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`2. Libertad de expresión y medios`, 1)),
    size = 2.5 * ampl_fact,
    family = "Helv-Bold") +
  # Fondo solamente para la bandera de Pakistán
  geom_tile(data = subset(
    lib_exp_extra,
      Pais == "Pakistán"),
    aes(x = min(Year) - 4.3,y = Pais),
    fill = "#F2F2F2",
    color = "black",
    width = 0.70,
    height = 0.17) +
  geom_image(aes(
      x = min(Year) - 4.3,
      y = Pais,
      image = bandera),
    size = 0.08,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "",
    x = NULL,
    y = NULL,
    caption="Fuente: elaboración propia con datos de Human Freedom Index, Freedom in the World y Civil Liberty Dataset.")+
   scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -0.8,margin = margin(t = 25)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

# Uniendo plots
plot_finalV2 <- plot_mexicoV2 /
  plot_spacer() /
  plot_otrosV2 +
  plot_layout(
    heights = c(0.9, 0, 2))

### Guardando plot

ggsave(
  "imagenes/L. de expresión y medios_extra.png",
  plot = plot_finalV2,
  width = 10,
  height = 8,
  dpi = 300)


### 7. Libertad para crear riqueza ####

# Singapur, Perú, Argentina

HFI_extraV7 <- HFI %>% 
  filter(Country %in% c("Mexico","Singapore","Peru","Argentina"))
  
HFI_extraV7 <- HFI_extraV7 %>% 
  select("Year","ISO", "Country","Ei Credit market regulation","Eii Labor market regulations", "Eiii Business regulation") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(`Eiii Business regulation`,
                  `Eii Labor market regulations`,
                  `Ei Credit market regulation`),
                ~ round(. * 10, 2)))

## Promedio por país
HFI_extraV7 <- HFI_extraV7 %>% 
  mutate(
    `7. Libertad para crear riqueza` = round(
      rowMeans(select(., `Ei Credit market regulation`,
                      `Eii Labor market regulations`,
                      `Eiii Business regulation`),na.rm = TRUE),2))

#### Heatmap lib. crear riqueza ###

HFI_extraV7 <- HFI_extraV7 %>%
  select(Year, Country, `7. Libertad para crear riqueza`) %>%
  mutate(
    Year = as.numeric(as.character(Year)),
    Pais = dplyr::recode(
      Country,
      Mexico = "México",
      Singapore = "Singapur",
      Peru = "Perú",
      Argentina = "Argentina"),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Singapur", "Perú", "Argentina"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))

### Heatmap Libertad para crear riqueza ####

plot_mexicoV7 <- ggplot(
  subset(HFI_extraV7, Pais == "México"),
  aes(
    x = Year,
    y = Pais,
    fill = `7. Libertad para crear riqueza`)) +
  geom_tile(
    color = "white",linewidth = 1) +
    geom_text(aes(label = round(`7. Libertad para crear riqueza`, 1)),
    size = 2.5 * ampl_fact,family = "Helv-Bold") +
  geom_image(
    aes(x = min(Year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "Libertad para crear riqueza",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

### OTROS
plot_otrosV7 <- ggplot(
  subset(HFI_extraV7, Pais != "México"),
  aes(x = Year,y = Pais,fill = `7. Libertad para crear riqueza`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`7. Libertad para crear riqueza`, 1)),
             size = 2.5 * ampl_fact,
             family = "Helv-Bold") +
  # Fondo solamente para la bandera de Singapur
  geom_tile(data = subset(
    HFI_extraV7,
    Pais == "Singapur"),
    aes(x = min(Year) - 4.3,y = Pais),
    fill = "#F2F2F2",
    color = "black",
    width = 0.71,
    height = 0.175) +
  geom_image(aes(
    x = min(Year) - 4.3,
    y = Pais,
    image = bandera),
    size = 0.08,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "",
    x = NULL,
    y = NULL, 
    caption="Fuente: elaboración propia con datos de Human Freedom Index.") +
  scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    legend.position = "none",
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -0.23,margin = margin(t = 25)),
    panel.border = element_blank(),
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

## Uniendo plots
plot_finalV7 <- plot_mexicoV7 /
  plot_spacer() /
  plot_otrosV7 +
  plot_layout(
    heights = c(0.9, 0, 2))

ggsave(
  "imagenes/L. de crear riqueza_extra.png",
  plot = plot_finalV7,
  width = 10,
  height = 8,
  dpi = 300)

### 5. Enseñanza e investigación ####

vdem_ens_inv_extra <- vdem %>% 
  filter(country_name %in% c("Mexico","Costa Rica","New Zealand","Hungary"))
vdem_ens_inv_extra <- vdem_ens_inv_extra %>% 
  select("year", "country_name", "country_text_id",
         "v2clacfree_osp", "v2xca_academ", "v2cainsaut_osp") %>% 
  filter(year %in% c(2013, 2018, 2023)) %>% 
  mutate(across(c(v2clacfree_osp, v2cainsaut_osp), ~ round(.x * 25, 2))) %>% 
  mutate(v2xca_academ = round(v2xca_academ * 100, 2))

vdem_ens_inv_extra <- vdem_ens_inv_extra %>% 
  mutate(
    `5. Enseñanza e investigación` = round(rowMeans(select(., v2clacfree_osp, v2xca_academ, v2cainsaut_osp), na.rm = TRUE),2))


vdem_ens_inv_extra <- vdem_ens_inv_extra %>%
  select(year, country_name, `5. Enseñanza e investigación`) %>%
  mutate(
    Year = as.numeric(as.character(year)),
    Pais = dplyr::recode(
      country_name,
      Mexico = "México",
      `New Zealand` = "Nueva Zelanda",
      Hungary = "Hungría"),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Costa Rica", "Nueva Zelanda", "Hungría"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))

### Heatmap enseñanza e investigacion ####

plot_mexicoV5 <- ggplot(
  subset(vdem_ens_inv_extra, Pais == "México"),
  aes(
    x = year,
    y = Pais,
    fill = `5. Enseñanza e investigación`)) +
  geom_tile(
    color = "white",linewidth = 1) +
  geom_text(aes(label = round(`5. Enseñanza e investigación`, 1)),
    size = 2.5 * ampl_fact,family = "Helv-Bold") +
  geom_image(
    aes(x = min(year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "Enseñanza e investigación",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

### OTROS 
plot_otrosV5 <- ggplot(
  subset(vdem_ens_inv_extra, Pais != "México"),
  aes(x = year,y = Pais,fill = `5. Enseñanza e investigación`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`5. Enseñanza e investigación`, 1)),
             size = 2.5 * ampl_fact,
             family = "Helv-Bold") +
  geom_image(aes(
    x = min(year) - 4.3,
    y = Pais,
    image = bandera),
    size = 0.08,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9", 
      "#C7D2E5", 
      "#6783bb",
      "#324177"), 
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "",
    x = NULL,
    y = NULL, 
    caption="Fuente: elaboración propia con datos de Varieties of Democracy (V-Dem).") +
  scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -0.45,margin = margin(t = 25)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

## Uniendo plots
plot_finalV5 <- plot_mexicoV5 /
  plot_spacer() /
  plot_otrosV5 +
  plot_layout(
    heights = c(0.9, 0, 2))

ggsave(
  "imagenes/Enseñanza e investigación_extra.png",
  plot = plot_finalV5,
  width = 10,
  height = 8,
  dpi = 300)


#### 3. Asociacion part y religión #####

# 1 Vdem

vdem_asoc_par_reg_extra <- vdem %>% 
  filter(country_name %in% c("Mexico","Denmark","Bolivia","China"))

vdem_asoc_par_reg_extra<- vdem_asoc_par_reg_extra %>% 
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

cld_extraV3 <- cld %>% 
  filter(Country %in% c("Mexico","Denmark","Bolivia","China"))

cld_extraV3 <- cld_extraV3 %>% 
  select(Country, YEAR, frerel, freass) %>% 
  filter(YEAR %in% c(2013,2018,2023)) %>% 
  mutate(frerel = round(frerel * 25, 2)) %>% 
  mutate(freass = round(freass * 25, 2))

# Unir ambas bases V-DEM y CLD 

asos_par_reg_extra <- left_join(vdem_asoc_par_reg_extra, cld_extraV3, 
                          by = c("country_name" = "Country", "year" = "YEAR"))

#La variable freedom of religion es un promedio de Vdem y CLD: 

asos_par_reg_extra <- asos_par_reg_extra %>% 
  mutate(freerel_av = round(rowMeans(select(., frerel, v2clrelig_osp), na.rm = TRUE),2))

# Después de hacer todos los promedios necesarios, solo tomar las variables que finalmente conforman el indicador: 

asos_par_reg_extra <- asos_par_reg_extra %>% 
  select("year","country_name", "country_text_id","v2cseeorgs_osp","v2csreprss_osp", "freass", "freedom_pp", "freerel_av","v2csrlgrep_osp")

asos_par_reg_extra <- asos_par_reg_extra %>% 
  mutate(
    `3. Asociación, part y religión` = round(rowMeans(select(., v2cseeorgs_osp:v2csrlgrep_osp), na.rm = TRUE),2))


asos_par_reg_extra <- asos_par_reg_extra %>%
  select(year, country_name, `3. Asociación, part y religión`) %>%
  mutate(
    year = as.numeric(as.character(year)),
    Pais = dplyr::recode(
      country_name,
      Mexico = "México",
      Denmark = "Dinamarca",),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Dinamarca", "Bolivia", "China"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))


### Heatmap asociacion part y religión ####

plot_mexicoV3 <- ggplot(
  subset(asos_par_reg_extra, Pais == "México"),
  aes(
    x = year,y = Pais,fill = `3. Asociación, part y religión`)) +
  geom_tile(
    color = "white",linewidth = 1) +
  geom_text(aes(label = round(`3. Asociación, part y religión`, 1)),
            size = 2.5 * ampl_fact,family = "Helv-Bold") +
  geom_image(
    aes(x = min(year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  # Escala secuencial en 4 niveles
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "Asociación, participación y religión",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

### OTROS
plot_otrosV3 <- ggplot(
  subset(asos_par_reg_extra, Pais != "México"),
  aes(x = year,y = Pais,fill = `3. Asociación, part y religión`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`3. Asociación, part y religión`, 1)),
            size = 2.5 * ampl_fact,
            family = "Helv-Bold") +
  geom_image(aes(
    x = min(year) - 4.3,
    y = Pais,
    image = bandera),
    size = 0.07,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "",
    x = NULL,
    y = NULL, 
    caption = "Fuente: elaboración propia con datos de Varieties of Democracy (V-Dem) y Civil Liberty Dataset.") +
  scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    legend.position = "none",
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -0.55,margin = margin(t = 25)),
    panel.border = element_blank(),
    
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

## Uniendo plots
plot_finalV3 <- plot_mexicoV3 /
  plot_spacer() /
  plot_otrosV3 +
  plot_layout(
    heights = c(0.9, 0, 2))

ggsave(
  "imagenes/Asoc, part y religión_extra.png",
  plot = plot_finalV3,
  width = 10,
  height = 8,
  dpi = 300)


#### 4. Libertad de movimiento y tránsito ####

vdem_mov_tran_extra <-  vdem %>% 
  filter(country_name %in% c("Mexico","Malaysia","Uruguay","Nicaragua"))
  
vdem_mov_tran_extra <- vdem_mov_tran_extra %>% 
  select("year","country_name", "country_text_id","v2clfmove_osp","v2cldmovem_osp","v2cldmovew_osp") %>% 
  filter(year %in% c(2013,2018,2023)) %>% 
  mutate(across(c("v2clfmove_osp","v2cldmovem_osp","v2cldmovew_osp"), ~ round(.x * 25,2)))


cld_mov_extra <- cld %>% 
  filter(Country %in% c("Mexico","Malaysia","Uruguay","Nicaragua")) %>% 
  select(Country, YEAR, fremov) %>% 
  filter(YEAR %in% c(2013,2018,2023)) %>% 
  mutate(fremov=round(fremov*25,2))

# Unir ambas bases

mov_trans_extra <- left_join(vdem_mov_tran_extra, cld_mov_extra, 
                       by = c("country_name" = "Country", "year" = "YEAR"))

## Promedio
mov_trans_extra <- mov_trans_extra %>% 
  mutate(
    `4. Movimiento y tránsito` = round(rowMeans(select(., v2clfmove_osp:fremov), na.rm = TRUE),2))

# Para heatmap
mov_trans_extra <- mov_trans_extra %>%
  select(year, country_name,`4. Movimiento y tránsito`) %>%
  mutate(
    year = as.numeric(as.character(year)),
    Pais = dplyr::recode(
      country_name,
      Mexico = "México",
      Malaysia = "Malasia"),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Malasia", "Uruguay", "Nicaragua"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))

#### Heatmap libertad de movimiento y tránsito ####

plot_mexicoV4 <- ggplot(
  subset(mov_trans_extra, Pais == "México"),
  aes( x = year,y = Pais,fill = `4. Movimiento y tránsito`)) +
   geom_tile(
    color = "white",linewidth = 1) +
 geom_text(aes(label = round(`4. Movimiento y tránsito`, 1)),
            size = 2.5 * ampl_fact,family = "Helv-Bold") +
  geom_image( aes(x = min(year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "Libertad de movimiento y tránsito",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

### OTROS  ###
plot_otrosV4 <- ggplot(
  subset(mov_trans_extra, Pais != "México"),
  aes(x = year,y = Pais,fill = `4. Movimiento y tránsito`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`4. Movimiento y tránsito`, 1)),
            size = 2.5 * ampl_fact,
            family = "Helv-Bold") +
  geom_image(aes(
    x = min(year) - 4.3,
    y = Pais,
    image = bandera),
    size = 0.08,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
labs(
    title = "",
    x = NULL,
    y = NULL, 
    caption= "Fuente: elaboración propia con datos de Varieties of Democracy (V-Dem) y Civil Liberty Dataset.") +
  scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    legend.position = "none",
    panel.border = element_blank(),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -0.55,margin = margin(t = 25)),
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

## Uniendo plots
plot_finalV4 <- plot_mexicoV4 /
  plot_spacer() /
  plot_otrosV4 +
  plot_layout(
    heights = c(0.9, 0, 2))

ggsave(
  "imagenes/L. movimiento y tránsito_extra.png",
  plot = plot_finalV4,
  width = 10,
  height = 8,
  dpi = 300)

#### 9. Uso y protección propiedad ####

# Países = Australia, Panamá, Irán

HFI_der_prop_extra <-  HFI %>% 
  filter(Country %in% c("Mexico","Australia","Panama","Iran"))


HFI_der_prop_extra <- HFI_der_prop_extra %>% 
  select("Year","ISO", "Country","Biii  Property rights", "Giii Inheritance Rights", "Bvii Real property", "Bvi Contracts") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(`Biii  Property rights`,
                  `Giii Inheritance Rights`,
                  `Bvii Real property`, 
                  `Bvi Contracts`),
                ~ round(. * 10, 2)))

## La variable Real property rights/contracts, es un promedio de Bvii. Real property + Bvi. Contracts: 

HFI_der_prop_extra <- HFI_der_prop_extra %>% 
  mutate(realprop_contr = round(rowMeans(select(., `Bvii Real property`,`Bvi Contracts`), na.rm = TRUE),2))

## IPRI a 2023 
ipri_extra <- read_xlsx("datos/IPRI_extra.xlsx")

ipri_extra <- ipri_extra %>% 
  mutate(IPRI=IPRI/100)

ipri_extra <- ipri_extra %>% 
  mutate(IPRI=as.numeric(IPRI))


## Uniendo IPRI con el resto de las variables de HFI
HFI_der_prop_extra <- left_join(HFI_der_prop_extra, ipri_extra, 
                          by = c("Country","Year"))

## Seleccionando variables y sacando promedio

HFI_der_prop_extra <- HFI_der_prop_extra %>% 
  mutate(
    `9. Uso y protección de la propiedad` = round(rowMeans(select(., `Biii  Property rights`,`Giii Inheritance Rights`,realprop_contr,IPRI), na.rm = TRUE),2))

#### Heatmap uso y protección propiedad ####

HFI_der_prop_extra <- HFI_der_prop_extra %>%
  select(Year, Country, `9. Uso y protección de la propiedad`) %>%
  mutate(
    Year = as.numeric(as.character(Year)),
    Pais = dplyr::recode(
      Country,
      Mexico = "México",
      Panama = "Panamá",
      Iran = "Irán"),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Australia", "Panamá", "Irán"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))

# Heatmaps

plot_mexicoV9 <- ggplot(
  subset(HFI_der_prop_extra, Pais == "México"),
  aes(
    x = Year,
    y = Pais,
    fill = `9. Uso y protección de la propiedad`)) +
  geom_tile(
    color = "white",linewidth = 1) +
  geom_text(aes(label = round(`9. Uso y protección de la propiedad`, 1)),
            size = 2.5 * ampl_fact,family = "Helv-Bold") +
  geom_image(
    aes(x = min(Year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  # Escala secuencial en 4 niveles
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "Uso y protección de la propiedad",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(
    xlim = c(2008, 2025.2),
    clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

## OTROS
plot_otrosV9 <- ggplot(
  subset(HFI_der_prop_extra, Pais != "México"),
  aes(x = Year,y = Pais,fill = `9. Uso y protección de la propiedad`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`9. Uso y protección de la propiedad`, 1)),
            size = 2.5 * ampl_fact,
            family = "Helv-Bold") +
  geom_tile(data = subset(
    HFI_der_prop_extra,
    Pais == "Panamá"),
    aes(x = min(Year) - 4.3,y = Pais),
    fill = "#F2F2F2",
    color = "black",
    width = 0.70,
    height = 0.17) +
  geom_image(aes(
    x = min(Year) - 4.3,
    y = Pais,
    image = bandera),
    size = 0.08,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "",
    x = NULL,
    y = NULL,
    caption="Fuente: elaboración propia con datos de Human Freedom Index e International Property Rights Index.") +
  scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    legend.position = "none",
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -0.55,margin = margin(t = 25)),
    panel.border = element_blank(),
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

## Uniendo plots
plot_finalV9 <- plot_mexicoV9 /
  plot_spacer() /
  plot_otrosV9 +
  plot_layout(
    heights = c(0.9, 0, 2))

### Guardando plot
ggsave(
  "imagenes/Uso y protección propiedad_extra.png",
  plot = plot_finalV9,
  width = 10,
  height = 8,
  dpi = 300)

#### 8. Libertad económica general ####

HFI_libeco_extra <- HFI %>% 
  filter(Country %in% c("Mexico","Finland","South Africa","Ghana")) %>% 
  select("Year","ISO", "Country","C Sound Money", "D Freedom to trade internationally", "A Size of Government") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c(`C Sound Money`,
                  `D Freedom to trade internationally`,
                  `A Size of Government`),
                ~ round(. * 10,2)))

Fraser <- read_xlsx("datos/Fraser.xlsx")

fraser_libeco_extra <- Fraser %>% 
  filter(Countries %in% c("Mexico","Finland","South Africa","Ghana")) %>% 
  select("Year","Countries", "5D Freedom to enter markets and compete") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(`5D Freedom to enter markets and compete`=round(`5D Freedom to enter markets and compete`*10,2))


#Uniendo base

lib_eco_extra <- left_join(HFI_libeco_extra, fraser_libeco_extra, 
                     by = c("Country" = "Countries", "Year"))

## Promedio 
lib_eco_extra <- lib_eco_extra %>% 
  mutate(
    `8. Libertad económica general`  = round(rowMeans(select(., `C Sound Money`:`5D Freedom to enter markets and compete`), na.rm = TRUE),2))

##Para heatmap
lib_eco_extra <- lib_eco_extra %>%
  select(Year, Country, `8. Libertad económica general`) %>%
  mutate(
    Year = as.numeric(as.character(Year)),
    Pais = dplyr::recode(
      Country,
      Mexico = "México",
      Finland = "Finlandia", 
      `South Africa` = "Sudáfrica",
      Ghana = "Ghana"),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Finlandia", "Sudáfrica", "Ghana"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))


### Heatmap libertad económica general ####

plot_mexicoV8 <- ggplot(
  subset(lib_eco_extra, Pais == "México"),
  aes(x = Year,y = Pais,fill = `8. Libertad económica general`)) +
  geom_tile(
    color = "white",linewidth = 1) +
  geom_text(aes(label = round(`8. Libertad económica general`, 1)),
            size = 2.5 * ampl_fact,family = "Helv-Bold") +
   geom_image(
    aes(x = min(Year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
    labs(
    title = "Libertad económica general",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

### OTROS  ###
plot_otrosV8 <- ggplot(
  subset(lib_eco_extra, Pais != "México"),
  aes(x = Year,y = Pais,fill = `8. Libertad económica general`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`8. Libertad económica general`, 1)),
            size = 2.5 * ampl_fact,
            family = "Helv-Bold") +
  geom_tile(data = subset(
    lib_eco_extra,
    Pais == "Finlandia"),
    aes(x = min(Year) - 4.3, y = Pais),
    fill = "#F2F2F2",
    color = "black",
    width = 0.65,
    height = 0.14) +
  geom_image(aes(
    x = min(Year) - 4.3,
    y = Pais,
    image = bandera),
    size = 0.07,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "",
    x = NULL,
    y = NULL, 
    caption="Fuente: elaboración propia con datos de Human Freedom Index y Economic Freedom of the World.") +
  scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    legend.position = "none",
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -0.55,margin = margin(t = 25)),
    panel.border = element_blank(),
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

## Uniendo plots
plot_finalV8 <- plot_mexicoV8 /
  plot_spacer() /
  plot_otrosV8 +
  plot_layout(
    heights = c(0.9, 0, 2))

ggsave(
  "imagenes/L. económica general_extra.png",
  plot = plot_finalV8,
  width = 10,
  height = 8,
  dpi = 300)

#### 1. Edo de derecho, seguridad y protección  ####

# Japón, Brasil, Ecuador

# 9 variables 

# 1): WJP (4.2,4.3 y 4.6) - promedio de esos puntajes

WJP_13 <- read_xlsx("datos/wjp.xlsx", sheet = 2)

WJP_13pj_extra <- WJP_13 %>% 
  select("Country", "Mexico", "Japan","Brazil","Ecuador") %>% 
  slice(c(22, 23, 26))

WJP_13pj_extra <- WJP_13pj_extra %>%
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


# Para 2018 - Listo 
WJP_18 <- read_xlsx("datos/wjp.xlsx", sheet = 6)

WJP_18pj_extra <- WJP_18 %>% 
  slice(c(2, 26, 27, 30)) %>% 
  select("...66","...55","...17","...33") %>% 
  rename(c("Mexico" = "...66", 
           "Japan" = "...55",
           "Brazil" = "...17",
           "Ecuador" = "...33")) 

WJP_18pj_extra <- WJP_18pj_extra[-1, ]

WJP_18pj_extra <- as.data.frame(t(WJP_18pj_extra))

WJP_18pj_extra$Country <- rownames(WJP_18pj_extra)
rownames(WJP_18pj_extra) <- NULL

WJP_18pj_extra <- WJP_18pj_extra[, c("Country", names(WJP_18pj_extra)[1:3])]

colnames(WJP_18pj_extra) <- c("Country", "4.2 right to life", "4.3 due process", "4.6 freedom from arbitrary interference")

WJP_18pj_extra <- WJP_18pj_extra %>% 
  mutate(across(-Country, ~ round(as.numeric(.x), 2))) %>% 
  mutate(Prom_procjust = round(rowMeans(
    select(., "4.2 right to life", "4.3 due process", "4.6 freedom from arbitrary interference"), na.rm = TRUE)* 100,2)) %>%
  mutate(year = 2018)

# Para 2023 
WJP_23 <- read_xlsx("datos/wjp.xlsx", sheet = 11)

WJP_23pj_extra <- WJP_23 %>% 
  select("Country",,"Mexico","Japan","Brazil","Ecuador") %>% 
  slice(c(24,25,28))

WJP_23pj_extra <- WJP_23pj_extra %>%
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


WJP_procjtotal <- rbind(WJP_13pj_extra, WJP_18pj_extra,WJP_23pj_extra)

## Para criminal Justice

WJP_cj13_extra <- WJP_13 %>% 
  select("Country","Mexico","Japan","Brazil","Ecuador") %>% 
  slice(c(40)) 

WJP_cj13_extra <- WJP_cj13_extra %>% 
  select(-1) %>%  
  pivot_longer(
    cols = everything(),
    names_to = "Country",
    values_to = "Value") %>% 
  rename("Factor 7 civil justice"="Value") %>% 
  mutate(year = 2013, "Factor 7 civil justice" = round(as.numeric(`Factor 7 civil justice`) *100,2))

#2018 

WJP_cj18_extra <- WJP_18 %>% 
  slice(c(2, 43)) %>% 
  select("...66","...55","...17","...33") %>% 
  rename(c("Mexico" = "...66", 
           "Japan" = "...55",
           "Brazil" = "...17", 
           "Ecuador" = "...33")) %>% 
  slice(2) %>% 
  t() %>% 
  as.data.frame()

colnames(WJP_cj18_extra) <- "Factor 7 civil justice"

WJP_cj18_extra$Country <- rownames(WJP_cj18_extra)

rownames(WJP_cj18_extra) <- NULL

WJP_cj18_extra <- WJP_cj18_extra %>% 
  select(Country,"Factor 7 civil justice") %>% 
  mutate(year = 2018, "Factor 7 civil justice" = round(as.numeric(`Factor 7 civil justice`)*100,2))

# Para 2023 

WJP_cj23_extra <- WJP_23 %>% 
  select("Country","Mexico","Japan","Brazil", "Ecuador") %>% 
  slice(c(41))

WJP_cj23_extra <- WJP_cj23_extra %>% 
  select(-1) %>%  
  pivot_longer(
    cols = everything(),
    names_to = "Country",
    values_to = "Value") %>% 
  rename("Factor 7 civil justice"="Value") %>% 
  mutate(year = 2023, "Factor 7 civil justice" = round(as.numeric(`Factor 7 civil justice`)*100,2))

## Base con los tres años
WJP_civiljtotal <- rbind(WJP_cj13_extra, WJP_cj18_extra,WJP_cj23_extra)

# 3): WJP Factor 8 Criminal justice

# Para 2013

WJP_crimj13_extra <- WJP_13 %>% 
  select("Country","Mexico","Japan","Brazil", "Ecuador") %>% 
  slice(c(48)) 

WJP_crimj13_extra <- WJP_crimj13_extra %>% 
  select(-1) %>%  # elimina la columna del factor
  pivot_longer(
    cols = everything(),
    names_to = "Country",
    values_to = "Value") %>% 
  rename("Factor 8 criminal justice"="Value") %>% 
  mutate(year = 2013, "Factor 8 criminal justice" = round(as.numeric(`Factor 8 criminal justice`)*100,2))

# Para 2018

WJP_crimj18_extra <- WJP_18 %>% 
  slice(c(2, 51)) %>% 
  select("...66","...55","...17","...33") %>% 
  rename(c("Mexico" = "...66", 
           "Japan" = "...55",
           "Brazil" = "...17", 
           "Ecuador" = "...33")) %>% 
  slice(2) %>% 
  t() %>% 
  as.data.frame()

colnames(WJP_crimj18_extra) <- "Factor 8 criminal justice"

WJP_crimj18_extra$Country <- rownames(WJP_crimj18_extra)

rownames(WJP_crimj18_extra) <- NULL

WJP_crimj18_extra <- WJP_crimj18_extra %>% 
  select(Country,"Factor 8 criminal justice") %>% 
  mutate(year = 2018, "Factor 8 criminal justice" = round(as.numeric(`Factor 8 criminal justice`)*100,2))

# Para 2023

WJP_crimj23_extra <- WJP_23 %>% 
  select("Country","Mexico","Japan","Brazil", "Ecuador") %>% 
  slice(c(49))

WJP_crimj23_extra <- WJP_crimj23_extra %>% 
  select(-1) %>%  # elimina la columna del factor
  pivot_longer(
    cols = everything(),
    names_to = "Country",
    values_to = "Value") %>% 
  rename("Factor 8 criminal justice"="Value") %>% 
  mutate(year = 2023, "Factor 8 criminal justice" = round(as.numeric(`Factor 8 criminal justice`)*100,2))


WJP_crimjtotal <- rbind(WJP_crimj13_extra, WJP_crimj18_extra,WJP_crimj23_extra)

# ultima parte de la base 
HFI_extraV1 <- HFI %>% 
  filter(Country %in% c("Mexico","Japan","Brazil","Ecuador"))

HFI_extraV1 <- HFI_extraV1 %>% 
  select("Year","ISO", "Country","Bi  Judicial independence","Bviii Police and crime", "Bi Homicide", `Bii Disappearances, Conflicts, and Terrorism`,
         "Bv Legal integrity", "Biv Military interference") %>% 
  filter(Year %in% c(2013,2018,2023)) %>% 
  mutate(across(c("Bi  Judicial independence",
                  "Bviii Police and crime",
                  "Bi Homicide", 
                  `Bii Disappearances, Conflicts, and Terrorism`, ## Acá falta promediar con UNODC
                  "Bv Legal integrity",
                  "Biv Military interference"),
                ~ round(. * 10, 2)))

#### Unir bases para poder hacer promedio de Estado de Derecho 

edo_derecho_extra <- HFI_extraV1 %>%
  left_join(WJP_civiljtotal, by = c("Country", "Year" = "year")) %>%
  left_join(WJP_crimjtotal, by = c("Country", "Year" = "year")) %>%
  left_join(select(WJP_procjtotal,Country,year,Prom_procjust),
            by = c("Country", "Year" = "year"))

edo_derecho_extra <- edo_derecho_extra %>% 
  mutate(`1. Estado de derecho, seg y protección` = round(rowMeans(
    select(.,"Bi  Judicial independence":"Prom_procjust"), na.rm = TRUE),2))


## Heatmap para estado de derecho ####

##Paso antes de heatmap 

edo_derecho_extra <- edo_derecho_extra %>%
  select(Year, Country, `1. Estado de derecho, seg y protección` ) %>%
  mutate(
    Year = as.numeric(as.character(Year)),
    Pais = dplyr::recode(
      Country,
      Mexico = "México",
      Japan = "Japón", 
      Brazil = "Brasil", 
      Ecuador = "Ecuador"),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Japón", "Brasil", "Ecuador"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))

####
plot_mexicoV1 <- ggplot(
  subset(edo_derecho_extra, Pais == "México"),
  aes(
    x = Year,y = Pais,fill = `1. Estado de derecho, seg y protección`)) +
  geom_tile(
    color = "white",linewidth = 1) +
  geom_text(aes(label = round(`1. Estado de derecho, seg y protección`, 1)),
            size = 2.5 * ampl_fact,family = "Helv-Bold") +
  geom_image(
    aes(x = min(Year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  # Escala secuencial en 4 niveles
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "Estado de derecho, seguridad y protección",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

### OTROS  ###
plot_otrosV1 <- ggplot(
  subset(edo_derecho_extra, Pais != "México"),
  aes(x = Year,y = Pais,fill = `1. Estado de derecho, seg y protección`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`1. Estado de derecho, seg y protección`, 1)),
            size = 2.5 * ampl_fact,
            family = "Helv-Bold") +
  geom_tile(data = subset(
    edo_derecho_extra,
    Pais == "Japón"),
    aes(x = min(Year) - 4.3, y = Pais),
    fill = "#F2F2F2",
    color = "black",
    width = 0.65,
    height = 0.15) +
  geom_image(aes(
    x = min(Year) - 4.3,
    y = Pais,
    image = bandera),
    size = 0.07,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "",
    x = NULL,
    y = NULL,
    caption="Fuente: elaboración propia con datos de World Justice Project y Human Freedom Index.") +
  scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -0.33,margin = margin(t = 25)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

## Uniendo plots
plot_finalV1 <- plot_mexicoV1 /
  plot_spacer() /
  plot_otrosV1 +
  plot_layout(
    heights = c(0.9, 0, 2))

ggsave(
  "imagenes/Edo. derecho, seg y prot_extra.png",
  plot = plot_finalV1,
  width = 10,
  height = 8,
  dpi = 300)


#### 6. Libertad como no dominicación #### 

# # Canadá, Guatemala, Filipinas. 

vdem_libnodom_extra <- vdem %>% 
  filter(country_name %in% c("Mexico","Canada","Guatemala","Philippines"))

vdem_libnodom_extra <- vdem_libnodom_extra %>% 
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

WJP_limpow13_extra <- WJP_13 %>% 
  select("Country", "Mexico","Canada","Guatemala","Philippines") %>% 
  slice(c(5,6))


WJP_limpow13_extra <- WJP_limpow13_extra %>%
  column_to_rownames("Country") %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column(var = "Country") %>% 
  rename(
    "Gvt powers limited leg" = `1.2 Government powers are effectively limited by the legislature`, 
    "Gvt powers limited jud" = `1.3 Government powers are effectively limited by the judiciary`) %>% 
  mutate(
    `Gvt powers limited leg` = round(as.numeric(`Gvt powers limited leg`) * 100, 2),
    `Gvt powers limited jud` = round(as.numeric(`Gvt powers limited jud`) * 100, 2),
    year = 2013)

# 2018 

WJP_limpow18_extra <- WJP_18 %>% 
  slice(c(8, 9)) %>% 
  select("...45", "...66","...22","...81") %>% 
  rename(c("Guatemala" = "...45", 
           "Mexico" = "...66", 
           "Canada" = "...22",
           "Philippines" = "...81")) 

WJP_limpow18_extra <- as.data.frame(t(WJP_limpow18_extra))

WJP_limpow18_extra$Country <- rownames(WJP_limpow18_extra)
rownames(WJP_limpow18_extra) <- NULL

colnames(WJP_limpow18_extra) <- c("Gvt powers limited leg", "Gvt powers limited jud", "Country")

WJP_limpow18_extra <- WJP_limpow18_extra[-7, ]

WJP_limpow18_extra <- WJP_limpow18_extra %>% 
  mutate(
    across(-Country, ~ as.numeric(.x)),
    `Gvt powers limited leg` = round(`Gvt powers limited leg` * 100, 2),
    `Gvt powers limited jud` = round(`Gvt powers limited jud` * 100, 2),
    year = 2018)

WJP_limpow18_extra <- WJP_limpow18_extra %>% 
  select(Country, `Gvt powers limited leg`, `Gvt powers limited jud`, year)

# 2023 

WJP_limpow23_extra <- WJP_23 %>% 
  select("Country", "Mexico","Canada","Guatemala","Philippines") %>% 
  slice(c(6,7))

WJP_limpow23_extra <- WJP_limpow23_extra %>%
  column_to_rownames("Country") %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column(var = "Country") %>% 
  rename(
    "Gvt powers limited leg" = `1.1 Government powers are effectively limited by the legislature`, 
    "Gvt powers limited jud" = `1.2 Government powers are effectively limited by the judiciary`) %>% 
  mutate(
    `Gvt powers limited leg` = round(as.numeric(`Gvt powers limited leg`) * 100, 2),
    `Gvt powers limited jud` = round(as.numeric(`Gvt powers limited jud`) * 100, 2),
    year = 2023)

WJP_limpow_total_extra <- rbind(WJP_limpow23_extra,WJP_limpow18_extra,WJP_limpow13_extra)


### Uniendo las dos bases 

nodom_total_extra <- left_join(vdem_libnodom_extra, WJP_limpow_total_extra,
                         by = c("country_name" = "Country", "year"))

##Promedio para obtener la variable tres de la base - Contrapesos judiciales al ejecutivo

# 1)  WJP 1.3 Government powers are effectively limited by the judiciary
# 2  (v2jucomp_osp) compliance judiciary 
# 3) (v2clrspct_osp) rigourous impartial law enforcement

nodom_total_extra<-nodom_total_extra %>% 
  mutate(
    Contrap_jud_ejec = round(
      rowMeans(select(.,`Gvt powers limited jud`, v2jucomp_osp, v2clrspct_osp),na.rm = TRUE),2))

##Quitando las variables del promedio para no generar ruido
nodom_total_extra<-nodom_total_extra %>% 
  select(-c(`Gvt powers limited jud`, v2jucomp_osp, v2clrspct_osp))


### Promedio apra obtener la variable de competencias educativas 

# 1) media de años escolares
undp_extra <- read_xlsx("datos/undp_extra.xlsx")

undp_extra <- undp_extra %>% 
  select(countryIsoCode,year,country,`escala 0-100`)

undp_extra <- undp_extra %>%
  mutate(
    year = as.numeric(year),`escala 0-100` = round(`escala 0-100`, 2)) %>% 
  filter(year %in% c(2013, 2018, 2023))


unesco_extra <- read_csv("datos/future_unesco_extra.csv")

unesco_extra <- unesco_extra %>% 
  filter(year %in% c(2012,2017, 2018, 2022)) %>% 
  mutate(value = round(value, 2), year = as.numeric(year))

# Cambiando los años solo para que coincidan con el resto 2012=2013, 2022=2023, 2017=2018

unesco_extra <- unesco_extra %>%
  mutate(
    year = case_when(
      year == 2012 ~ 2013,
      year == 2022  ~ 2023,
      year== 2017 ~ 2018,
      TRUE ~ year))

### promedio de valores en unesco 

unesco_com_extra <- unesco_extra %>%
  filter(indicatorId %in% c("PREPFUTURE.2.READ", "PREPFUTURE.2.MATH")) %>%
  group_by(geoUnit,year) %>%
  summarise(
    promedio_mate_lec = round(mean(value, na.rm = TRUE),2),
    .groups = "drop")

###Uniendo las dos bases
educ_nodom_extra <- left_join(undp_extra, unesco_com_extra,
                        by = c("countryIsoCode" = "geoUnit", "year"))

#### seleccionando variables y obteniendo promedio final 

## Escala 0-100 (media años escolares)
## Value (promedio de preparación en matematicas y lectura)

educ_nodom_extra <- educ_nodom_extra %>%
  rename(
    ymedia_escolar = `escala 0-100`,
    prep_futuro = promedio_mate_lec)

### Dado que para Filipinas y Guatemala no hay datos de preparación apra el futuro en matematicas y lectura para 2013,su valor para esta variable y año solo considera la media de años en escuela. 

educ_nodom_extra <- educ_nodom_extra %>%
  mutate(ymedia_escolar = as.numeric(ymedia_escolar)) %>% 
  mutate(prep_edu = round(rowMeans(cbind(ymedia_escolar, prep_futuro), na.rm = TRUE),2))

### Uniendo con el resto de no dominación 

nodom_total_extra <- nodom_total_extra %>%
  left_join(
    educ_nodom_extra %>% select(country, year, prep_edu),
    by = c("country_name"="country", "year"))

nodom_total_extra <-nodom_total_extra %>% 
  mutate(
    `6. No dominación` = round(
      rowMeans(select(.,"v2mecenefm_osp":"prep_edu"),na.rm = TRUE),2))

 #### Heatmap para lib como no dominación ####

##Paso antes de heatmap 

nodom_total_extra <- nodom_total_extra %>%
  select(year, country_name, `6. No dominación`) %>%
  mutate(
    year = as.numeric(as.character(year)),
    Pais = dplyr::recode(
      country_name,
      Mexico = "México",
      Philippines = "Filipinas", 
      Canada = "Canadá"),
    Pais = factor(
      Pais,
      levels = rev(c("México", "Canadá", "Guatemala", "Filipinas"))),
    bandera = paste0(ruta_banderas, Pais, ".png"))

####
plot_mexicoV6 <- ggplot(
  subset(nodom_total_extra, Pais == "México"),
  aes(
    x = year,y = Pais,fill = `6. No dominación`)) +
  geom_tile(
    color = "white",linewidth = 1) +
  geom_text(aes(label = round(`6. No dominación`, 1)),
            size = 2.5 * ampl_fact,family = "Helv-Bold") +
  geom_image(
    aes(x = min(year) - 4.3,y = Pais,image = bandera),
    size = 0.16, by = "width") +
  # Escala secuencial en 4 niveles
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "Libertad como no dominación",
    subtitle = "(Países adicionales de referencia)",
    x = NULL,
    y = NULL) +
  scale_x_continuous(
    breaks = c(2013, 2018, 2023),labels = NULL,expand = c(0, 0))+
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(margin = margin(b = 10),family = "Helv-Bold",size = 9 * ampl_fact,hjust = 0.5,lineheight = 0.4),
    plot.subtitle = element_text(family = "Helv-Regular",size = 7 * ampl_fact,hjust = 0.5),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(family = "Helv-Regular",size = 7 * ampl_fact, color = "black",margin = margin(r = 30)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 5,
      r = 15,
      b = 0,
      l = 25))

### OTROS  ###
plot_otrosV6 <- ggplot(
  subset(nodom_total_extra, Pais != "México"),
  aes(x = year,y = Pais,fill = `6. No dominación`)) +
  geom_tile(color = "white",linewidth = 1) +
  geom_text(aes(label = round(`6. No dominación`, 1)),
            size = 2.5 * ampl_fact,
            family = "Helv-Bold") +
  geom_tile(data = subset(
    nodom_total_extra,
    Pais == "Filipinas"),
    aes(x = min(year) - 4.3, y = Pais),
    fill = "#F2F2F2",
    color = "black",
    width = 0.62,
    height = 0.11) +
  geom_image(aes(
    x = min(year) - 4.3,
    y = Pais,
    image = bandera),
    size = 0.07,
    by = "width") +
  scale_fill_stepsn(
    colors = c(
      "#F1F4F9",
      "#C7D2E5", 
      "#6783bb",
      "#324177"),
    breaks = c(25, 50, 75),limits = c(0, 100),show.limits = TRUE) +
  labs(
    title = "",
    x = NULL,
    y = NULL,
    caption="Fuente: elaboración propia con datos de Varieties of Democracy (V-Dem), World Justice Project, UNESCO y UNDP.") +
  scale_x_continuous(breaks = c(2013, 2018, 2023),labels = c("2013", "2018", "2023"), expand = c(0, 0.08)) +
  coord_cartesian(xlim = c(2008, 2025.2),clip = "off")+
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(family = "Helv-Regular",size = 7 * ampl_fact,angle = 0,hjust = 0.5, color = "black"),
    axis.text.y = element_text(family = "Helv-Regular", size = 7 * ampl_fact,hjust = 0.5,color = "black",margin = margin(r = 30)),
    axis.title.x = element_text(family = "Helv-Bold", size = 8 * ampl_fact ),
    axis.title.y = element_text(family = "Helv-Bold",size = 8 * ampl_fact,lineheight = 0.4),
    plot.caption = element_text(family = "Helv-Regular",size = 6 * ampl_fact,hjust = -2.2,margin = margin(t = 25)),
    legend.position = "none",
    panel.border = element_blank(),
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 10,
      l = 25))

## Uniendo plots
plot_finalV6 <- plot_mexicoV6 /
  plot_spacer() /
  plot_otrosV6 +
  plot_layout(
    heights = c(0.9, 0, 2))

ggsave(
  "imagenes/No dominación_extra.png",
  plot = plot_finalV6,
  width = 10,
  height = 8,
  dpi = 300)
