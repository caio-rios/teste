if(require(here) == F) install.packages("here"); require(here)
if(require(tidyverse) == F) install.packages("tidyverse"); require(tidyverse)
if(require(readxl) == F) install.packages("readxl"); require(readxl)
if(require(ggrepel) == F) install.packages("ggrepel"); require(ggrepel)
if(require(GGally) == F) install.packages("GGally"); require(GGally)
if(require(sjPlot) == F) install.packages("sjPlot"); require(sjPlot)


setwd(here("dados"))

vdem <- readRDS("vdem_data.RDS")
glimpse(vdem)

cand1 <- read_xlsx("consulta_cand_1998_RS.xlsx")
cand2 <- read_xlsx("consulta_cand_2010_RS.xlsx")
cand3 <- read_xlsx("consulta_cand_2022_RS.xlsx")

theme_set(theme_bw())

# histograma

ggplot(cand2, aes(x = NR_IDADE_DATA_POSSE)) +
  geom_histogram(fill = "pink",
                 color = "black",
                 breaks = seq(18, 90, 5)) +
  scale_x_continuous(breaks = seq(18, 90, 5)) +
  labs(x = "Idade", y = "Contagem") +
  facet_wrap(~DS_GENERO, scale = "free")

# grafico de barras

cand_fem <- cand2 |> 
  filter(DS_GENERO == "FEMININO") |> 
  group_by(SG_PARTIDO) |> 
  summarise(quantidade = n())
cand_fem

ggplot(cand_fem, aes(x = reorder(SG_PARTIDO, quantidade), 
                     y = quantidade)) +
  geom_col(width = 0.6,
           fill = "pink") +
  coord_flip() +
  labs(x = "Partido") +
  geom_text(aes(label = quantidade),
            size = 3)

# scatter plot

vdem_2010 <- vdem |> filter(year == 2010) |> 
  mutate(e_regionpol_6C = as.character(e_regionpol_6C))

ggplot(vdem_2010, aes(x = v2x_gender,
                 y = v2x_polyarchy)) +
  geom_point(aes(color = e_regionpol_6C)) +
  geom_text_repel(aes(label = country_name),
                  size = 2)
# grafico de linha

vdem_brasil <- vdem |> filter(country_name == "Brazil") |> 
  filter(year >= 2000)

ggplot(vdem_brasil, aes(x = year, y = v2x_polyarchy)) +
  geom_line() +
  scale_x_continuous(breaks = seq(2000, 2025, 1)) +
  theme(axis.text.x = element_text(angle = 90))

modelo1 <- lm(v2x_polyarchy ~ v2x_gender + log(e_gdppc),
             data = vdem_2010)
modelo2 <- lm(v2x_polyarchy ~ v2x_gender + log(e_gdppc) + v2x_libdem,
              data = vdem_2010)

summary(modelo)

plot_models(modelo1, modelo2) +
  geom_hline(yintercept = 0)
