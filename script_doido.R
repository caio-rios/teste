library(tidyverse)
library(readxl)
library(lubridate)

setwd("C:\\Users\\kibca\\Desktop\\OPA\\prova")

a <- readRDS("banco 1.RDS") |> 
  left_join(read_xlsx("banco 2.xlsx"))

theme_set(theme_bw())

grafico_barras <- function(banco, var1, var2){
  agregado <- banco |> group_by_at(var1) |> 
    summarise_at(var2, ~ mean(.x, na.rm = T))
  
  colnames(agregado) <- c("grupo", "media")
  
  ggplot(agregado, aes(x = reorder(grupo, media), y = media)) +
    geom_point(size = 4) +
    geom_segment(aes(xend = grupo,
                     y = 0,
                     yend = media)) +
    coord_flip() +
    geom_text(aes(label = round(media, 2)), size = 3, hjust = -.5) +
    scale_y_continuous(expand = expansion(mult = c(.1, .2))) +
    labs(y = var2)
}


grafico_barras(a, "pais", "democracy_better")


sapply(X = colnames(a)[5:13], FUN = grafico_barras, banco = a, var1 = "pais")


dias <- function(nascimento){
  quantidade <-  difftime(Sys.Date(), nascimento, units = "secs")
  quantidade <- as.numeric(quantidade)
  paste0("Você já viveu ", round(quantidade), " dias! Parabéns")
}

dias(as.Date("1995/03/10"))


temperatura <- function(celsius){
  farenheit = (celsius*1.8) + 32
  kelvin = celsius + 273.15
  paste0("Essa temperatura equivale a ", farenheit, "F ou ", kelvin, "K")
}

temperatura(24)


faltas <- function(banco, nome){
  situacao <- banco |> filter(Nomes == nome) |> filter(Presenca == 0)
  paste0("Você possui ", nrow(situacao), " faltas!")
}


faltas(presenca1, "THALES FERREIRA KUNZLER")


sapply(X = Nomes, faltas, banco = presenca1)

setwd("C:\\Users\\kibca\\Desktop\\Aulas-20261204T160958Z-1-001\\Aulas\\teste")

opa <- lapply(list.files(), readRDS)
list2env(opa, envir = .GlobalEnv)
names(opa) <- c(list.files())



#####################

if(require(ggcorrplot) == F) install.packages("ggcorrplot"); require(ggcorrplot)
if(require(FactoMineR) == F) install.packages("FactoMineR"); require(FactoMineR)
if(require(factoextra) == F) install.packages("factoextra"); require(factoextra)

library(corrr)
library(ggcorrplot)
library(FactoMineR)
library(factoextra)

protein_data <- read.csv("https://raw.githubusercontent.com/jgscott/STA380/master/data/protein.csv")

glimpse(protein_data)

protein_data <- protein_data |> mutate_if(is.numeric, scale)
head(protein_data)

protein_data <- protein_data |> column_to_rownames(var = "Country")
head(protein_data)

correlacao <- cor(protein_data)
ggcorrplot(correlacao)


modelo <- prcomp(protein_data)
summary(modelo)

fviz_eig(modelo, addlabels = T)

fviz_pca_var(modelo)

a <- modelo$rotation[,1:2] |> as.data.frame() |> rownames_to_column(var = "var")

theme_set(theme_bw() + theme(panel.grid = element_blank()))

ggplot(a, aes(x = PC1, y = PC2)) +
  geom_point() +
  ggrepel::geom_text_repel(aes(label = var)) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 0)

distancias <- dist(modelo$rotation[,1:2])
ward <- hclust(distancias, method = "ward.D2")
plot(ward)

clusters <- kmeans(modelo$rotation[,1:2], 3)
clusters <- clusters$cluster

a <- a |> mutate(cluster = as.character(clusters))

ggplot(a, aes(x = PC1, y = PC2)) +
  geom_point(aes(color = cluster)) +
  ggrepel::geom_text_repel(aes(label = var, color = cluster)) +
  geom_hline(yintercept = 0, lty = "dashed") +
  geom_vline(xintercept = 0, lty = "dashed")


b <- a |> group_by(cluster) |> summarise(pc1_c = mean(PC1),
                                    pc2_c = mean(PC2))

ggplot(a, aes(x = PC1, y = PC2)) +
  geom_point(aes(color = cluster)) +
  geom_point(aes(x = pc1_c, y = pc2_c), 
             shape = 1, size = 60,
             data = b |> filter(cluster == "1")) +
  ggrepel::geom_text_repel(aes(label = var, color = cluster)) +
  geom_hline(yintercept = 0, lty = "dashed") +
  geom_vline(xintercept = 0, lty = "dashed")


fviz_nbclust(modelo$rotation[,1:2], FUNcluster = kmeans, method = "wss", k.max = 8)

# MDS

protein_data

d <- dist(protein_data)
fit <- cmdscale(d)
fit_df <- fit |> as.data.frame() |> rownames_to_column(var = "pais")

ggplot(fit_df, aes(x = V1, y = V2)) +
  geom_point() +
  geom_text_repel(aes(label = pais))

distancias <- dist(fit)
ward <- hclust(distancias, method = "ward.D2")
plot(ward)

fviz_nbclust(fit, FUNcluster = kmeans, method = "wss", k.max = 10)
clusters <- kmeans(fit, centers = 4)
clusters <- clusters$cluster

fit_df <- fit_df |> mutate(cluster = as.character(clusters))

ggplot(fit_df, aes(x = V1, y = V2)) +
  geom_point(aes(color = as.character(clusters))) +
  geom_text_repel(aes(label = pais, color = as.character(clusters)))

library(vegan)
d <- dist(protein_data)
fit <- metaMDS(d)
fit_df <- fit$points |> as.data.frame() |> rownames_to_column(var = "pais")

ggplot(fit_df, aes(x = MDS1, y = MDS2)) +
  geom_point() +
  geom_text_repel(aes(label = pais))


setwd("C:/Users/kibca/Desktop/OPA")

a <- read_xlsx("consulta_cand_2022_RS.xlsx")
glimpse(a)
a <- a |> filter(DS_COR_RACA != "AMARELA" & DS_COR_RACA != "NÃO INFORMADO" & DS_COR_RACA != "INDÍGENA")

a <- a |> group_by(SG_PARTIDO, DS_COR_RACA) |> 
  summarise(n = n())

a <- a |> spread(DS_COR_RACA, n)
a <- a |> column_to_rownames(var = "SG_PARTIDO")
a[is.na(a)] <- 0

chisq <- chisq.test(a)
chisq

res.ca <- CA(a)
res.ca

get_eigenvalue(res.ca)

fviz_eig(res.ca, addlabels = TRUE)
fviz_ca_biplot(res.ca, repel = TRUE)


a <- read_xlsx("consulta_cand_2022_RS.xlsx")
glimpse(a)
a <- a |> filter(DS_COR_RACA != "AMARELA" & DS_COR_RACA != "NÃO INFORMADO" & DS_COR_RACA != "INDÍGENA")
a <- a |> select(DS_GENERO, SG_PARTIDO, DS_COR_RACA)

res.mca <- MCA(a, graph = F)

get_eigenvalue(res.mca)

fviz_mca_var(res.mca,
                repel = TRUE)

df <- as.data.frame(res.mca$var$coord) |> rownames_to_column(var = "variavel") |> 
  mutate(tipo = case_when(
    variavel %in% c("FEMININO", "MASCULINO") ~ "sexo",
    variavel %in% c("BRANCA", "PARDA", "PRETA") ~ "cor",
    .default = "partido"
  ))

ggplot(df, aes(x = `Dim 1`, y = `Dim 2`)) +
  geom_point(aes(color = tipo), size = .5) +
  geom_text_repel(aes(label = variavel, color = tipo), size = 2)


# AF

setwd("C:\\Users\\kibca\\Desktop\\OPA\\prova")

a <- readRDS("banco da prova.RDS")

a <- a |> select(pais, satis_life:nondemocracy) |>
  drop_na()
  
if(require(psych) == F) install.packages("psych"); require(psych)

KMO(a)

cortest.bartlett(a)

ev <- eigen(cor(a)) # get eigenvalues
ev$values


fit <- fa(a, nfactors=3, rotation="oblimin")
print(fit)


loads <- fit$loadings

fa.diagram(loads)

fit$loadings
fit$scores

saveRDS(a, "banco da prova.RDS")


b <- fit$scores
b <- b |> as.data.frame() |> mutate(pais = a$pais)

b <- b |> group_by(pais) |> summarise(confianca = mean(MR1),
                                      situacional = mean(MR3),
                                      democracia = mean(MR2))

b <- b |> column_to_rownames(var = "pais")

d <- dist(b)
d

if(require(vegan) == F) install.packages("vegan"); require(vegan)
if(require(ggrepel) == F) install.packages("ggrepel"); require(ggrepel)

modelo <- metaMDS(d)

a <- modelo$points
a <- a |> as.data.frame() |> rownames_to_column(var = "pais")

ggplot(a, aes(x = MDS1, y = MDS2)) +
  geom_point() +
  geom_text_repel(aes(label = pais))

fviz_nbclust(a[,2:3], FUNcluster = kmeans, k.max = 10)

c