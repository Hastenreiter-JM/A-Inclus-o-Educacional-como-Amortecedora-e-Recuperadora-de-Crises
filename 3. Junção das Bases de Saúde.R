#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Junção das Bases de Saúde
#  - Base de saúde longitudinal (2007 a 2024), usada no dashboard
#  - Inclui a estrutura de saúde por UF e ano (CNES/TABNET, agosto de cada
#    ano): leitos de internação e recursos humanos (médicos)
# Entradas (pasta Bases): IIE, projeção populacional do IBGE, "Base Mercado de
# Trabalho 2007-2024.RData" (proporção com ensino médio), "Bases das Medidas
# Vitais Longitudinal.RData" (script 2) e os arquivos do CNES.
# Saída: "Bases Finais/Base Final de Saude Longitudinal.xlsx".
# A base de mercado de trabalho é montada em
# "3. Junção das Bases Mercado de Trabalho".
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Set Up -----------------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

library(dplyr)
library(readxl)
library(tidyr)

setwd("D:/Natura IIE/RPosit/Bases")
pasta_final <- "D:/Natura IIE/RPosit/Bases Finais"

Regioes <- list(Norte = c("Acre","Amapá","Amazonas","Pará",
                          "Rondônia","Roraima","Tocantins"),
                Nordeste = c("Alagoas","Bahia","Ceará","Maranhão","Paraíba",
                             "Pernambuco","Piauí","Rio Grande do Norte","Sergipe"),
                `Centro-Oeste` = c("Distrito Federal","Goiás","Mato Grosso",
                                   "Mato Grosso do Sul"),
                Sudeste = c("Espírito Santo","Minas Gerais",
                            "Rio de Janeiro","São Paulo"),
                Sul = c("Paraná","Rio Grande do Sul","Santa Catarina"))

ufs       <- unlist(Regioes, use.names = FALSE)
locais    <- c("Brasil", names(Regioes), ufs)
nivel     <- setNames(c("Brasil", rep("Região", 5), rep("UF", 27)), locais)

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Leitura das bases auxiliares -------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

## IIE (por UF e coorte: ano em que a geração completou 18 anos) ---------------
iie <- read_excel("IIE 2013-2023.xlsx") %>%
  transmute(UF = trimws(UF), Coorte = as.numeric(ANO), IIE)

## População, razão de sexo e índice de envelhecimento -------------------------
pop <- read_excel("projecoes_2024_tab1_idade_simples.xlsx") %>%
  pivot_longer(cols = starts_with("20"), names_to = "ANO", values_to = "POP") %>%
  mutate(LOCAL = trimws(LOCAL), ANO = as.numeric(ANO), IDADE = as.numeric(IDADE)) %>%
  pivot_wider(names_from = SEXO, values_from = POP) %>%
  mutate(RS = 100 * Homens / Mulheres)

IE <- pop %>%
  mutate(GRUPO = case_when(IDADE < 15 ~ "Criança",
                           IDADE > 64 ~ "Idoso",
                           .default = "Adulto")) %>%
  summarise(POP = sum(Ambos), .by = c(LOCAL, ANO, GRUPO)) %>%
  pivot_wider(names_from = GRUPO, values_from = POP) %>%
  transmute(UF = LOCAL, years = ANO, IE = 100 * Idoso / Criança)

# População total (homens e mulheres) e razão de sexo, por local, ano e idade
POP <- pop %>%
  select(UF = LOCAL, years = ANO, ages = IDADE, POP = Ambos, RS)

## Proporção de pessoas de 18 anos ou mais com Ensino Médio completo -----------
# Vem da base de mercado de trabalho (PNAD 2007-2011 e PNADC 2012-2024); só o
# total de homens e mulheres, uma linha por local e ano
mt <- new.env()
load("Base Mercado de Trabalho 2007-2024.RData", envir = mt)
EM <- as.data.frame(mt$TabelaEM) %>%
  filter(Sexo == "Total") %>%
  transmute(UF = trimws(Local), years = as.numeric(Ano), EM)
rm(mt)

## Indicadores de saúde (2. Estimação dos Indicadores de Saúde) ---------------
# Base_nat, Base_mort: 2007-2024
load("Bases das Medidas Vitais Longitudinal.RData")

## Estrutura de saúde (CNES, via TABNET; competência de agosto de cada ano) ----
# Leitos: quantidade existente de leitos de internação
# Medicos: médicos ginecologistas obstetras, da estratégia de Saúde da Família
#          e de família e comunidade (recursos humanos, CBO 2002)
# Os arquivos têm uma linha por região (com o prefixo "Região") e por UF (com o
# prefixo ".."), uma coluna por ano ("2007/Ago", ...) e a linha "Total" (Brasil).
# Lê uma tabela do TABNET/CNES (local nas linhas, "ano/Ago" nas colunas)
ler_cnes <- function(arquivo, nome) {
  linhas <- readLines(arquivo, encoding = "latin1", warn = FALSE)
  linhas <- iconv(linhas, from = "latin1", to = "UTF-8")
  ini <- grep('^"Regi[^/]*/Unidade', linhas)[1]
  fim <- grep('^"Total"', linhas)[1]
  tab <- read.table(text = linhas[ini:fim], sep = ";", header = TRUE, quote = "\"",
                    check.names = FALSE, na.strings = c("-", "..."), encoding = "UTF-8",
                    colClasses = "character")
  names(tab)[1] <- "UF"
  tab %>%
    mutate(UF = trimws(sub("^\\.\\.\\s*", "", UF)),
           UF = sub("^Regi\\S*\\s+", "", UF),
           UF = ifelse(UF == "Total", "Brasil", UF)) %>%
    pivot_longer(-UF, names_to = "years", values_to = nome) %>%
    mutate(years = as.numeric(substr(years, 1, 4)),
           "{nome}" := as.numeric(gsub("\\.", "", .data[[nome]])))
}

CNES <- full_join(ler_cnes("Leitos de internação.csv", "Leitos"),
                  ler_cnes("Recursos humanos.csv",      "Medicos"),
                  by = c("UF", "years"))

# População total do local (todas as idades), usada nos modelos para dividir
# os leitos pelo tamanho populacional (leitos por mil habitantes)
POP_UF <- pop %>%
  summarise(POP_UF = sum(Ambos), .by = c(LOCAL, ANO)) %>%
  transmute(UF = LOCAL, years = ANO, POP_UF)

CNES <- CNES %>% left_join(POP_UF, by = c("UF", "years"))

sem_cnes <- setdiff(locais, unique(CNES$UF))
if (length(sem_cnes)) warning("Locais sem dados do CNES: ", paste(sem_cnes, collapse = ", "))

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Funções auxiliares -----------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

# Acrescenta nível, coorte, IIE, IE e população. O nível e a coorte só são
# usados aqui (filtro do IIE e ordem das linhas) e não vão para a base final.
covariaveis <- function(df) {
  df %>%
    mutate(Nivel  = unname(nivel[UF]),
           Coorte = years - ages + 18) %>%
    left_join(POP,      by = c("UF", "years", "ages")) %>%
    left_join(IE,       by = c("UF", "years")) %>%
    left_join(iie,      by = c("UF", "Coorte"))
}

# UFs: mantém só as linhas com IIE (como antes).
# Regiões e Brasil: não têm IIE; mantêm as coortes que existem no IIE.
filtra_iie <- function(df) {
  df %>% filter((Nivel == "UF" & !is.na(IIE)) |
                  (Nivel != "UF" & Coorte %in% unique(iie$Coorte)))
}

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Base de Saúde Longitudinal (2007 a 2024) -------------------------------------
# PG_18a19, PG_PN, PG_PESO, TEM, TMM, TMI
# Só as colunas lidas pelo dashboard (Script v4). Região e período da pandemia
# são criados no próprio dashboard.
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

ind_long <- c("PG_18a19", "PG_PN", "PG_PESO", "TEM", "TMM", "TMI")

Base_saude <- expand_grid(UF = locais, years = 2007:2024, ages = 18:25) %>%
  left_join(Base_nat,  by = c("UF", "years", "ages")) %>%
  left_join(Base_mort, by = c("UF", "years", "ages")) %>%
  filter(if_any(all_of(ind_long), ~ !is.na(.x))) %>%
  covariaveis() %>%
  left_join(EM,   by = c("UF", "years")) %>%
  left_join(CNES, by = c("UF", "years")) %>%
  filtra_iie() %>%
  arrange(factor(Nivel, levels = c("Brasil", "Região", "UF")), UF, years, ages) %>%
  select(UF, years, ages, EM, POP, RS, IE, IIE, Leitos, Medicos, POP_UF,
         all_of(ind_long))

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Conferências -----------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

stopifnot(!anyDuplicated(Base_saude[c("UF", "years", "ages")]))

# Locais sem população: diferença de grafia entre as bases
sem_pop <- setdiff(locais, unique(POP$UF))
if (length(sem_pop)) warning("Locais sem projeção populacional: ", paste(sem_pop, collapse = ", "))

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Salvando ---------------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

writexl::write_xlsx(Base_saude,
                    file.path(pasta_final, "Base Final de Saude Longitudinal.xlsx"))
