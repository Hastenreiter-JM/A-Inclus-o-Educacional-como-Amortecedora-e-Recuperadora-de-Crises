#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Junção das Bases de Mercado de Trabalho (2007 a 2024)
# Entradas (pasta Bases): "Base Mercado de Trabalho 2007-2024.RData" e
# "Base Desemprego e Rendas 2007-2024.RData" (scripts 1), IIE e projeção
# populacional do IBGE.
# Saída: "Bases Finais/Base Final de Mercado de Trabalho Longitudinal 2.xlsx".
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Set Up -----------------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -

library(dplyr)
library(readxl)
library(tidyr)

setwd("D:/Natura IIE/RPosit/Bases")
pasta_final <- "D:/Natura IIE/RPosit/Bases Finais"

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Leitura e das bases ----------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -


## Mercado de trabalho ---------------------------------------------------------
load("Base Mercado de Trabalho 2007-2024.RData")

## Desemprego e rendas (script "1. Leitura do Desemprego e das Rendas") ---------
# TabelaDesemprego (só Brasil, por idade e geral), TabelaRendaGeral e
# TabelaRazaoRenda.
load("Base Desemprego e Rendas 2007-2024.RData")

## IIE -------------------------------------------------------------------------

iie <- readxl::read_excel("IIE 2013-2023.xlsx") %>%
  transmute(UF = trimws(UF), Coorte = as.numeric(ANO), IIE)

## População, razão de sexo e índice de envelhecimento -------------------------
pop <- read_excel("projecoes_2024_tab1_idade_simples.xlsx")

pop2 <- pop %>% 
  pivot_longer(cols = starts_with("20"),
               names_to = 'ANO',
               values_to = "POP") %>%
  pivot_wider(names_from = "SEXO", values_from = "POP") %>%
  mutate(LOCAL = trimws(LOCAL),
         ANO   = as.numeric(ANO),
         IDADE = as.numeric(IDADE),
         RS    = 100 * Homens / Mulheres)


IE <- pop2 %>% 
  mutate(GRUPO = case_when(IDADE < 15 ~ "Criança",
                           IDADE > 64 ~ "Idoso",
                           .default = "Adulto")) %>%
  summarise(POP = sum(Ambos), .by = c(LOCAL,ANO,GRUPO)) %>%
  pivot_wider(names_from = "GRUPO",values_from = "POP") %>%
  transmute(UF = LOCAL, years = ANO, IE = 100 * Idoso / Criança)

POP <- pop2 %>%
  select(UF = LOCAL, years = ANO, ages = IDADE, Homem = Homens,
         Mulher = Mulheres, Total = Ambos, RS) %>%
  pivot_longer(c(Homem, Mulher, Total), names_to = "Sexo", values_to = "POP")


## Indicadores do mercado de trabalho -------------------------------------------

prepara <- function(tab, var) {
  as.data.frame(tab) %>%
    transmute(Nivel, UF = trimws(Local), years = as.numeric(Ano),
              ages = as.numeric(Age), Sexo, "{var}" := .data[[var]])
}

# RazaoRenda: renda média dos jovens / renda média geral do local
indicadores <- c("NemNem", "Ingressos", "Concluintes", "CLT", "Renda", "Razao",
                 "RazaoRenda")

Mercado <- Reduce(function(a, b) full_join(a, b, by = c("Nivel","UF","years","ages","Sexo")),
                  list(prepara(TabelaNemNem,      "NemNem"),
                       prepara(TabelaIngressos,   "Ingressos"),
                       prepara(TabelaConcluintes, "Concluintes"),
                       prepara(TabelaCLT,         "CLT"),
                       prepara(TabelaRenda,       "Renda"),
                       prepara(TabelaRR,          "Razao"),
                       prepara(TabelaRazaoRenda,  "RazaoRenda")))
# Razão de renda vira Inf quando o percentil 40 da renda é zero (amostras
# pequenas por UF, idade e sexo). Esses casos ficam como NA.
Mercado <- Mercado %>%
  mutate(across(all_of(indicadores), ~ ifelse(is.finite(.x), .x, NA_real_)))


## Ensino Médio ----------------------------------------------------------------
EM <- prepara(TabelaEM, "EM") %>% select(UF, years, Sexo, EM)

## Renda média geral do local (todas as idades do domínio juntas) --------------
# RendaGeral: pessoas com 14 anos ou mais e com renda
RendaGeral <- prepara(TabelaRendaGeral, "RendaGeral") %>% select(UF, years, Sexo, RendaGeral)

## Taxa de desemprego do Brasil (contexto nacional) ----------------------------
# Só existe para o Brasil, então entra igual em todas as linhas do mesmo ano,
# sexo (e idade):
# DesempregoBR:      taxa de desemprego geral (14 anos ou mais)
# DesempregoIdadeBR: taxa de desemprego na mesma idade
desemp <- prepara(TabelaDesemprego, "Desemprego")
DesempregoBR <- desemp %>% filter(is.na(ages)) %>%
  select(years, Sexo, DesempregoBR = Desemprego)
DesempregoIdadeBR <- desemp %>% filter(!is.na(ages)) %>%
  select(years, ages, Sexo, DesempregoIdadeBR = Desemprego)
rm(desemp)

# Confere se não há linhas duplicadas nas chaves
stopifnot(!anyDuplicated(Mercado[c("UF","years","ages","Sexo")]),
          !anyDuplicated(EM[c("UF","years","Sexo")]),
          !anyDuplicated(RendaGeral[c("UF","years","Sexo")]),
          !anyDuplicated(DesempregoBR[c("years","Sexo")]),
          !anyDuplicated(DesempregoIdadeBR[c("years","ages","Sexo")]))



#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Base final -------------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -

Base <- Mercado %>%
  filter(if_any(all_of(indicadores), ~ !is.na(.x))) %>%
  mutate(Coorte = years - ages + 18) %>%
  left_join(iie, by = c("UF", "Coorte")) %>%
  left_join(IE,  by = c("UF", "years")) %>%
  left_join(POP, by = c("UF", "years", "ages", "Sexo")) %>%
  left_join(EM,  by = c("UF", "years", "Sexo")) %>%
  left_join(RendaGeral,        by = c("UF", "years", "Sexo")) %>%
  left_join(DesempregoBR,      by = c("years", "Sexo")) %>%
  left_join(DesempregoIdadeBR, by = c("years", "ages", "Sexo")) %>%
  arrange(factor(Nivel, levels = c("Brasil", "Região", "UF")), UF, years, ages,
          factor(Sexo, levels = c("Total", "Homem", "Mulher"))) %>%
  # Só as colunas lidas pelo dashboard (Script v4). O nível e a coorte servem
  # só para a junção e a ordem das linhas; região e período da pandemia são
  # criados no próprio dashboard.
  select(UF, years, ages, Sexo, all_of(indicadores), IIE, IE, POP, RS, EM,
         RendaGeral, DesempregoBR, DesempregoIdadeBR)

# Conferências ------------------------------------------------------------------
# Locais sem população/IE: geralmente diferença de grafia entre as bases
sem_pop <- setdiff(unique(Base$UF), unique(POP$UF))
if (length(sem_pop)) warning("Locais sem projeção populacional: ", paste(sem_pop, collapse = ", "))


# Locais sem nenhum IIE (o arquivo do IIE pode não ter Brasil e regiões)
sem_iie <- Base %>% summarise(tem = any(!is.na(IIE)), .by = UF) %>% filter(!tem) %>% pull(UF)
if (length(sem_iie)) message("Locais sem IIE: ", paste(sem_iie, collapse = ", "))
# Brasil e regiões -> correto

# Salvando ----------------------------------------------------------------------
writexl::write_xlsx(Base,
                    file.path(pasta_final, "Base Final de Mercado de Trabalho Longitudinal 2.xlsx"))
