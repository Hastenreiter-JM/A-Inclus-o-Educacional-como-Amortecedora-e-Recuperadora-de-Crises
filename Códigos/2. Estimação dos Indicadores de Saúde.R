#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Estimação dos indicadores de saúde (natalidade e mortalidade)
# Entrada: "Dados brutos Nascimentos / Óbitos / Óbitos Infantis 2007-2024"
# (script "1. Leitura dos Dados Vitais") e a projeção populacional do IBGE.
# Saída: "Bases das Medidas Vitais Longitudinal.RData" (Base_nat e Base_mort),
# usada em "3. Junção das Bases de Saúde".
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Set up -----------------------------------------------------------------------
pacotes  <- c("dplyr", "tidyr", "purrr", "stringr", "readxl")
faltando <- setdiff(pacotes, rownames(installed.packages()))
if (length(faltando) > 0) install.packages(faltando)
invisible(lapply(pacotes, library, character.only = TRUE))

setwd("D:/Natura IIE/RPosit/Bases")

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
regiao_uf <- setNames(rep(names(Regioes), lengths(Regioes)), ufs)
locais    <- c("Brasil", names(Regioes), ufs)
nivel     <- setNames(c("Brasil", rep("Região", 5), rep("UF", 27)), locais)

anos <- 2007:2024

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Funções auxiliares -----------------------------------------------------------

# Lê e empilha todos os arquivos que casam com o padrão.
# Os padrões usam "." no lugar de "Ó" para não depender da codificação do
# Windows, e exigem o ano logo após o nome.
le_arquivos <- function(padrao) {
  arqs <- list.files(pattern = padrao)
  if (length(arqs) == 0) stop("Nenhum arquivo encontrado para: ", padrao)
  message(length(arqs), " arquivos: ", paste(range(str_extract(arqs, "[0-9]{4}")), collapse = " a "))
  map_dfr(arqs, ~ get(load(.x)))
}

# Soma as UFs para formar as regiões e o Brasil (só para bases que vêm só com UF)
soma_regioes_brasil <- function(df, col = "munResUf", por) {
  uf  <- df %>% filter(.data[[col]] %in% ufs)
  reg <- uf %>% mutate("{col}" := unname(regiao_uf[.data[[col]]]))
  br  <- uf %>% mutate("{col}" := "Brasil")
  bind_rows(uf, reg, br) %>%
    summarise(one = sum(one), .by = all_of(c(col, por)))
}

# Proporção = numerador / denominador, com 0 quando há denominador e nenhum caso
proporcao <- function(num, den) ifelse(den > 0, coalesce(num, 0) / den, NA_real_)

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Leitura das bases ------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

## Nascimentos (SINASC) ---------------------------------------------------------
# Já vem agregado por NIVEL, local de residência (UFs, regiões e Brasil),
# idade da mãe, pré-natal (7 = 7 ou mais consultas, 0 = menos) e
# baixo peso (DESNUTRICAO: "Sim" = menos de 2,5kg). Nascimentos com pré-natal
# ou peso ignorado não entram nos arquivos.
Births <- le_arquivos("^Dados brutos Nascimentos [0-9]{4}\\.RData$") %>%
  filter(munResUf %in% locais, ANO %in% anos) %>%
  select(munResUf, ANO, IDADEMAE, PRENATAL, DESNUTRICAO, one)

# Nascidos vivos por local, ano e idade da mãe (denominador de TMM e TMI)
Nasc_idade <- Births %>%
  summarise(Nasc = sum(one), .by = c(munResUf, ANO, IDADEMAE))

# Nascidos vivos por local e ano (todas as idades)
Nasc_total <- Births %>%
  summarise(Todos = sum(one), .by = c(munResUf, ANO))

## Óbitos (SIM) -----------------------------------------------------------------
# Já vem agregado por NIVEL, local, sexo, idade (18 a 25) e óbito materno.
Obitos <- le_arquivos("^Dados brutos .bitos [0-9]{4}\\.RData$") %>%
  filter(munResUf %in% locais, ANO %in% anos) %>%
  mutate(Sexo = case_when(SEXO == "Masculino" ~ "Homem",
                          SEXO == "Feminino"  ~ "Mulher",
                          .default = NA_character_)) %>%
  select(munResUf, ANO, Sexo, IDADE, MATERNO, one)

## Óbitos infantis (SIM) --------------------------------------------------------
# Ainda no formato antigo: só UFs e colunas "addNA(...)". Renomeia e soma
# as UFs para obter regiões e Brasil.
ObitosI <- le_arquivos("^Dados brutos .bitos Infantis [0-9]{4}\\.RData$") %>%
  setNames(c("munResUf", "IDADEMAE", "one", "ANO")) %>%
  mutate(munResUf = as.character(munResUf),
         IDADEMAE = as.numeric(as.character(IDADEMAE))) %>%
  filter(!is.na(munResUf), !is.na(IDADEMAE), ANO %in% anos) %>%
  soma_regioes_brasil(por = c("ANO", "IDADEMAE"))

## População (projeção IBGE 2024, já tem UFs, regiões e Brasil) -----------------
pop <- read_excel("projecoes_2024_tab1_idade_simples.xlsx")

# População total (homens e mulheres), denominador da TEM
pop2 <- pop %>%
  pivot_longer(cols = starts_with("20"), names_to = "ANO", values_to = "POP") %>%
  mutate(LOCAL = trimws(LOCAL), ANO = as.numeric(ANO), IDADE = as.numeric(IDADE)) %>%
  filter(SEXO == "Ambos", LOCAL %in% locais, ANO %in% anos) %>%
  select(munResUf = LOCAL, ANO, IDADE, POP)

stopifnot("Algum local não foi encontrado na projeção populacional" =
            all(locais %in% pop2$munResUf))


#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Indicadores de natalidade ----------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

## Percentual de partos de mães com 18 e 19 anos --------------------------------
# Numerador: nascidos vivos de mães com a idade a
# Denominador: total de nascidos vivos do local e ano (todas as idades)
Partos_idade <- Nasc_idade %>%
  left_join(Nasc_total, by = c("munResUf", "ANO")) %>%
  mutate(Share = Nasc / Todos)

PG_18a19 <- Partos_idade %>% filter(IDADEMAE %in% 18:19) %>%
  select(munResUf, ANO, IDADEMAE, PG_18a19 = Share)

## Percentual de gestantes com 7 ou mais consultas de pré-natal -----------------
# Numerador: nascidos vivos de mães com a idade a com 7+ consultas
# Denominador: nascidos vivos de mães com a idade a
# (Nos scripts anteriores o denominador era o total das idades 19 a 21 juntas,
# o que dava a participação da idade e não o percentual de pré-natal adequado.)
pre_natal <- function(idades) {
  Births %>%
    filter(IDADEMAE %in% idades) %>%
    summarise(Num = sum(one[PRENATAL == 7]), Den = sum(one),
              .by = c(munResUf, ANO, IDADEMAE)) %>%
    transmute(munResUf, ANO, IDADEMAE, PG_PN = proporcao(Num, Den))
}

## Percentual de partos cujos recém-nascidos têm 2,5kg ou mais -------------------
# Numerador: nascidos vivos de mães com a idade a com 2,5kg ou mais
# Denominador: nascidos vivos de mães com a idade a
# (Nos scripts anteriores o denominador usava PRENATAL == "SIM", que nunca
# acontece; com isso ele virava só o próprio numerador somado nas idades.)
peso_adequado <- function(idades) {
  Births %>%
    filter(IDADEMAE %in% idades) %>%
    summarise(Num = sum(one[DESNUTRICAO == "Não"]), Den = sum(one),
              .by = c(munResUf, ANO, IDADEMAE)) %>%
    transmute(munResUf, ANO, IDADEMAE, PG_PESO = proporcao(Num, Den))
}


#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Indicadores de mortalidade ---------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

## Taxa Específica de Mortalidade de 18 a 25 anos -------------------------------
# Numerador: óbitos com a idade a (homens e mulheres; sexo ignorado fica de fora)
# Denominador: população com a idade a
Mortes <- Obitos %>%
  filter(IDADE %in% 18:25, !is.na(Sexo)) %>%
  summarise(Mortes = sum(one), .by = c(munResUf, ANO, IDADE))

TEM <- expand_grid(munResUf = locais, ANO = anos, IDADE = 18:25) %>%
  left_join(pop2,   by = c("munResUf", "ANO", "IDADE")) %>%
  left_join(Mortes, by = c("munResUf", "ANO", "IDADE")) %>%
  transmute(munResUf, ANO, IDADE, TEM = proporcao(Mortes, POP))

## Taxa de Mortalidade Materna de 19 a 25 anos ----------------------------------
# Numerador: óbitos maternos de mulheres com a idade a
# Denominador: nascidos vivos de mães com a idade a
TMM <- Obitos %>%
  filter(IDADE %in% 19:25, MATERNO == "Sim") %>%
  summarise(Obitos = sum(one), .by = c(munResUf, ANO, IDADE)) %>%
  right_join(Nasc_idade %>% filter(IDADEMAE %in% 19:25) %>% rename(IDADE = IDADEMAE),
             by = c("munResUf", "ANO", "IDADE")) %>%
  transmute(munResUf, ANO, IDADE, TMM = proporcao(Obitos, Nasc))

## Taxa de Mortalidade Infantil de mães de 19 a 25 anos -------------------------
# Numerador: óbitos de menores de 1 ano de mães com a idade a
# Denominador: nascidos vivos de mães com a idade a
TMI <- ObitosI %>%
  rename(Obitos = one) %>%
  right_join(Nasc_idade %>% filter(IDADEMAE %in% 19:25),
             by = c("munResUf", "ANO", "IDADEMAE")) %>%
  transmute(munResUf, ANO, IDADE = IDADEMAE, TMI = proporcao(Obitos, Nasc))


#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Organização das bases --------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Nomes de colunas usados em "3. Junção das Bases de Saúde" (UF, years, ages).

padroniza <- function(df, idade = "IDADEMAE") {
  df %>% rename(UF = munResUf, years = ANO, ages = all_of(idade))
}

esqueleto <- function(anos, idades) expand_grid(UF = locais, years = anos, ages = idades)

## Natalidade 2007-2024 ----------------------------------------------------------
Base_nat <- esqueleto(anos, 18:25) %>%
  left_join(padroniza(PG_18a19),              by = c("UF", "years", "ages")) %>%
  left_join(padroniza(pre_natal(19:21)),      by = c("UF", "years", "ages")) %>%
  left_join(padroniza(peso_adequado(19:25)),  by = c("UF", "years", "ages"))

## Mortalidade 2007-2024 ---------------------------------------------------------
Base_mort <- esqueleto(anos, 18:25) %>%
  left_join(padroniza(TEM, "IDADE"), by = c("UF", "years", "ages")) %>%
  left_join(padroniza(TMM, "IDADE"), by = c("UF", "years", "ages")) %>%
  left_join(padroniza(TMI, "IDADE"), by = c("UF", "years", "ages"))


#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Conferências -----------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

# Nascimentos: a soma das UFs deve bater com o Brasil em todos os anos
confere <- Births %>%
  mutate(Nivel = nivel[munResUf]) %>%
  summarise(n = sum(one), .by = c(ANO, Nivel)) %>%
  pivot_wider(names_from = Nivel, values_from = n)
stopifnot("Soma das UFs diferente do Brasil nos nascimentos" =
            all(confere$UF == confere$Brasil & confere$Região == confere$Brasil))

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Salvando as bases ------------------------------------------------------------
save(Base_nat, Base_mort, file = "Bases das Medidas Vitais Longitudinal.RData")
