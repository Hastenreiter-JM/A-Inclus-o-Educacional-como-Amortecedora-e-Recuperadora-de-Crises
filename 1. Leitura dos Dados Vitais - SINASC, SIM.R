#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Dados Vitais (SINASC e SIM) por UF, Grande Região e Brasil
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# A coluna munResUf passa a guardar o nome da UF, o nome da região ou "Brasil".
# Saídas (na pasta Bases): "Dados brutos Nascimentos <ano>.RData",
# "Dados brutos Óbitos <ano>.RData" e "Dados brutos Óbitos Infantis <ano>.RData",
# de 2007 a 2024 (usadas em "2. Estimação dos Indicadores de Saúde").

setwd("D:/Natura IIE/RPosit/Bases")

# Pacotes ----
#install.packages("purrr")
#install.packages("dplyr")
#install.packages("remotes")
#install.packages("stringr")
#install.packages("lubridate")
#install.packages("read.dbc", repos = "https://packagemanager.posit.co/cran/2024-07-05")
#remotes::install_github("rfsaldanha/microdatasus")

library(microdatasus)
library(dplyr)
library(stringr)
library(purrr)
library(lubridate)   # time_length() e interval() usados nos óbitos

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Níveis geográficos -----------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

Regioes <- list(Norte = c("Acre","Amapá","Amazonas","Pará","Rondônia",
                          "Roraima","Tocantins"),
                Nordeste = c("Alagoas","Bahia","Ceará","Maranhão","Paraíba",
                             "Pernambuco","Piauí","Rio Grande do Norte","Sergipe"),
                `Centro-Oeste` = c("Distrito Federal","Goiás","Mato Grosso",
                                   "Mato Grosso do Sul"),
                Sudeste = c("Espírito Santo","Minas Gerais","Rio de Janeiro",
                            "São Paulo"),
                Sul = c("Paraná","Rio Grande do Sul","Santa Catarina"))

todas_ufs <- unlist(Regioes, use.names = FALSE)
regiao_uf <- setNames(rep(names(Regioes), lengths(Regioes)), todas_ufs)

# Recebe uma tabela já agregada por UF (coluna `col` com o nome da UF e uma
# coluna `one` com contagens) e devolve a mesma tabela empilhada em três níveis:
# UF, Região e Brasil (as contagens das regiões e do Brasil são somas das UFs).
adiciona_niveis <- function(df, col = "munResUf") {
  df <- df %>% filter(!is.na(.data[[col]]))
  uf <- as.character(df[[col]])
  
  fora <- setdiff(unique(uf), todas_ufs)
  if (length(fora) > 0)
    warning("Nomes de UF não reconhecidos (ficam sem região): ",
            paste(fora, collapse = ", "))
  
  bind_rows(df %>% mutate(NIVEL = "UF",     !!col := uf),
            df %>% mutate(NIVEL = "Região", !!col := unname(regiao_uf[uf])),
            df %>% mutate(NIVEL = "Brasil", !!col := "Brasil")) %>%
    filter(!is.na(.data[[col]]))
}

# Empilha os três níveis e soma `one` pelas variáveis de agrupamento `grupo`
agrega_niveis <- function(df, grupo, col = "munResUf") {
  adiciona_niveis(df, col) %>%
    summarise(one = sum(one), .by = all_of(c("NIVEL", grupo)))
}

# É possível que a função process_sinasc "apague" todas as informações de peso
# Assim essa função pega a informação de antes do processamento para incluir na base
restaura_peso <- function(nasc, df) {
  if (all(is.na(nasc$PESO))) {
    stopifnot("process_sinasc alterou o número de linhas" = nrow(nasc) == nrow(df))
    warning("PESO veio todo NA do process_sinasc; restaurado a partir do dado bruto.")
    nasc$PESO <- as.numeric(as.character(df$PESO))
  }
  nasc
}


# Objetos que devem sobreviver aos rm() entre as seções
manter <- c("Regioes","todas_ufs","regiao_uf",
            "adiciona_niveis","agrega_niveis","manter","restaura_peso")

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Nascimentos ------------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

years <- 2007:2024

pb = txtProgressBar(min = years[1], max = years[length(years)], 
                    initial = 0, style=3) 

options(warn = 1)

for (anos in years){
  df <- fetch_datasus(
    year_start = anos,
    year_end = anos,
    information_system = "SINASC",
    stop_on_error = T)
  
  nasc <- process_sinasc(df)
  if(sum(!is.na(nasc$PESO)) == 0){nasc <- restaura_peso(nasc, df)}
  
  nasc2 <- nasc %>% select(munResUf,IDADEMAE,CONSULTAS,PESO) %>%  
    mutate(IDADEMAE = as.numeric(IDADEMAE)) %>%
    mutate(PRENATAL = ifelse(CONSULTAS == 4 | CONSULTAS == "7 ou mais vezes", 7,
                             ifelse(is.na(CONSULTAS), NA, 0)),
           DESNUTRICAO = ifelse(as.numeric(PESO) >= 2500, "Não","Sim"), 
           one = 1)
  
  # 1) agrega por UF  2) empilha UF + Região + Brasil
  nasc_uf <- aggregate(one ~ munResUf + IDADEMAE + PRENATAL + DESNUTRICAO,
                       nasc2, FUN = sum)
  
  nasc3 <- agrega_niveis(nasc_uf, c("munResUf","IDADEMAE","PRENATAL","DESNUTRICAO")) %>%
    mutate(ANO = anos) 
  
  save(nasc3,file=paste0("Dados brutos Nascimentos ",anos,".RData"))
  
  setTxtProgressBar(pb,anos)   
  
  rm(df,nasc,nasc2,nasc_uf,nasc3)
  gc()
}

rm(list = setdiff(ls(), manter))
gc()

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-
# Óbitos -----------------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-

years <- 2007:2024

pb = txtProgressBar(min = years[1], max = years[length(years)], 
                    initial = 0, style=3) 

options(warn = 1)

for (anos in years){
  df <- fetch_datasus(
    year_start = anos,
    year_end = anos,
    information_system = "SIM-DO",
  )
  
  deaths <- process_sim(df)
  
  deaths <- deaths %>%
    mutate(IDADE = round(time_length(interval(DTNASC, DTOBITO), unit = "years"),0))
  
  deaths_inf <- deaths %>% 
    filter(IDADE < 1) %>%
    select(munResUf,IDADEMAE) %>%
    filter(as.numeric(IDADEMAE) %in% 19:25) %>%
    mutate(one = 1)
  
  deaths_inf2 <- aggregate(one ~ addNA(munResUf) + addNA(IDADEMAE),
                                    deaths_inf, FUN = sum) %>%
    mutate(ANO = anos) 
  
  save(deaths_inf2,file=paste0("Dados brutos Óbitos Infantis ",anos,".RData"))  
  
  deaths2 <- deaths %>% select(munResUf,SEXO,IDADE,CAUSABAS) %>%
    filter(IDADE %in% 18:25) %>% #Concertar
    mutate(one = 1,
           CAP = str_sub(CAUSABAS,1,1),
           MATERNO = ifelse(CAP == "O", "Sim",
                            ifelse(CAP == "R", NA,"Não")))
  
  deaths_uf <- aggregate(one ~ munResUf + SEXO + IDADE + MATERNO,
                         deaths2, FUN = sum)
  
  deaths3 <- agrega_niveis(deaths_uf, c("munResUf","SEXO","IDADE","MATERNO")) %>%
    mutate(ANO = anos) 
  
  save(deaths3,file=paste0("Dados brutos Óbitos ",anos,".RData"))
  
  setTxtProgressBar(pb,anos)   
  
  rm(df,deaths,deaths2,deaths_uf,deaths3)#,deaths_inf,deaths_inf2)
  gc()
}

gc()