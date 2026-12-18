#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Desemprego e rendas - PNAD (2007-2011) e PNADC anual (2012-2024) -------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Segue a lógica de "1. Leitura dos Dados das PNAD e PNADC.R" (mesmo desenho
# amostral, mesmas visitas da PNADC, mesmo deflator). Indicadores:
#
#   1 - TabelaDesemprego: taxa de desemprego (desocupação) no BRASIL
#         = desocupados / pessoas na força de trabalho, 14 anos ou mais.
#         Por idade simples (idades_desemprego) e geral (14+, Age = NA).
#
#   2 - Renda (como no script principal): renda habitual de todos os
#       trabalhos SÓ de quem tem renda (quem não tem renda fica NA e não entra).
#         TabelaRendaGeral : renda média geral (14+), por UF, Região e Brasil
#         TabelaRazaoRenda : renda média dos jovens de 21 a 27 anos / renda
#                            média geral do local, mesmo sexo
#
# Saída: "Base Desemprego e Rendas 2007-2024.RData" (usada na junção de mercado
# de trabalho). Os resultados de cada ano ficam em Bases/cache.
#
# Todas as tabelas: Nivel, Local, Ano, Age, Sexo, <indicador>, se, Visita, Fonte.
# Nas tabelas gerais (todas as idades juntas), Age = NA. As razões não têm erro
# padrão (são a divisão de duas médias estimadas).
#
# Atenção: a PNAD antiga e a PNADC medem desemprego e renda de forma parecida,
# mas não idêntica. Há quebra de série entre 2011 e 2012.

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Set Up -----------------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
pacotes <- c("survey", "dplyr", "PNADcIBGE")
invisible(lapply(pacotes, library, character.only = TRUE))

setwd("D:/Natura IIE/RPosit/Bases")
dir.create("cache", showWarnings = FALSE)

options(scipen = 999, survey.lonely.psu = "adjust")

visitas_pref <- c(1, 5)        # PNADC anual: 1ª visita; 5ª como reserva (2020 e 2021)
ano_deflator <- 2024           # renda a preços médios de 2024
anos_pnadc   <- 2012:2024
anos_antiga  <- c(2007:2009, 2011)   # 2010 não tem PNAD

idade_min_trabalho <- 14       # idade mínima da força de trabalho (padrão do IBGE)
idades_desemprego  <- 14:65    # idades simples da taxa de desemprego por idade
idades_jovens      <- 21:27    # mesmas idades da TabelaRenda do script principal

# Variáveis da PNADC
variaveis <- c("Ano", "UF", "V2009", "V2007",   # Ano, UF, Idade, Sexo
               "VD4001",                         # condição em relação à força de trabalho
               "VD4002",                         # condição de ocupação
               "VD4019")                         # renda habitual de todos os trabalhos

# Código -> nome da UF (a PNAD antiga usa código; a PNADC usa o rótulo)
cod_uf  <- c(11:17, 21:29, 31:33, 35, 41:43, 50:53)
nome_uf <- c("Rondônia", "Acre", "Amazonas", "Roraima", "Pará", "Amapá", "Tocantins",
             "Maranhão", "Piauí", "Ceará", "Rio Grande do Norte", "Paraíba",
             "Pernambuco", "Alagoas", "Sergipe", "Bahia",
             "Minas Gerais", "Espírito Santo", "Rio de Janeiro", "São Paulo",
             "Paraná", "Santa Catarina", "Rio Grande do Sul",
             "Mato Grosso do Sul", "Mato Grosso", "Goiás", "Distrito Federal")

Regioes <- list(Norte = c("Acre","Amapá","Amazonas","Pará","Rondônia",
                          "Roraima","Tocantins"),
                Nordeste = c("Alagoas","Bahia","Ceará","Maranhão","Paraíba",
                             "Pernambuco","Piauí","Rio Grande do Norte","Sergipe"),
                `Centro-Oeste` = c("Distrito Federal","Goiás","Mato Grosso",
                                   "Mato Grosso do Sul"),
                Sudeste = c("Espírito Santo","Minas Gerais","Rio de Janeiro",
                            "São Paulo"),
                Sul = c("Paraná","Rio Grande do Sul","Santa Catarina"))

regiao_uf <- setNames(rep(names(Regioes), lengths(Regioes)),
                      unlist(Regioes, use.names = FALSE))

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Deflator da PNAD ANTIGA (2007-2011): IPCA, igual ao script de leitura --------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Mantenha estes valores iguais aos de "1. Leitura dos Dados das PNAD e PNADC.R".
ipca_var <- c("2007" = 3.74, "2008" = 6.37, "2009" = 4.50, "2010" = 4.60,
              "2011" = 6.87, "2012" = 5.20, "2013" = 6.27, "2014" = 6.50,
              "2015" = 9.56, "2016" = 8.74, "2017" = 2.71, "2018" = 4.48,
              "2019" = 3.22, "2020" = 2.31, "2021" = 8.99, "2022" = 10.07,
              "2023" = 3.99, "2024" = 4.50)

ipca_idx   <- cumprod(1 + ipca_var / 100)
fator_2024 <- ipca_idx[["2024"]] / ipca_idx

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Funções auxiliares -----------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
adiciona_regiao <- function(d) {
  d <- update(d, Regiao = factor(unname(regiao_uf[as.character(UF)]),
                                 levels = names(Regioes)))
  sem_regiao <- is.na(d$variables$Regiao)
  if (any(sem_regiao))
    warning("UF sem Grande Região: ",
            paste(unique(as.character(d$variables$UF[sem_regiao])), collapse = ", "))
  d
}

# Roda `calc` para o grupo por sexo e para o total, e empilha.
com_total <- function(calc, by_base) {
  por_sexo <- calc(update(by_base, ~ . + Sexo))
  total    <- calc(by_base)
  bind_rows(mutate(por_sexo, Sexo = as.character(Sexo)),
            mutate(total,    Sexo = "Total"))
}

# Média de uma variável (0/1 ou numérica) para um domínio de idades.
# por_idade = TRUE: um grupo por idade simples; FALSE: todas as idades juntas.
# niveis: quais níveis geográficos calcular ("UF", "RG", "BR").
estima_media <- function(d, var, idades, ano, por_idade = TRUE,
                         niveis = c("UF", "RG", "BR")) {
  f <- reformulate(var)
  # Restringe o desenho às idades do domínio e às pessoas com valor na variável,
  # com subset() (estimação correta de subpopulação; equivale ao na.rm = TRUE).
  # Não cria um grupo "0" com as demais idades: com os pesos replicados da
  # PNADC, um grupo em que a variável é toda NA (ex.: desemprego das crianças,
  # ou uma UF x idade x sexo sem ninguém com renda) faz o svyby parar com
  # "All replicates contained NAs". Grupos sem ninguém simplesmente não aparecem.
  sel <- d$variables$Age %in% idades & !is.na(d$variables[[var]])
  ds  <- subset(d, sel)
  ds <- if (por_idade) update(ds, Age = factor(Age))
        else           update(ds, Age = factor(1))

  calc <- function(by) {
    r <- svyby(f, by, ds, svymean, na.rm = TRUE)
    r$Ano <- ano
    rownames(r) <- NULL
    r
  }

  out <- list()
  if ("UF" %in% niveis) out$UF <- com_total(calc, ~ Age + UF)
  if ("RG" %in% niveis) out$RG <- com_total(calc, ~ Age + Regiao)
  if ("BR" %in% niveis) out$BR <- com_total(calc, ~ Age)
  out
}

empilha <- function(res, tabela, nivel) {
  bind_rows(lapply(res, function(r) r[[tabela]][[nivel]]))
}

padroniza_sexo <- function(x) {
  case_when(x %in% c("Masculino", "Homem") ~ "Homem",
            x %in% c("Feminino", "Mulher") ~ "Mulher",
            .default = x)
}

# Junta os níveis existentes (UF, Região, Brasil) de uma tabela e padroniza.
unifica_niveis <- function(res, tabela, candidatas, novo, fonte) {
  rotulos <- c(UF = "UF", RG = "Região", BR = "Brasil")
  locais  <- c(UF = "UF", RG = "Regiao", BR = NA_character_)
  niveis  <- intersect(names(rotulos), names(res[[1]][[tabela]]))

  prepara <- function(nivel) {
    df <- empilha(res, tabela, nivel)
    achou <- intersect(candidatas, names(df))
    if (length(achou) != 1)
      stop("Coluna do indicador não identificada em ", tabela, " (", nivel,
           "). Colunas presentes: ", paste(names(df), collapse = ", "))
    names(df)[names(df) == achou] <- novo
    df$Nivel <- rotulos[[nivel]]
    df$Local <- if (is.na(locais[[nivel]])) rep("Brasil", nrow(df))
                else as.character(df[[locais[[nivel]]]])
    df
  }

  bind_rows(lapply(niveis, prepara)) %>%
    mutate(Age   = as.numeric(as.character(Age)),
           Sexo  = padroniza_sexo(Sexo),
           Fonte = fonte) %>%
    select(any_of(c("Nivel", "Local", "Ano", "Age", "Sexo", novo, "se", "Visita", "Fonte")))
}

# Calcula os indicadores a partir de um design que já tem Age, Sexo, UF, Regiao,
# Desocupado (1 = desocupado, 0 = ocupado, NA = fora da força de trabalho),
# e Renda.
calcula_indicadores <- function(d, ano) {
  idades_todas <- idade_min_trabalho:130
  list(
    # Desemprego: só Brasil, por idade simples e geral (14+)
    DesempregoIdade = estima_media(d, "Desocupado", idades_desemprego, ano,
                                   por_idade = TRUE,  niveis = "BR"),
    DesempregoGeral = estima_media(d, "Desocupado", idades_todas, ano,
                                   por_idade = FALSE, niveis = "BR"),
    # Renda: só quem tem renda
    RendaGeral  = estima_media(d, "Renda",  idades_todas,  ano, por_idade = FALSE),
    RendaJovem  = estima_media(d, "Renda",  idades_jovens, ano, por_idade = TRUE)
  )
}

marca_visita <- function(res, visita) {
  lapply(res, function(tab) lapply(tab, function(x) { x$Visita <- visita; x }))
}

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# PNADC anual (2012 a 2024) ----------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
baixa_pnadc <- function(ano) {
  for (v in visitas_pref) {
    d <- tryCatch(get_pnadc(year = ano, interview = v, vars = variaveis,
                            deflator = TRUE, defyear = ano_deflator),
                  error = function(e) NULL)
    if (!is.null(d) && !is.null(d$variables) && nrow(d$variables) > 0) {
      message("  usando visita ", v)
      return(list(d = d, visita = v))
    }
    message("  visita ", v, " indisponível para ", ano)
  }
  stop("Nenhuma das visitas (", paste(visitas_pref, collapse = ", "),
       ") está disponível para ", ano)
}

processa_pnadc <- function(ano) {

  # Cache próprio deste script (não reaproveita os caches dos outros scripts)
  arq <- file.path("cache", paste0("pnadc_desemprego_rendas_def", ano_deflator, "_", ano, ".rds"))
  if (file.exists(arq)) return(readRDS(arq))

  baixou <- baixa_pnadc(ano)
  d      <- baixou$d

  # Deflator do IBGE: CO1 na visita 1 e CO2 na visita 5 (renda habitual)
  v_def <- if (baixou$visita == 1) "CO1" else "CO2"
  if (!v_def %in% names(d$variables))
    stop("Coluna de deflator ", v_def, " não encontrada. Colunas CO* presentes: ",
         paste(grep("^CO", names(d$variables), value = TRUE), collapse = ", "))

  # Rótulos da PNADC: VD4001 = "Pessoas na força de trabalho" / "Pessoas fora da
  # força de trabalho"; VD4002 = "Pessoas ocupadas" / "Pessoas desocupadas".
  # A comparação ignora maiúsculas para não depender da grafia exata.
  v <- d$variables
  na_forca <- grepl("^pessoas na for", tolower(as.character(v$VD4001)))
  desocup  <- grepl("desocupad",       tolower(as.character(v$VD4002)))

  d$variables$Desocupado <- ifelse(na_forca, as.numeric(desocup), NA_real_)
  d$variables$Renda      <- v$VD4019 * v[[v_def]]       # NA para quem não tem renda

  message("  na força de trabalho: ", round(100 * mean(na_forca), 1),
          "% | desocupados entre eles (sem peso): ", round(100 * mean(desocup[na_forca]), 1), "%")
  rm(v)

  d <- update(d, Age = V2009, Sexo = V2007)   # "Homem" / "Mulher"
  d <- adiciona_regiao(d)

  res <- marca_visita(calcula_indicadores(d, ano), baixou$visita)
  saveRDS(res, arq)
  rm(d); gc()
  res
}

res_pnadc <- lapply(anos_pnadc, function(a) {
  message("PNADC anual ", a, " (", Sys.time(), ")")
  processa_pnadc(a)
})
names(res_pnadc) <- anos_pnadc

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# PNAD antiga (2007-2009 e 2011) -----------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# v4704: condição de atividade na semana de referência
#        (1 = economicamente ativa, 2 = não economicamente ativa)
# v4805: condição de ocupação na semana de referência (1 = ocupada, 2 = desocupada)
# v4719: rendimento mensal de todos os trabalhos

processa_pnad_antiga <- function(ano) {

  arq <- file.path("cache", paste0("pnad_antiga_desemprego_rendas_ipca_", ano, ".rds"))
  if (file.exists(arq)) return(readRDS(arq))

  pnad_df <- readRDS(paste(ano, "main.rds"))

  faltam <- setdiff(c("v4704", "v4805", "v4719", "v8005", "v0302", "uf"), names(pnad_df))
  if (length(faltam))
    stop("Variáveis ausentes em '", ano, " main.rds': ", paste(faltam, collapse = ", "))

  f_def <- unname(fator_2024[as.character(ano)])
  if (is.na(f_def)) stop("Sem fator de deflação para ", ano)

  # Indicadores calculados antes de montar o desenho amostral
  ativa   <- as.numeric(pnad_df$v4704) %in% 1
  r       <- as.numeric(pnad_df$v4719)
  renda   <- ifelse(r >= 999999999990, NA, r) * f_def

  pnad_df$Desocupado <- ifelse(ativa, as.numeric(as.numeric(pnad_df$v4805) %in% 2), NA_real_)
  pnad_df$Renda      <- renda
  rm(ativa, r, renda)

  pop_types <- data.frame(v4609 = sort(unique(pnad_df$v4609)))
  pop_types$Freq <- pop_types$v4609

  pre <- svydesign(id = ~v4618, strata = ~v4617, data = pnad_df,
                   weights = ~pre_wgt, nest = TRUE)
  rm(pnad_df); gc()

  d <- postStratify(design = pre, strata = ~v4609, population = pop_types)
  rm(pre); gc()

  d <- update(d,
              UF   = factor(uf, levels = cod_uf, labels = nome_uf),
              Age  = as.numeric(v8005),
              Sexo = factor(as.numeric(as.character(v0302)),
                            levels = c(2, 4), labels = c("Homem", "Mulher")))
  d <- adiciona_regiao(d)

  res <- calcula_indicadores(d, ano)
  saveRDS(res, arq)
  rm(d); gc()
  res
}

res_antiga <- lapply(anos_antiga, function(a) {
  message("PNAD antiga ", a, " (", Sys.time(), ")")
  processa_pnad_antiga(a)
})
names(res_antiga) <- anos_antiga

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Unindo e salvando (2007-2024, sem 2010) --------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
junta <- function(tabela, valor, candidatas) {
  bind_rows(unifica_niveis(res_pnadc,  tabela, candidatas, valor, "PNADC"),
            unifica_niveis(res_antiga, tabela, candidatas, valor, "PNAD"))
}

# Taxa de desemprego no Brasil: por idade simples + geral (14+, Age = NA)
TabelaDesemprego <- bind_rows(
  junta("DesempregoIdade", "Desemprego", "Desocupado"),
  junta("DesempregoGeral", "Desemprego", "Desocupado") %>% mutate(Age = NA_real_)) %>%
  arrange(Ano, Sexo, Age)

# Rendas gerais (todas as idades do domínio juntas: Age = NA)
TabelaRendaGeral  <- junta("RendaGeral",  "RendaGeral",  "Renda")  %>%
  mutate(Age = NA_real_) %>% arrange(Ano, Nivel, Local, Sexo)

# Rendas dos jovens (21 a 27 anos, por idade)
TabelaRendaJovem  <- junta("RendaJovem",  "Renda",  "Renda")  %>% arrange(Ano, Nivel, Local, Age, Sexo)

# Razão: renda média dos jovens / renda média geral do mesmo local, ano e sexo
TabelaRazaoRenda <- TabelaRendaJovem %>%
  left_join(TabelaRendaGeral %>% select(Nivel, Local, Ano, Sexo, RendaGeral),
            by = c("Nivel", "Local", "Ano", "Sexo")) %>%
  mutate(RazaoRenda = Renda / RendaGeral) %>%
  select(Nivel, Local, Ano, Age, Sexo, RazaoRenda, Visita, Fonte) %>%
  arrange(Ano, Nivel, Local, Age, Sexo)

save(TabelaDesemprego, TabelaRendaGeral, TabelaRazaoRenda,
     file = "Base Desemprego e Rendas 2007-2024.RData")
