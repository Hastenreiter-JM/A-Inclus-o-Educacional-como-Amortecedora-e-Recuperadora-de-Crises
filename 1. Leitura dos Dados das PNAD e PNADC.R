#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Set Up -----------------------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Todas as estimativas saem em três níveis geográficos: UF, Grande Região e Brasil.
# No final, cada indicador vira UM data.frame (PNAD + PNADC, UF + Região + Brasil)
# com as colunas: Nivel, Local, Ano, Age, Sexo, <indicador>, se, Visita, Fonte.
# Saída: "Base Mercado de Trabalho 2007-2024.RData" (usada nas duas junções).
# Os resultados de cada ano ficam em Bases/cache: com eles, nada é baixado de novo.

pacotes <- c("survey", "dplyr", "PNADcIBGE")
invisible(lapply(pacotes, library, character.only = TRUE))

setwd("D:/Natura IIE/RPosit/Bases")
dir.create("cache", showWarnings = FALSE)   # resultado de cada ano fica salvo aqui

options(scipen = 999, survey.lonely.psu = "adjust")

# PNADC ANUAL: os microdados anuais são por VISITA (1 a 5), não por trimestre.
# Tenta a 1ª visita; se o IBGE não tiver a base daquele ano (ex.: 2020 e 2021),
# usa a 5ª visita como reserva. A visita usada fica na coluna `Visita` das tabelas.
visitas_pref <- c(1, 5)

# Ano do arquivo de deflatores do IBGE (get_pnadc, argumento `defyear`).
# Sem isso o pacote usa o último ano disponível (2025). Com defyear = 2024, as
# rendas deflacionadas ficam a preços médios de 2024.
ano_deflator <- 2024
anos_pnadc   <- 2012:2024
anos_antiga  <- c(2007:2009, 2011)           # 2010 não tem PNAD
idade_min_em <- 18   # a base se chama "acima de 18 anos". Use 0 para reproduzir o código antigo (todas as idades)

# Variáveis da PNADC
var_geral       <- c("Ano", "UF", "V2009", "V2007")      # Ano, UF, Idade, Sexo
var_nemnem      <- c("V3002", "V4001", "V4005", "V4071")  # Estudou, Trabalhou, Afastado, Procurou
var_ingressos   <- c("V3003A", "V3003", "V3006")      # Curso que frequenta (nome muda entre anos), Série
var_concluintes <- c("V3009A", "V3009", "V3014")      # Último nível (nome muda entre anos), Concluiu
var_renda       <- "VD4019"
var_carteira    <- c("V4029", "V4048")

variaveis <- c(var_geral, var_nemnem, var_ingressos, var_concluintes,
               var_renda, var_carteira, "VD3004")

# Código -> nome da UF (a PNAD antiga usa código; a PNADC usa o rótulo)
cod_uf  <- c(11:17, 21:29, 31:33, 35, 41:43, 50:53)
nome_uf <- c("Rondônia", "Acre", "Amazonas", "Roraima", "Pará", "Amapá", "Tocantins",
             "Maranhão", "Piauí", "Ceará", "Rio Grande do Norte", "Paraíba",
             "Pernambuco", "Alagoas", "Sergipe", "Bahia",
             "Minas Gerais", "Espírito Santo", "Rio de Janeiro", "São Paulo",
             "Paraná", "Santa Catarina", "Rio Grande do Sul",
             "Mato Grosso do Sul", "Mato Grosso", "Goiás", "Distrito Federal")

# Grandes Regiões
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
# Deflator da PNAD ANTIGA (2007-2011): renda em reais de 2024 pelo IPCA --------
# (A PNADC usa o deflator do IBGE, via get_pnadc com defyear; este IPCA manual
# só é aplicado à PNAD antiga, que não tem deflator oficial.)
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Variação anual (dez/dez) do IPCA, em %. CONFIRA esses valores no SIDRA (tabela 1737)
# antes de rodar. Se preferir um índice de média anual, basta substituir o vetor
# `ipca_idx` abaixo por um índice nomeado por ano; o resto do código não muda.
ipca_var <- c("2007" = 3.74, "2008" = 6.37, "2009" = 4.50, "2010" = 4.60,
              "2011" = 6.87, "2012" = 5.20, "2013" = 6.27, "2014" = 6.50,
              "2015" = 9.56, "2016" = 8.74, "2017" = 2.71, "2018" = 4.48,
              "2019" = 3.22, "2020" = 2.31, "2021" = 8.99, "2022" = 10.07,
              "2023" = 3.99, "2024" = 4.50)

ipca_idx   <- cumprod(1 + ipca_var / 100)          # índice encadeado
fator_2024 <- ipca_idx[["2024"]] / ipca_idx         # multiplica a renda do ano -> R$ de 2024

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Funções auxiliares -----------------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Pré-requisito: o design `d` já tem as colunas Age (numérica), UF, Regiao, Sexo
# ("Homem"/"Mulher") e os indicadores 0/1 (ou Renda numérica).
# Todas as estimativas saem por sexo E para o total (Sexo = "Total").
# Cada função devolve list(UF = , RG = , BR = ): UF, Grande Região e Brasil.
# As regiões e o Brasil são estimados direto dos microdados (não são média de UFs).

# Acrescenta ao design a variável Regiao (Grande Região) a partir da UF.
# Tem que ser um update() separado: o update() avalia todas as expressões nos
# dados originais, então não enxerga uma variável criada no mesmo comando.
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
estima_media <- function(d, var, idades, ano, por_idade = TRUE) {
  
  f <- reformulate(var)
  
  # por_idade = TRUE: um grupo por idade simples; FALSE: todas as idades juntas
  if (por_idade) {
    ds <- update(d, Age = factor(ifelse(Age %in% idades, Age, 0)))
  } else {
    ds <- update(d, Age = factor(ifelse(Age %in% idades, 1, 0)))
  }
  
  calc <- function(by) {
    r <- svyby(f, by, ds, svymean, na.rm = TRUE) %>% filter(Age != 0)
    r$Ano <- ano
    rownames(r) <- NULL
    r
  }
  
  list(UF = com_total(calc, ~ Age + UF),
       RG = com_total(calc, ~ Age + Regiao),
       BR = com_total(calc, ~ Age))
}

# Quantis 40% e 90% da renda e razão entre eles (90/40).
# Obs.: o comentário antigo dizia "10% e 90%", mas o código sempre usou .4 e .9;
# mantive .4/.9. Se quiser 90/10, troque c(.4, .9) por c(.1, .9) e ajuste os nomes das colunas.
estima_quantis <- function(d, idade, ano) {
  
  ds <- update(d, Age = factor(ifelse(Age %in% idade, Age, 0)))
  
  calc <- function(by) {
    r <- svyby(~Renda, by, ds, svyquantile, quantiles = c(.4, .9),
               na.rm = TRUE) %>% filter(Age != 0)
    r$Razao <- r$Renda.0.9 / r$Renda.0.4
    r$Ano   <- ano
    rownames(r) <- NULL
    r
  }
  
  list(UF = com_total(calc, ~ UF + Age)      %>% select(Ano, Age, UF, Sexo, Razao),
       RG = com_total(calc, ~ Regiao + Age)  %>% select(Ano, Age, Regiao, Sexo, Razao),
       BR = com_total(calc, ~ Age)           %>% select(Ano, Age, Sexo, Razao))
}

empilha <- function(res, tabela, nivel) {
  bind_rows(lapply(res, function(r) r[[tabela]][[nivel]]))
}

# O cache só vale se já tiver o nível de Grande Região (caches antigos só têm UF e BR)
cache_valido <- function(res) !is.null(res[[1]]$RG)

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Unificação: UF + Região + Brasil, e padronização das colunas -----------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Os nomes mudam entre as bases (EMEM na PNADC e EMEMSim na PNAD antiga; Sexo
# "Masculino"/"Feminino" ou "Homem"/"Mulher"). Aqui tudo vira:
#   coluna do indicador = nome padrão (EM, NemNem, Ingressos, Concluintes, CLT,
#                         Renda, Razao)
#   Sexo = "Homem", "Mulher" ou "Total"
#   Age  = numérica
# `candidatas` lista os nomes possíveis da coluna do indicador nas diferentes bases.

padroniza_sexo <- function(x) {
  case_when(x %in% c("Masculino", "Homem") ~ "Homem",
            x %in% c("Feminino", "Mulher") ~ "Mulher",
            .default = x)
}

unifica_niveis <- function(res, tabela, candidatas, novo, fonte) {
  
  prepara <- function(nivel_res, rotulo, col_local) {
    df <- empilha(res, tabela, nivel_res)
    
    achou <- intersect(candidatas, names(df))
    if (length(achou) != 1)
      stop("Coluna do indicador não identificada em ", tabela, " (", nivel_res,
           "). Procurei: ", paste(candidatas, collapse = ", "),
           ". Colunas presentes: ", paste(names(df), collapse = ", "))
    names(df)[names(df) == achou] <- novo
    
    df$Nivel <- rotulo
    df$Local <- if (is.na(col_local)) rep("Brasil", nrow(df)) else as.character(df[[col_local]])
    df
  }
  
  bind_rows(prepara("UF", "UF",     "UF"),
            prepara("RG", "Região", "Regiao"),
            prepara("BR", "Brasil", NA_character_)) %>%
    mutate(Age   = as.numeric(as.character(Age)),
           Sexo  = padroniza_sexo(Sexo),
           Fonte = fonte) %>%
    select(any_of(c("Nivel", "Local", "Ano", "Age", "Sexo", novo, "se", "Visita", "Fonte")))
}

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# PNADC anual (2012 a 2024) ----------------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -

# Baixa a 1ª visita; se não existir para o ano, tenta a 5ª. Devolve design + visita usada.
baixa_pnadc <- function(ano) {
  for (v in visitas_pref) {
    d <- tryCatch(get_pnadc(year = ano, interview = v, vars = variaveis,
                            deflator = TRUE, defyear = ano_deflator),
                  error = function(e) NULL)
    # get_pnadc imprime "Data unavailable..." e devolve vazio quando não há a base
    if (!is.null(d) && !is.null(d$variables) && nrow(d$variables) > 0) {
      message("  usando visita ", v)
      return(list(d = d, visita = v))
    }
    message("  visita ", v, " indisponível para ", ano)
  }
  stop("Nenhuma das visitas (", paste(visitas_pref, collapse = ", "),
       ") está disponível para ", ano)
}

# Acrescenta a coluna Visita em todas as tabelas de um resultado
marca_visita <- function(res, visita) {
  lapply(res, function(tab) lapply(tab, function(x) { x$Visita <- visita; x }))
}

processa_pnadc <- function(ano) {
  
  # Nome novo de cache: os arquivos antigos têm a renda deflacionada pelo INPC
  # manual e NÃO devem ser reaproveitados (a renda agora usa o deflator do IBGE).
  # Caches já existentes sem o nível de Grande Região são refeitos.
  arq <- file.path("cache", paste0("pnadc_anual_sexo_def", ano_deflator, "_", ano, ".rds"))
  if (file.exists(arq)) {
    res <- readRDS(arq)
    if (cache_valido(res)) return(res)   # já calculado: pula o download
    message("  cache sem Grandes Regiões: refazendo ", ano)
  }
  
  # Microdados ANUAIS (por visita): 1ª visita, com a 5ª como reserva
  baixou <- baixa_pnadc(ano)
  d      <- baixou$d
  
  # O nome das variáveis de nível/curso muda ao longo dos anos (V3003 -> V3003A,
  # V3009 -> V3009A). Usa a que existir e tiver informação.
  escolhe_var <- function(dados, candidatas) {
    candidatas <- intersect(candidatas, names(dados))
    com_info   <- Filter(function(x) any(!is.na(dados[[x]])), candidatas)
    if (length(com_info) == 0)
      stop("Nenhuma das variáveis tem informação: ", paste(candidatas, collapse = ", "))
    com_info[1]
  }
  
  v_curso <- escolhe_var(d$variables, c("V3003A", "V3003"))
  v_ult   <- escolhe_var(d$variables, c("V3009A", "V3009"))
  message("  curso atual: ", v_curso, " | último curso: ", v_ult)
  
  d$variables$curso_atual  <- d$variables[[v_curso]]
  d$variables$ultimo_curso <- d$variables[[v_ult]]
  
  # Deflator do IBGE, já incorporado pelo get_pnadc (deflator = TRUE, defyear).
  # Renda HABITUAL: CO1 na visita 1 e CO2 na visita 5 (confira em
  # PNADcIBGE_Deflator_Anual_Visita.pdf, no FTP do IBGE).
  v_def <- if (baixou$visita == 1) "CO1" else "CO2"
  if (!v_def %in% names(d$variables))
    stop("Coluna de deflator ", v_def, " não encontrada. Colunas CO* presentes: ",
         paste(grep("^CO", names(d$variables), value = TRUE), collapse = ", "))
  d$variables$fat_def <- d$variables[[v_def]]
  message("  deflator ", v_def, " (defyear ", ano_deflator, ") | NA: ",
          round(100 * mean(is.na(d$variables$fat_def)), 1), "%")
  
  d <- update(d,
              Age   = V2009,
              Sexo  = V2007,                       # "Homem" / "Mulher"
              Renda = VD4019 * fat_def,            # renda habitual a preços médios de 2024
              
              EMEM = as.numeric(VD3004 %in% c("Médio completo ou equivalente",
                                              "Superior incompleto ou equivalente",
                                              "Superior completo")),
              
              NemNemSim = as.numeric(!(V3002 %in% "Sim" | V4001 %in% "Sim" |
                                         V4005 %in% "Sim" | V4071 %in% "Sim")),
              
              IngressosSim = as.numeric(curso_atual %in% "Superior - graduação" &
                                          V3006 %in% c("Primeira (o)", "Segunda (o)")),
              
              ConcluintesSim = as.numeric(
                (ultimo_curso %in% "Superior - graduação" & V3014 %in% "Sim") |
                  ultimo_curso %in% c("Especialização de nível superior", "Mestrado", "Doutorado")),
              
              CLTSim = as.numeric(V4029 %in% "Sim" | V4048 %in% "Sim")
  )
  d <- adiciona_regiao(d)
  
  res <- list(
    TabelaEM          = estima_media(d, "EMEM",           idade_min_em:130, ano, por_idade = FALSE),
    TabelaNemNem      = estima_media(d, "NemNemSim",      21:25,               ano),
    TabelaIngressos   = estima_media(d, "IngressosSim",   18:21,            ano),
    TabelaConcluintes = estima_media(d, "ConcluintesSim", 21:25,               ano),
    TabelaCLT         = estima_media(d, "CLTSim",         21:27,               ano),
    TabelaRenda       = estima_media(d, "Renda",          21:27,               ano),
    TabelaRR          = estima_quantis(d, 21:27, ano)
  )
  
  res <- marca_visita(res, baixou$visita)   # registra qual visita foi usada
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

processa_pnad_antiga <- function(ano) {
  
  # Caches já existentes sem o nível de Grande Região são refeitos.
  arq <- file.path("cache", paste0("pnad_antiga_sexo_ipca_", ano, ".rds"))
  if (file.exists(arq)) {
    res <- readRDS(arq)
    if (cache_valido(res)) return(res)
    message("  cache sem Grandes Regiões: refazendo ", ano)
  }
  
  pnad_df <- readRDS(paste(ano, "main.rds"))
  
  # Pós-estratificação: o total populacional de cada pós-estrato é o próprio v4609
  pop_types <- data.frame(v4609 = sort(unique(pnad_df$v4609)))
  pop_types$Freq <- pop_types$v4609
  
  pre <- svydesign(id = ~v4618, strata = ~v4617, data = pnad_df,
                   weights = ~pre_wgt, nest = TRUE)
  rm(pnad_df); gc()
  
  d <- postStratify(design = pre, strata = ~v4609, population = pop_types)
  rm(pre); gc()
  
  f_def <- unname(fator_2024[as.character(ano)])
  if (is.na(f_def)) stop("Sem fator de deflação para ", ano)
  
  # Todos os indicadores viram 0/1 numérico (como na PNADC), então o svyby devolve
  # uma coluna só e não precisa mais do "ajusta".
  d <- update(d,
              UF   = factor(uf, levels = cod_uf, labels = nome_uf),
              Age  = as.numeric(v8005),
              # v0302: 2 = masculino, 4 = feminino
              Sexo = factor(as.numeric(as.character(v0302)),
                            levels = c(2, 4), labels = c("Homem", "Mulher")),
              Renda = { r <- as.numeric(v4719); ifelse(r >= 999999999990, NA, r) * f_def },
              
              # v4803: 1-16 = anos de estudo (+1); 17 = não determinado -> NA
              EMEMSim = as.numeric(as.numeric(v4803) == 13),
              
              # nem estuda (v0602 == 4) E não trabalhava / não afastado / não procurou
              NemNemSim = as.numeric(as.numeric(v0602) %in% 4 &
                                       (as.numeric(v9001) %in% 3 |
                                          as.numeric(v9002) %in% 4 |
                                          as.numeric(v9115) %in% 3)),
              
              IngressosSim   = as.numeric(as.numeric(v6003) %in% 5 & as.numeric(v4803) <= 12),
              ConcluintesSim = as.numeric(as.numeric(v6007) %in% 8 & as.numeric(v0611) %in% 1),
              
              CLTSim = as.numeric(as.numeric(v9042) %in% 1 | as.numeric(v9097) %in% 1)
  )
  d <- adiciona_regiao(d)   # depende da UF criada acima
  
  res <- list(
    TabelaEM          = estima_media(d, "EMEMSim",        idade_min_em:130, ano, por_idade = FALSE),
    TabelaNemNem      = estima_media(d, "NemNemSim",      21:25,               ano),
    TabelaIngressos   = estima_media(d, "IngressosSim",   18:21,            ano),
    TabelaConcluintes = estima_media(d, "ConcluintesSim", 21:25,               ano),
    TabelaCLT         = estima_media(d, "CLTSim",         21:27,               ano),
    TabelaRenda       = estima_media(d, "Renda",          21:27,               ano),
    TabelaRR          = estima_quantis(d, 21:27, ano)
  )
  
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
# Um data.frame por indicador, com PNADC + PNAD antiga e UF + Região + Brasil.

indicadores <- list(
  list(tabela = "TabelaEM",          valor = "EM",          candidatas = c("EMEM", "EMEMSim")),
  list(tabela = "TabelaNemNem",      valor = "NemNem",      candidatas = "NemNemSim"),
  list(tabela = "TabelaIngressos",   valor = "Ingressos",   candidatas = "IngressosSim"),
  list(tabela = "TabelaConcluintes", valor = "Concluintes", candidatas = "ConcluintesSim"),
  list(tabela = "TabelaCLT",         valor = "CLT",         candidatas = "CLTSim"),
  list(tabela = "TabelaRenda",       valor = "Renda",       candidatas = c("Renda", "VD4019")),
  list(tabela = "TabelaRR",          valor = "Razao",       candidatas = "Razao"))

for (i in indicadores) {
  tab <- bind_rows(
    unifica_niveis(res_pnadc, i$tabela, i$candidatas, i$valor, "PNADC"),
    unifica_niveis(res_antiga, i$tabela, i$candidatas, i$valor, "PNAD")) %>%
    arrange(Ano, Nivel, Local, Age, Sexo)
  
  # TabelaEM junta todas as idades (idade_min_em ou mais): Age não se aplica
  if (i$tabela == "TabelaEM") tab$Age <- NA_real_
  
  assign(i$tabela, tab)
}

tabelas_mercado <- vapply(indicadores, function(i) i$tabela, character(1))

save(list = tabelas_mercado, file = "Base Mercado de Trabalho 2007-2024.RData")
