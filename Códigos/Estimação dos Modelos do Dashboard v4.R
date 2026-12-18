#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Estimação dos modelos do dashboard -------------------------------------------
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-# -
# Estima os modelos simples e múltiplos de todas as variáveis do dashboard
# (versão 4) e salva em "modelos_dashboard_v4.rds", na pasta do dashboard. Ao abrir, o dashboard carrega
# esse arquivo e não precisa estimar nada.
#
# Para não duplicar código, este script executa os blocos de configuração
# ("#| context: setup") do próprio .qmd: os modelos são exatamente os mesmos do
# dashboard.
#
# Rode de novo sempre que mudar as bases ou o código dos modelos. Se esquecer,
# o dashboard percebe (pela assinatura) e volta a estimar os modelos sozinho.
# Ao publicar no Posit Connect Cloud, inclua "modelos_dashboard_v4.rds" entre os
# arquivos publicados.

setwd("D:/Natura IIE/Dashboard")
arquivo_qmd <- "Script v4.qmd"

options(estimando_modelos_dashboard = TRUE)   # o .qmd não tenta carregar o .rds

# Executa os blocos de configuração do .qmd
linhas <- readLines(arquivo_qmd, encoding = "UTF-8", warn = FALSE)
linhas <- sub("\r$", "", linhas)
ini <- grep("^```\\{r\\}", linhas)
fim <- grep("^```\\s*$", linhas)
for (i in ini) {
  f <- fim[fim > i][1]
  bloco <- linhas[(i + 1):(f - 1)]
  if (any(grepl("^#\\|\\s*context:\\s*setup", bloco)))
    eval(parse(text = bloco, encoding = "UTF-8"), envir = globalenv())
}

# Estima todas as variáveis: modelo múltiplo e
# modelo simples
variaveis <- unlist(bases, use.names = FALSE)
inicio <- Sys.time()
for (v in variaveis) {
  t0 <- Sys.time()
  r <- modelo_multiplo(v)
  s <- modelo_simples(v)
  message(sprintf("%-18s %5.1f s  %s", v, as.numeric(Sys.time() - t0, units = "secs"),
                  if (is.null(r$erro)) r$tipo else paste("ERRO:", r$erro)))
  if (!is.null(s$erro)) message("                   simples: ERRO: ", s$erro)
}

salva_modelos()
options(estimando_modelos_dashboard = NULL)

message("\nModelos salvos em ", normalizePath(arq_modelos), " (",
        round(file.size(arq_modelos) / 1024^2, 1), " MB) em ",
        round(as.numeric(Sys.time() - inicio, units = "mins"), 1), " minutos.")
