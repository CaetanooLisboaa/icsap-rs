# =============================================================================
# 01_download.R — Coleta dos dados do projeto ICSAP no RS
# Internações por Condições Sensíveis à Atenção Primária x cobertura da APS
#
# Gera, na pasta data/:
#   - sih_rs_2023_2024.rds   microdados de internação (SIH-RD), RS, 2023-2024
#   - icsap_municipio.csv    contagens de ICSAP e internações por município/ano
#   - populacao_rs.csv       população residente (Censo 2022)
#   - pib_rs.csv             PIB e PIB per capita municipal
#   - leitos_rs.csv          leitos SUS por município (CNES-LT, dez/2024)
#   - cobertura_aps_rs.csv   cobertura potencial da APS (e-Gestor, dez/2023 e dez/2024)
#
# Como rodar: abra o projeto no RStudio e execute o arquivo inteiro.
# A primeira execução demora (são 24 arquivos mensais do SIH).
# =============================================================================

# --- 0. Pacotes --------------------------------------------------------------
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
# microdatasus agora está no CRAN: o binário do CRAN não exige Rtools no Windows
# (a instalação pelo GitHub exige, e é isso que costuma dar erro).
cran <- c("dplyr", "readr", "readxl", "stringr", "sidrar", "microdatasus")
novos <- cran[!cran %in% rownames(installed.packages())]
if (length(novos)) install.packages(novos)
if (!requireNamespace("csapAIH", quietly = TRUE)) {
  # tenta o CRAN; se não houver, instala do GitHub do autor
  try(install.packages("csapAIH"), silent = TRUE)
  if (!requireNamespace("csapAIH", quietly = TRUE)) remotes::install_github("fulvionedel/csapAIH")
}

library(dplyr); library(readr); library(readxl); library(stringr)
library(microdatasus); library(csapAIH); library(sidrar)

dir.create("data", showWarnings = FALSE)
ANO_INI <- 2023
ANO_FIM <- 2024

# --- 1. Internações hospitalares do SUS (SIH-RD) -----------------------------
arq_sih <- "data/sih_rs_2023_2024.rds"
if (!file.exists(arq_sih)) {
  sih <- fetch_datasus(
    year_start = ANO_INI, month_start = 1,
    year_end   = ANO_FIM, month_end   = 12,
    uf = "RS", information_system = "SIH-RD",
    vars = c("MUNIC_RES", "ANO_CMPT", "MES_CMPT", "DIAG_PRINC",
             "IDADE", "COD_IDADE", "SEXO", "VAL_TOT", "MORTE")
  )
  saveRDS(sih, arq_sih)
} else {
  sih <- readRDS(arq_sih)
}
cat("Internações baixadas:", nrow(sih), "\n")

# --- 2. Classificação ICSAP (Lista Brasileira, Portaria SAS/MS 221/2008) -----
# csapAIH() recebe o vetor de CID-10 do diagnóstico principal e devolve uma
# tabela (uma linha por CID) com as colunas "csap" e "grupo".
# O csapAIH() descarta alguns registros, então classificamos cada CID distinto
# uma vez e juntamos pelo código.
cids <- sort(unique(as.character(sih$DIAG_PRINC)))
tab_csap <- csapAIH(cids, arquivo = FALSE) |>
  distinct(cid, .keep_all = TRUE) |>
  rename(grupo_csap = grupo)

sih <- sih |>
  select(-any_of(c("csap", "grupo_csap", "eh_icsap"))) |>
  mutate(DIAG_PRINC = as.character(DIAG_PRINC)) |>
  left_join(tab_csap, by = c("DIAG_PRINC" = "cid"))

cat("\nCIDs distintos:", length(cids), "| classificados:", nrow(tab_csap), "\n")
cat("Internações sem classificação:", sum(is.na(sih$csap)), "\n")
print(head(sort(table(sih$DIAG_PRINC[is.na(sih$csap)]), decreasing = TRUE), 10))

sih$eh_icsap <- sih$csap %in% "sim"
cat("\nConferência da classificação ICSAP:\n"); print(table(sih$csap, useNA = "ifany"))

icsap_mun <- sih |>
  mutate(cod6 = str_sub(as.character(MUNIC_RES), 1, 6),
         ano  = as.integer(ANO_CMPT)) |>
  filter(str_starts(cod6, "43")) |>              # só residentes no RS
  group_by(cod6, ano) |>
  summarise(internacoes = n(),
            icsap       = sum(eh_icsap, na.rm = TRUE),
            .groups = "drop")
write_csv(icsap_mun, "data/icsap_municipio.csv")
cat("\nMunicípios com dados:", n_distinct(icsap_mun$cod6), "(o RS tem 497)\n")

# --- 3. População (Censo 2022, SIDRA tabela 4709) ----------------------------
pop <- get_sidra(api = "/t/4709/n6/in%20n3%2043/v/93/p/all")
pop <- pop |>
  transmute(cod7 = `Município (Código)`, municipio = `Município`,
            populacao = Valor, cod6 = str_sub(cod7, 1, 6))
write_csv(pop, "data/populacao_rs.csv")

# --- 4. PIB municipal (SIDRA tabela 5938) ------------------------------------
# v/37 = PIB a preços correntes (mil reais). Último ano disponível.
pib <- get_sidra(api = "/t/5938/n6/in%20n3%2043/v/37/p/last%201")
pib <- pib |>
  transmute(cod7 = `Município (Código)`, ano_pib = as.integer(`Ano`),
            pib_mil_reais = Valor, cod6 = str_sub(cod7, 1, 6)) |>
  left_join(select(pop, cod6, populacao), by = "cod6") |>
  mutate(pib_per_capita = pib_mil_reais * 1000 / populacao)
write_csv(pib, "data/pib_rs.csv")

# --- 5. Leitos SUS (CNES-LT, competência dez/2024) ---------------------------
lt <- fetch_datasus(year_start = ANO_FIM, month_start = 12,
                    year_end = ANO_FIM, month_end = 12,
                    uf = "RS", information_system = "CNES-LT")
leitos <- lt |>
  mutate(cod6 = str_sub(as.character(CODUFMUN), 1, 6)) |>
  group_by(cod6) |>
  summarise(leitos_sus = sum(as.numeric(QT_SUS), na.rm = TRUE), .groups = "drop")
write_csv(leitos, "data/leitos_rs.csv")

# --- 6. Cobertura potencial da APS (e-Gestor) --------------------------------
# Baixada à mão em egestorab.saude.gov.br > Cobertura Potencial da APS
# (nível município, RS, competência dez/2023 e dez/2024) e salva em data/ como:
#   cobertura_aps_rs_2023.xlsx e cobertura_aps_rs_2024.xlsx
arqs_cob <- list.files("data", pattern = "cobertura.*\\.xlsx$", full.names = TRUE)
print(arqs_cob)
stopifnot(length(arqs_cob) == 2)

num_br <- function(x) as.numeric(str_replace(str_remove(x, "%"), ",", "."))

cobertura <- lapply(arqs_cob, read_excel, col_types = "text") |>
  bind_rows() |>
  transmute(
    cod6              = `Código IBGE`,
    ano               = as.integer(str_sub(`Comp. CNES`, 4, 7)),
    municipio_egestor = `Município`,
    equipes_esf       = as.numeric(`Qt. eSF`),
    equipes_eap       = as.numeric(`Qt. eAP 20hs`) + as.numeric(`Qt. eAP 30hs`),
    capacidade        = as.numeric(`Qt. capacidade da equipe`),
    cobertura_aps     = num_br(`Cobertura APS`),       # pode passar de 100%
    cobertura_aps_100 = pmin(cobertura_aps, 100)       # limitada a 100%
  )
write_csv(cobertura, "data/cobertura_aps_rs.csv")

cat("\nCobertura APS: municípios por ano\n"); print(count(cobertura, ano))
cat("Municípios com cobertura acima de 100%:\n"); print(count(filter(cobertura, cobertura_aps > 100), ano))
cat("Municípios com cobertura zero (conferir):\n"); print(filter(cobertura, cobertura_aps == 0))

cat("\nPronto. Arquivos em data/:\n"); print(list.files("data"))
