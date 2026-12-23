# =============================================================================
# 02_limpeza.R — Monta a base analítica: uma linha por município e ano
#
# Lê os arquivos de data/ gerados pelo 01_download.R e salva:
#   - data/base_final.csv / data/base_final.rds
# =============================================================================

library(dplyr); library(readr); library(stringr)

# Lê sempre os códigos de município como texto (senão o zero à esquerda some)
ler <- function(arq) read_csv(arq, col_types = cols(cod6 = "c", cod7 = "c", .default = col_guess()),
                              show_col_types = FALSE)

icsap     <- ler("data/icsap_municipio.csv")   # cod6, ano, internacoes, icsap
pop       <- ler("data/populacao_rs.csv")      # cod6, municipio, populacao (Censo 2022)
pib       <- ler("data/pib_rs.csv")            # cod6, pib_per_capita (2023)
leitos    <- ler("data/leitos_rs.csv")         # cod6, leitos_sus (só municípios com leito)
cobertura <- ler("data/cobertura_aps_rs.csv")  # cod6, ano, equipes, cobertura

# --- 1. Junta tudo -----------------------------------------------------------
base <- icsap |>
  left_join(select(pop, cod6, cod7, municipio, populacao), by = "cod6") |>
  left_join(select(pib, cod6, pib_per_capita), by = "cod6") |>
  left_join(leitos, by = "cod6") |>
  left_join(select(cobertura, -municipio_egestor), by = c("cod6", "ano")) |>
  mutate(
    municipio  = str_remove(municipio, " - RS$"),
    leitos_sus = coalesce(leitos_sus, 0)          # sem leito SUS = zero
  )

# --- 2. Indicadores ----------------------------------------------------------
base <- base |>
  mutate(
    taxa_icsap_10mil  = icsap / populacao * 1e4,          # ICSAP por 10 mil hab.
    prop_icsap        = icsap / internacoes * 100,        # % das internações
    equipes_aps       = equipes_esf + equipes_eap,
    equipes_aps_10mil = equipes_aps / populacao * 1e4,
    leitos_10mil      = leitos_sus / populacao * 1e4,
    log_pib_pc        = log(pib_per_capita),
    porte = cut(populacao,
                breaks = c(0, 5e3, 2e4, 5e4, 1e5, Inf),
                labels = c("até 5 mil", "5 a 20 mil", "20 a 50 mil",
                           "50 a 100 mil", "mais de 100 mil"),
                right = TRUE),
    # Coronel Pilar e Ivorá aparecem sem nenhuma equipe em dez/2024,
    # depois de terem cobertura acima de 180% em 2023: provável erro de cadastro.
    excluir = cobertura_aps == 0
  ) |>
  relocate(cod6, cod7, municipio, ano, porte, populacao)

# --- 3. Conferências ---------------------------------------------------------
cat("Linhas:", nrow(base), "(esperado: 994 = 497 municípios x 2 anos)\n")
cat("\nValores faltantes por coluna:\n")
print(colSums(is.na(base))[colSums(is.na(base)) > 0])   # deve sair vazio
cat("\nMunicípio-ano marcados para exclusão:\n")
print(filter(base, excluir) |> select(municipio, ano, cobertura_aps))

cat("\nResumo por ano:\n")
print(
  base |>
    group_by(ano) |>
    summarise(
      internacoes       = sum(internacoes),
      icsap             = sum(icsap),
      pct_icsap_rs      = round(icsap / internacoes * 100, 1),
      taxa_mediana_10mil = round(median(taxa_icsap_10mil), 1),
      cobertura_mediana = round(median(cobertura_aps), 1)
    )
)

cat("\nMunicípios por porte:\n"); print(count(filter(base, ano == 2024), porte))

cat("\nMaiores taxas de ICSAP em 2024:\n")
print(base |> filter(ano == 2024) |> arrange(desc(taxa_icsap_10mil)) |>
        select(municipio, populacao, icsap, taxa_icsap_10mil, cobertura_aps) |> head(10))

# --- 4. Salva ----------------------------------------------------------------
write_csv(base, "data/base_final.csv")
saveRDS(base, "data/base_final.rds")
cat("\nBase salva em data/base_final.csv e data/base_final.rds\n")
