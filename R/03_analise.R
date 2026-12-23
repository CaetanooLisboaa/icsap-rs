# =============================================================================
# 03_analise.R — Análise: ICSAP e atenção primária nos municípios do RS
#
# Lê data/base_final.rds (gerada pelo 02_limpeza.R) e gera:
#   figuras/    mapa, dispersão, taxa por porte, principais causas
#   resultados/ tabelas da regressão e lista de municípios prioritários
# =============================================================================

# --- 0. Pacotes --------------------------------------------------------------
pacotes <- c("dplyr", "readr", "stringr", "tidyr", "ggplot2", "scales",
             "MASS", "sandwich", "sf", "geobr")
novos <- pacotes[!pacotes %in% rownames(installed.packages())]
if (length(novos)) install.packages(novos)

library(dplyr); library(readr); library(stringr); library(tidyr)
library(ggplot2); library(scales); library(sf); library(geobr)
# MASS é usado com MASS::glm.nb(), sem library(), porque o MASS tem uma
# função select() que entra em conflito com a do dplyr.

dir.create("figuras", showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)
theme_set(theme_minimal(base_size = 12))

base <- readRDS("data/base_final.rds")
analise <- filter(base, !excluir)          # tira Coronel Pilar e Ivorá em 2024
b24 <- filter(analise, ano == 2024)

# --- 1. Descritivo -----------------------------------------------------------
# 1a. Visão geral do RS
geral <- analise |>
  group_by(ano) |>
  summarise(municipios = n(),
            internacoes = sum(internacoes), icsap = sum(icsap),
            pct_icsap = icsap / internacoes * 100,
            taxa_rs_10mil = icsap / sum(populacao) * 1e4,
            taxa_mediana = median(taxa_icsap_10mil),
            cobertura_mediana = median(cobertura_aps))
print(geral)
write_csv(geral, "resultados/01_visao_geral.csv")

# 1b. Taxa de ICSAP por porte do município
por_porte <- analise |>
  group_by(ano, porte) |>
  summarise(municipios = n(),
            taxa_icsap_10mil = sum(icsap) / sum(populacao) * 1e4,
            cobertura_mediana = median(cobertura_aps),
            .groups = "drop")
print(por_porte)
write_csv(por_porte, "resultados/02_taxa_por_porte.csv")

g_porte <- ggplot(filter(por_porte, ano == 2024),
                  aes(porte, taxa_icsap_10mil)) +
  geom_col(fill = "#2b6c8f") +
  geom_text(aes(label = number(taxa_icsap_10mil, accuracy = 1)), vjust = -0.4) +
  labs(title = "Internações evitáveis por porte do município (RS, 2024)",
       x = "População do município", y = "ICSAP por 10 mil habitantes",
       caption = "Fonte: SIH/SUS, IBGE. Elaboração própria.")
ggsave("figuras/01_taxa_por_porte.png", g_porte, width = 8, height = 5, dpi = 200, bg = "white")

# 1c. Principais causas (grupos da Lista Brasileira) em 2024
#     Reclassifica os CIDs dos microdados para obter o grupo de cada internação.
sih <- readRDS("data/sih_rs_2023_2024.rds") |>
  mutate(DIAG_PRINC = as.character(DIAG_PRINC), ano = as.integer(ANO_CMPT),
         cod6 = str_sub(as.character(MUNIC_RES), 1, 6)) |>
  filter(str_starts(cod6, "43"), ano == 2024)
cids <- sort(unique(sih$DIAG_PRINC))
tab_csap <- csapAIH::csapAIH(cids, arquivo = FALSE) |>
  distinct(cid, .keep_all = TRUE)
causas <- sih |>
  inner_join(tab_csap, by = c("DIAG_PRINC" = "cid")) |>
  filter(csap == "sim") |>
  count(grupo, sort = TRUE, name = "internacoes") |>
  mutate(pct = internacoes / sum(internacoes) * 100)

# Nomes dos grupos, se o pacote fornecer; senão fica o código (g01, g02...)
nomes <- tryCatch(csapAIH::nomesgruposCSAP(), error = function(e) NULL)
if (!is.null(nomes) && length(nomes) >= 19) {
  causas$grupo_nome <- nomes[as.integer(str_remove(causas$grupo, "g"))]
} else {
  causas$grupo_nome <- causas$grupo
}
print(causas)
write_csv(causas, "resultados/03_causas_icsap_2024.csv")

g_causas <- ggplot(head(causas, 10),
                   aes(reorder(str_wrap(grupo_nome, 40), pct), pct)) +
  geom_col(fill = "#2b6c8f") + coord_flip() +
  labs(title = "Principais causas de internação evitável (RS, 2024)",
       x = NULL, y = "% das ICSAP",
       caption = "Fonte: SIH/SUS; Lista Brasileira de ICSAP (Portaria SAS/MS 221/2008).")
ggsave("figuras/02_principais_causas.png", g_causas, width = 9, height = 5.5, dpi = 200, bg = "white")

# --- 2. Mapa -----------------------------------------------------------------
mapa <- read_municipality(code_muni = "RS", year = 2022, showProgress = FALSE) |>
  mutate(cod7 = as.character(code_muni)) |>
  left_join(b24, by = "cod7")

g_mapa <- ggplot(mapa) +
  geom_sf(aes(fill = taxa_icsap_10mil), color = "white", linewidth = 0.05) +
  scale_fill_viridis_c(option = "magma", direction = -1, na.value = "grey85",
                       name = "ICSAP por\n10 mil hab.") +
  labs(title = "Taxa de internações por condições sensíveis à atenção primária",
       subtitle = "Municípios do Rio Grande do Sul, 2024 (em cinza: excluídos)",
       caption = "Fonte: SIH/SUS, IBGE. Elaboração própria.") +
  theme_void()
ggsave("figuras/03_mapa_icsap_2024.png", g_mapa, width = 8, height = 7, dpi = 200, bg = "white")

# --- 3. Cobertura x ICSAP ----------------------------------------------------
g_disp <- ggplot(b24, aes(cobertura_aps, taxa_icsap_10mil)) +
  geom_point(aes(size = populacao), alpha = 0.4, color = "#2b6c8f") +
  geom_smooth(method = "loess", se = TRUE, color = "#c0392b") +
  geom_vline(xintercept = 100, linetype = "dashed") +
  scale_size_continuous(labels = label_number(big.mark = "."), name = "População") +
  labs(title = "Cobertura potencial da APS e internações evitáveis (RS, 2024)",
       x = "Cobertura potencial da APS (%)", y = "ICSAP por 10 mil habitantes",
       caption = "Linha tracejada: 100% de cobertura. Fonte: e-Gestor APS, SIH/SUS.")
ggsave("figuras/04_cobertura_x_icsap.png", g_disp, width = 9, height = 6, dpi = 200, bg = "white")

cat("\nCorrelação de Spearman (2024):\n")
print(cor.test(b24$cobertura_aps, b24$taxa_icsap_10mil, method = "spearman", exact = FALSE))
print(cor.test(b24$equipes_aps_10mil, b24$taxa_icsap_10mil, method = "spearman", exact = FALSE))

# --- 4. Regressão binomial negativa ------------------------------------------
# Contagem de ICSAP, com a população como exposição (offset). Os coeficientes
# exponenciados são razões de taxas (RT): RT = 0,95 significa taxa 5% menor.
analise <- analise |>
  mutate(cobertura_10pp = cobertura_aps_100 / 10,   # efeito de +10 pontos percentuais
         porte = relevel(factor(porte), ref = "5 a 20 mil"),
         ano = factor(ano))

m1 <- MASS::glm.nb(icsap ~ cobertura_10pp + log_pib_pc + leitos_10mil + porte + ano +
                     offset(log(populacao)), data = analise)
m2 <- MASS::glm.nb(icsap ~ equipes_aps_10mil + log_pib_pc + leitos_10mil + porte + ano +
                     offset(log(populacao)), data = analise)

# Erros-padrão agrupados por município: cada município aparece em 2023 e em
# 2024, então as duas linhas não são observações independentes. Sem esse
# ajuste, os intervalos de confiança ficam estreitos demais.
tabela_rt <- function(m, nome) {
  ep <- sqrt(diag(sandwich::vcovCL(m, cluster = ~cod6)))
  z  <- coef(m) / ep
  tibble(modelo = nome, termo = names(coef(m)),
         rt = exp(coef(m)), ic_inf = exp(coef(m) - 1.96 * ep),
         ic_sup = exp(coef(m) + 1.96 * ep), p = 2 * pnorm(-abs(z))) |>
    filter(termo != "(Intercept)")
}
resultados <- bind_rows(tabela_rt(m1, "M1: cobertura (limitada a 100%)"),
                        tabela_rt(m2, "M2: equipes por 10 mil hab."))
print(resultados, n = Inf)
write_csv(resultados, "resultados/04_regressao_razao_de_taxas.csv")
cat("\nAIC M1:", AIC(m1), "| AIC M2:", AIC(m2), "\n")

# --- 5. Municípios prioritários ----------------------------------------------
# Compara a ICSAP observada com a esperada pelo modelo M1 (dado o perfil do
# município). Razão > 1: mais internações evitáveis do que o esperado.
analise$esperado <- fitted(m1)
prioritarios <- analise |>
  filter(ano == "2024", esperado >= 20) |>   # evita ruído de municípios muito pequenos
  mutate(razao_obs_esp = icsap / esperado) |>
  arrange(desc(razao_obs_esp)) |>
  dplyr::select(municipio, porte, populacao, icsap, esperado, razao_obs_esp,
                taxa_icsap_10mil, cobertura_aps, equipes_aps_10mil) |>
  head(20)
print(prioritarios, n = Inf)
write_csv(prioritarios, "resultados/05_municipios_prioritarios_2024.csv")

cat("\nPronto. Veja as pastas figuras/ e resultados/.\n")
