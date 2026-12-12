# ============================================================
# Finanças Empíricas II – Redes de spreads soberanos EMBI
# Correlações, árvore geradora mínima (MST), centralidades,
# comunidades, inferência bootstrap e dinâmica temporal
# ============================================================
# Dados: séries diárias EMBI de países latino-americanos. Entram na análise os países
# do dicionário (seção 2) que existirem na planilha; os ausentes são informados e ignorados.
# Os índices compostos Global e Latin (e o VIX) são excluídos da rede
# para evitar misturar agregados com seus próprios países componentes.
# A análise usa variações diárias dos spreads em pontos-base (bps),
# não retornos percentuais de preços.
# Entrada padrão: arquivo EMBI_8-nov-26.xlsx na pasta indicada abaixo.
# Saídas: subpasta aula4_embi junto à planilha.
# Figuras 1 e 2 (séries dos spreads e das variações diárias) saem em três painéis:
# A = América do Sul, B = América Central e do Norte, C = países de alto spread.
# A seção 11 analisa correlações e spillovers (Diebold e Yilmaz, 2012) dentro de
# cada grupo e entre os dois grupos; a Figura 8 é a matriz FEVD generalizada.
# O VAR dos spillovers controla o risco global pela variação diária do VIX (exógena).
# A crise financeira de 2007-2009 é um período próprio e aparece sombreada nas figuras com eixo de tempo.
# ------------------------------------------------------------
# 1. Pacotes e parâmetros
# ------------------------------------------------------------
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(zoo)
  library(igraph)
  library(xtable)
  library(quadprog)
  library(ggrepel)
  library(patchwork)
  library(dendextend)
})

set.seed(123)
t_inicio <- Sys.time()

arquivo  <- "D:/fabio/OneDrive/FGV/Finanças Empíricas II/Projeto Finanças Empíricas II/EMBI_8-nov-26.xlsx"
dir_out  <- file.path(dirname(arquivo), "aula4_embi")
if (!dir.exists(dir_out)) dir.create(dir_out, recursive = TRUE)

# Amostra e períodos. A crise financeira de 2007-2009 é o primeiro período: vai da primeira data da
# amostra até crise_fim (30/06/2009, fim da recessão nos EUA pela datação do NBER). Os demais períodos
# são delimitados por cortes: [crise_fim + 1, 2020-01-01), [2020-01-01, 2022-01-01), [2022-01-01, fim].
data_inicio <- as.Date(NA)             # primeira data usada na análise; NA = desde a primeira observação da planilha
crise_fim   <- as.Date("2009-06-30")   # último dia da crise financeira; NA = sem período de crise
cortes      <- as.Date(c("2020-01-01", "2022-01-01"))
frac_limiar <- 0.25    # market graph: fração das arestas mais fortes (limiar theta = quantil 75% da amostra completa)
alpha_sig   <- 0.05    # FDR (Benjamini-Hochberg) para as arestas da rede de correlações parciais
phi_katz    <- 0.75    # Katz-Bonacich: a = phi / lambda_max (phi < 1 garante convergência)
B_boot      <- 1000    # réplicas do bootstrap em blocos
bloco_boot  <- 20      # comprimento do bloco (dias)
B_nulo      <- 1000    # redes nulas (Erdős-Rényi e modelo de configuração)
janela      <- 250     # janela móvel (~1 ano útil)
passo       <- 5       # passo da janela móvel (dias)
# Painel C das Figuras 1 e 2: países de alto spread (ficam fora dos painéis A e B)
alto_spread  <- c("ARG", "ECU", "VEN", "GTM")
painel_c_log <- TRUE   # Figura 1, Painel C: eixo vertical em escala logarítmica
# Spillovers (Diebold e Yilmaz, 2012): VAR(p) nas variações diárias e FEVD generalizada
var_p       <- NA      # defasagens do VAR; NA = escolher por BIC (amostra completa) até var_p_max
var_p_max   <- 5
var_H       <- 10      # horizonte da decomposição da variância do erro de previsão (dias)
var_p_roll  <- 1       # defasagens nas janelas móveis (janelas curtas não comportam mais)
B_spill     <- 500     # réplicas do bootstrap em blocos (correlações e spillovers por grupo)
vix_controle <- TRUE   # controla o risco global no VAR: variação diária do VIX, contemporânea e defasada, como variável exógena
vix_coluna   <- "VIX"  # nome da coluna do VIX na planilha
fora_fig8   <- c("ARG", "VEN")   # países excluídos da Figura 8 (matriz FEVD generalizada)
modo_teste  <- FALSE
if (modo_teste) { B_boot <- 50; B_nulo <- 50; B_spill <- 50; passo <- 50 }

# Idioma das figuras: "pt" (padrão) ou "en" (arquivos com sufixo _en)
idioma <- Sys.getenv("AULA_IDIOMA", unset = "pt")
tr     <- function(pt, en) if (idioma == "en") en else pt
suf    <- if (idioma == "en") "_en" else ""
fig    <- function(nome) file.path(dir_out, paste0(nome, suf, ".png"))
tema <- theme_minimal(base_size = 12) + theme(legend.position = "bottom", plot.title = element_text(face = "bold"), strip.text = element_text(size = 10))

# ------------------------------------------------------------
# 2. Leitura do Excel e preparação dos spreads soberanos
# ------------------------------------------------------------
cat("\n========== LEITURA E LIMPEZA DOS DADOS EMBI ==========\n")
dados_brutos <- read_excel(arquivo, col_names = TRUE, na = c("", "NA"), .name_repair = "minimal")
if ("Date" %in% names(dados_brutos) && !"Data" %in% names(dados_brutos)) names(dados_brutos)[names(dados_brutos) == "Date"] <- "Data"
if (is.numeric(dados_brutos$Data)) {
  dados_brutos$Data <- as.Date(dados_brutos$Data, origin = "1899-12-30")
} else if (!inherits(dados_brutos$Data, "Date")) {
  dados_brutos$Data <- as.Date(dados_brutos$Data)
}

# Países individuais e sub-região geográfica. Os três índices compostos
# presentes no Excel não entram na matriz de correlação entre países.
dicionario <- tribble(
  ~Codigo,                 ~Sigla, ~Nome,                         ~Grupo,
  "Argentina",             "ARG",  "Argentina",                  "South America",
  "Bolivia",               "BOL",  "Bolivia",                    "South America",
  "Brazil",                "BRA",  "Brazil",                     "South America",
  "Chile",                 "CHL",  "Chile",                      "South America",
  "Colombia",              "COL",  "Colombia",                   "South America",
  "Costa Rica",            "CRI",  "Costa Rica",                 "Central and North America",
  "Dominican Republic",    "DOM",  "Dominican Republic",         "Central and North America",
  "Ecuador",               "ECU",  "Ecuador",                    "South America",
  "El Salvador",           "SLV",  "El Salvador",                "Central and North America",
  "Guatemala",             "GTM",  "Guatemala",                  "Central and North America",
  "Honduras",              "HND",  "Honduras",                   "Central and North America",
  "Mexico",                "MEX",  "Mexico",                     "Central and North America",
  "Panama",                "PAN",  "Panama",                     "Central and North America",
  "Paraguay",              "PRY",  "Paraguay",                   "South America",
  "Peru",                  "PER",  "Peru",                       "South America",
  "Uruguay",               "URY",  "Uruguay",                    "South America",
  "Venezuela",             "VEN",  "Venezuela",                  "South America"
)
dicionario$Grupo <- factor(dicionario$Grupo, levels = c("South America", "Central and North America"))
# Usa os países do dicionário presentes na planilha; os ausentes são listados e ficam fora da análise.
stopifnot("Data" %in% names(dados_brutos))
ausentes <- setdiff(dicionario$Codigo, names(dados_brutos))
cat("Colunas da planilha fora da análise:", paste(setdiff(names(dados_brutos), c("Data", dicionario$Codigo)), collapse = ", "), "\n")
if (length(ausentes) > 0) {
  cat("Países do dicionário ausentes da planilha (ignorados):", paste(ausentes, collapse = ", "), "\n")
  dicionario <- dicionario[dicionario$Codigo %in% names(dados_brutos), ]
}
if (nrow(dicionario) < 3) stop("A planilha tem menos de três países do dicionário. Colunas encontradas: ", paste(names(dados_brutos), collapse = ", "), call. = FALSE)
if (length(unique(dicionario$Grupo)) < 2) stop("A análise por grupo exige países nos dois grupos (South America e Central and North America).", call. = FALSE)
dados <- dados_brutos %>%
  select(Data, all_of(dicionario$Codigo)) %>%
  mutate(across(-Data, as.numeric)) %>%
  arrange(Data)
stopifnot(!anyNA(dados$Data), !anyDuplicated(dados$Data))
log_limpeza <- tibble(Etapa = "Leitura do Excel (séries diárias de spreads)", Linhas = nrow(dados), Series = ncol(dados) - 1)

if (!is.na(data_inicio)) {
  dados <- dados %>% filter(Data >= data_inicio)
  log_limpeza <- add_row(log_limpeza, Etapa = paste("Início da amostra em", format(data_inicio)), Linhas = nrow(dados), Series = ncol(dados) - 1)
}
# Mantém apenas datas com observações para todos os países e remove datas
# em que nenhum spread mudou (por exemplo, fins de semana sem atualização).
n_antes <- nrow(dados)
dados <- tidyr::drop_na(dados)
log_limpeza <- add_row(log_limpeza, Etapa = "Remoção de datas com valores ausentes", Linhas = nrow(dados), Series = ncol(dados) - 1)
mat <- as.matrix(dados[, -1])
iguais <- mat[-1, , drop = FALSE] == mat[-nrow(mat), , drop = FALSE]
sem_movimento <- c(FALSE, apply(iguais, 1, all))
cat("Datas completas removidas por não haver alteração em nenhum país:", sum(sem_movimento), "\n")
dados <- dados[!sem_movimento, ]
log_limpeza <- add_row(log_limpeza, Etapa = "Remoção de datas sem variação em todos os países", Linhas = nrow(dados), Series = ncol(dados) - 1)
cat("\nRegistro das etapas de limpeza:\n"); print(as.data.frame(log_limpeza))

# VIX (controle do risco global no VAR da seção 11). Zeros e vazios são dias sem pregão nos EUA
# e recebem o último valor observado; depois a série é alinhada às datas mantidas dos spreads.
tem_vix <- vix_controle && vix_coluna %in% names(dados_brutos)
if (vix_controle && !tem_vix) cat("AVISO: coluna", vix_coluna, "não encontrada na planilha; o VAR será estimado sem o controle do VIX.\n")
if (tem_vix) {
  vx <- data.frame(Data = dados_brutos$Data, VIX = as.numeric(dados_brutos[[vix_coluna]])); vx <- vx[order(vx$Data), ]
  vx$VIX[!is.na(vx$VIX) & vx$VIX <= 0] <- NA
  n_vix_falta <- sum(is.na(vx$VIX[match(dados$Data, vx$Data)]))
  vx$VIX <- zoo::na.locf(zoo::na.locf(vx$VIX, na.rm = FALSE), fromLast = TRUE, na.rm = FALSE)
  vix_nivel <- vx$VIX[match(dados$Data, vx$Data)]
  cat(sprintf("VIX: %d das %d datas mantidas não tinham cotação e receberam o último valor observado\n", n_vix_falta, nrow(dados)))
}

renomear <- function(df) {
  cod <- names(df)[-1]
  names(df)[-1] <- dicionario$Sigla[match(cod, dicionario$Codigo)]
  df[, c("Data", dicionario$Sigla)]
}
precos_bal <- renomear(dados)
grupo_de <- setNames(as.character(dicionario$Grupo), dicionario$Sigla)
paises <- names(precos_bal)[-1]
nb <- length(paises)
cat(sprintf("\nPainel EMBI: %d datas x %d países (%s a %s)\n", nrow(precos_bal), nb,
            format(min(precos_bal$Data)), format(max(precos_bal$Data))))

cores_grupo <- c("Central and North America" = "red", "South America" = "blue")
cores_plot <- cores_grupo
grupos_en <- c("South America" = "South America", "Central and North America" = "Central and North America")
traduz_grupo <- function(x) as.character(x)
tema <- theme_minimal(base_size = 12) + theme(legend.position = "bottom", plot.title = element_text(face = "bold"), strip.text = element_text(size = 10))
com_grupo <- function(df) df %>% mutate(Grupo = factor(Grupo, levels = names(cores_plot)))
ordem_paises <- dicionario$Sigla[order(dicionario$Grupo)]        # países agrupados por sub-região (ordem alfabética dentro do grupo)
sig_grupo    <- c("South America" = "SA", "Central and North America" = "CNA")   # códigos curtos dos dois grupos
grupo_int <- as.integer(factor(grupo_de[paises], levels = names(cores_grupo)))
names(grupo_int) <- paises

# ------------------------------------------------------------
# 3. Variações diárias, períodos e matrizes de correlação
# ------------------------------------------------------------
cat("\n========== VARIAÇÕES DOS SPREADS, PERÍODOS E CORRELAÇÕES ==========\n")
# Values in the workbook are percentage points (e.g. 3.5 = 350 bps); scale first differences to basis points.
ret_bal <- precos_bal %>% mutate(across(-Data, ~ 100 * c(NA_real_, diff(.x)))) %>% slice(-1)
datas   <- ret_bal$Data
R_all   <- as.matrix(ret_bal[, -1])
n_ret   <- nrow(R_all)
Z_vix   <- if (tem_vix) matrix(diff(vix_nivel), ncol = 1, dimnames = list(NULL, "dVIX")) else NULL   # variação diária do VIX (pontos), nas mesmas datas
zsub    <- function(i) if (is.null(Z_vix)) NULL else Z_vix[i, , drop = FALSE]
# Períodos: P1 = crise financeira (até crise_fim) e, em seguida, os intervalos delimitados por cortes.
# Intervalos sem observações são descartados, e os códigos P1, P2, ... seguem a ordem do tempo.
lim_per   <- sort(unique(c(if (!is.na(crise_fim)) crise_fim + 1, cortes)))
int_per   <- findInterval(datas, lim_per) + 1
ids_per   <- sort(unique(int_per))
periodos  <- paste0("P", seq_along(ids_per))
periodo_de <- function(d) periodos[match(findInterval(d, lim_per) + 1, ids_per)]      # período de uma data qualquer
selecoes  <- c(list(Completa = rep(TRUE, n_ret)), lapply(setNames(periodos, periodos), function(k) periodo_de(datas) == k))
tem_crise <- !is.na(crise_fim) && min(datas) <= crise_fim                             # se houver crise na amostra, ela é o P1
if (any(sapply(selecoes, sum) < 60)) stop("Há período com menos de 60 observações; ajuste data_inicio, crise_fim ou cortes.", call. = FALSE)
# Rótulos com as datas efetivas de cada período (mês/ano da primeira e da última observação)
mes_ano   <- function(d) format(d, "%m/%Y")
faixa_per <- sapply(selecoes, function(s) c(mes_ano(min(datas[s])), mes_ano(max(datas[s]))))
rot_per   <- setNames(sprintf(tr("%s a %s", "%s to %s"), faixa_per[1, ], faixa_per[2, ]), names(selecoes))
rot_per_eixo <- setNames(sprintf(tr("%s a\n%s", "%s to\n%s"), faixa_per[1, ], faixa_per[2, ]), names(selecoes))     # versão em duas linhas para eixos
if (tem_crise) { rot_per_eixo["P1"] <- paste0(tr("Crise\n", "Crisis\n"), rot_per_eixo["P1"]); rot_per["P1"] <- sprintf(tr("Crise financeira (%s)", "Financial crisis (%s)"), rot_per["P1"]) }
rot_per_eixo["Completa"] <- tr("Amostra\ncompleta", "Full\nsample")
rot_per["Completa"] <- sprintf(tr("Amostra completa (%s)", "Full sample (%s)"), rot_per["Completa"])
cat("Períodos:\n"); print(data.frame(Periodo = names(selecoes), Rotulo = unname(rot_per), Dias = sapply(selecoes, sum), row.names = NULL))
# Faixa sombreada da crise financeira nas figuras com eixo de tempo (ymin = 0 em eixo logarítmico)
crise_x <- if (tem_crise) c(min(precos_bal$Data), crise_fim) else NULL
faixa_crise <- function(ymin = -Inf) if (tem_crise) annotate("rect", xmin = crise_x[1], xmax = crise_x[2], ymin = ymin, ymax = Inf, fill = "grey55", alpha = 0.22) else NULL
nota_crise  <- if (tem_crise) sprintf(tr("Faixa cinza: crise financeira de 2007-2009 (%s a %s)", "Grey band: 2007-2009 financial crisis (%s to %s)"), format(crise_x[1], "%d/%m/%Y"), format(crise_x[2], "%d/%m/%Y")) else NULL

# Figuras 1 e 2: séries diárias em três painéis. Os países de alto spread (Painel C)
# não entram nos painéis A e B, para que a escala desses painéis não seja dominada por eles.
if (!all(alto_spread %in% paises)) cat("Países de alto spread ausentes da planilha (ignorados):", paste(setdiff(alto_spread, paises), collapse = ", "), "\n")
alto_spread <- intersect(alto_spread, paises)
painel_de <- setNames(ifelse(paises %in% alto_spread, "C", ifelse(grupo_de[paises] == "South America", "A", "B")), paises)
rot_painel <- c(A = tr("Painel A: América do Sul", "Panel A: South America"),
                B = tr("Painel B: América Central e do Norte", "Panel B: Central and North America"),
                C = sprintf(tr("Painel C: países de alto spread (%s)", "Panel C: High Spread Countries (%s)"), paste(dicionario$Nome[match(alto_spread, dicionario$Sigla)], collapse = ", ")))
cat("\nPainéis das Figuras 1 e 2:\n"); print(split(names(painel_de), painel_de))
# Paleta categórica de 8 matizes (ordem fixa, distinguível em daltonismo); acima de 8 países por painel, repete com linha tracejada
pal_paises <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
fmt_num <- function(x) format(x, big.mark = tr(".", ","), decimal.mark = tr(",", "."), scientific = FALSE, trim = TRUE)
tema_serie <- tema + theme(legend.position = "right", legend.title = element_blank(), panel.grid.minor = element_blank(),
                           plot.title = element_text(face = "bold", size = 11), plot.subtitle = element_text(size = 9, color = "grey35"))
niveis_longo <- precos_bal %>% pivot_longer(-Data, names_to = "Pais", values_to = "Spread") %>% mutate(Spread = 100 * Spread, Painel = painel_de[Pais])   # bps
variacoes_longo <- ret_bal %>% pivot_longer(-Data, names_to = "Pais", values_to = "Variacao") %>% mutate(Painel = painel_de[Pais])

# Figura 1: nível dos spreads (bps); uma linha por país, rótulo no fim da série
painel_niveis <- function(k) {
  d <- niveis_longo %>% filter(Painel == k) %>% mutate(Pais = factor(Pais, levels = names(painel_de)[painel_de == k]))
  n_k <- nlevels(d$Pais); usa_log <- k == "C" && painel_c_log
  g <- ggplot(d, aes(Data, Spread, color = Pais, linetype = Pais)) + faixa_crise(if (usa_log) 0 else -Inf) + geom_line(linewidth = 0.55) +
    geom_text_repel(data = d %>% group_by(Pais) %>% slice_max(Data, n = 1) %>% ungroup(), aes(label = Pais), color = "grey20", size = 2.8,
                    direction = "y", hjust = 0, nudge_x = 25, box.padding = 0.12, force = 2, max.overlaps = Inf, seed = 1,
                    segment.color = "grey70", segment.size = 0.3, min.segment.length = 0, show.legend = FALSE) +
    scale_color_manual(values = setNames(rep_len(pal_paises, n_k), levels(d$Pais))) +
    scale_linetype_manual(values = setNames(c("solid", "dashed", "dotted")[(seq_len(n_k) - 1) %/% length(pal_paises) + 1], levels(d$Pais))) +
    scale_x_date(expand = expansion(mult = c(0.01, 0.07))) +
    labs(title = rot_painel[k], subtitle = if (usa_log) tr("Escala logarítmica", "Logarithmic scale") else NULL, x = NULL, y = tr("Spread (bps)", "Spread (bps)")) + tema_serie
  if (usa_log) g + scale_y_log10(labels = fmt_num) else g + scale_y_continuous(labels = fmt_num)
}
paineis_ok <- c("A", "B", "C")[c("A", "B", "C") %in% painel_de]            # painéis com ao menos um país
g_fig1 <- wrap_plots(lapply(paineis_ok, painel_niveis), ncol = 1) +
  plot_annotation(title = tr("Figura 1: spreads soberanos EMBI (bps)", "Figure 1: EMBI sovereign spreads (bps)"), caption = nota_crise,
                  theme = theme(plot.title = element_text(face = "bold", size = 13), plot.caption = element_text(size = 9, color = "grey35", hjust = 0)))
ggsave(fig("fig1_spreads_niveis"), g_fig1, width = 11, height = 4 * length(paineis_ok), dpi = 150, bg = "white")

# Figura 2: variações diárias dos spreads (bps); um quadro por país. Eixo vertical comum nos
# painéis A e B (volatilidades comparáveis) e livre no Painel C (ordens de grandeza diferentes).
painel_variacoes <- function(k, ncol_k = 4) {
  d <- variacoes_longo %>% filter(Painel == k) %>% mutate(Pais = factor(Pais, levels = names(painel_de)[painel_de == k]))
  ggplot(d, aes(Data, Variacao)) + faixa_crise() + geom_hline(yintercept = 0, color = "grey75", linewidth = 0.3) + geom_line(color = pal_paises[1], linewidth = 0.3) +
    facet_wrap(~ Pais, ncol = ncol_k, scales = if (k == "C") "free_y" else "fixed") +
    scale_y_continuous(labels = fmt_num) +
    labs(title = rot_painel[k], subtitle = if (k == "C") tr("Eixo vertical próprio de cada país", "Each country on its own vertical axis") else tr("Eixo vertical comum", "Common vertical axis"),
         x = NULL, y = tr("Variação diária (bps)", "Daily change (bps)")) + tema_serie + theme(axis.text.x = element_text(size = 7))
}
linhas_painel <- sapply(paineis_ok, function(k) ceiling(sum(painel_de == k) / 4))
g_fig2 <- wrap_plots(lapply(paineis_ok, painel_variacoes), ncol = 1, heights = linhas_painel) +
  plot_annotation(title = tr("Figura 2: variações diárias dos spreads EMBI (bps)", "Figure 2: daily changes in EMBI spreads (bps)"), caption = nota_crise,
                  theme = theme(plot.title = element_text(face = "bold", size = 13), plot.caption = element_text(size = 9, color = "grey35", hjust = 0)))
ggsave(fig("fig2_spreads_variacoes"), g_fig2, width = 12, height = 2.3 * sum(linhas_painel) + 1.5, dpi = 150, bg = "white")

# Exclui de todas as redes os países cuja série não varia (desvio-padrão zero)
# em ao menos um período e informa quais foram removidos.
constantes_por_periodo <- lapply(names(selecoes), function(k) {
  s <- selecoes[[k]]
  desvios <- apply(R_all[s, , drop = FALSE], 2, sd)
  names(desvios)[!is.finite(desvios) | desvios <= sqrt(.Machine$double.eps)]
})
names(constantes_por_periodo) <- names(selecoes)
constantes <- sort(unique(unlist(constantes_por_periodo, use.names = FALSE)))
if (length(constantes) > 0) {
  cat("Séries com desvio-padrão zero ou indefinido por período:\n")
  print(constantes_por_periodo)
  cat("Excluídas de todas as redes para manter os mesmos nós:", paste(constantes, collapse = ", "), "\n")
  paises <- setdiff(paises, constantes)
  R_all <- R_all[, paises, drop = FALSE]
  nb <- length(paises)
  grupo_de <- grupo_de[paises]
  grupo_int <- setNames(as.integer(factor(grupo_de, levels = names(cores_grupo))), paises)
  ordem_paises <- ordem_paises[ordem_paises %in% paises]
}
if (nb < 3) stop("Menos de três países têm variação suficiente para estimar as redes.")


correlacoes <- lapply(selecoes, function(s) cor(R_all[s, ]))
distancias  <- lapply(correlacoes, function(C) sqrt(2 * (1 - C)))        # distância de Mantegna (1999)
C_full <- correlacoes$Completa
theta  <- unname(quantile(C_full[lower.tri(C_full)], 1 - frac_limiar))  # limiar do market graph
cat(sprintf("Limiar do market graph (quantil %.0f%% das correlações da amostra completa): theta = %.3f\n", 100 * (1 - frac_limiar), theta))

# Descritivas das correlações por período
descr_per <- bind_rows(lapply(names(selecoes), function(k) {
  s <- selecoes[[k]]; C <- correlacoes[[k]]; v <- C[lower.tri(C)]
  ev <- eigen(C, symmetric = TRUE, only.values = TRUE)$values
  tibble(Periodo = k, Inicio = min(datas[s]), Fim = max(datas[s]), Dias = sum(s),
         Rho_medio = mean(v), Rho_mediana = median(v), Rho_dp = sd(v), Rho_min = min(v), Rho_max = max(v),
         Prop_acima_theta = mean(v >= theta), Lambda1_share = ev[1] / nb, Lambda2_share = ev[2] / nb,
         Vol_media = mean(apply(R_all[s, ], 2, sd)))
}))
cat("\nCorrelações por período:\n"); print(as.data.frame(descr_per %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# Correlação média por bloco (grupo i x grupo j), por período
blocos_cor <- bind_rows(lapply(names(selecoes), function(k) {
  C <- correlacoes[[k]]
  expand.grid(Gi = names(cores_grupo), Gj = names(cores_grupo), stringsAsFactors = FALSE) %>%
    rowwise() %>%
    mutate(Periodo = k,
           Rho = { bi <- paises[grupo_de[paises] == Gi]; bj <- paises[grupo_de[paises] == Gj]
                   M <- C[bi, bj, drop = FALSE]; if (Gi == Gj) mean(M[lower.tri(M)]) else mean(M) }) %>%
    ungroup()
}))
cat("\nCorrelação média por bloco (amostra completa):\n")
print(blocos_cor %>% filter(Periodo == "Completa") %>% select(-Periodo) %>%
        pivot_wider(names_from = Gj, values_from = Rho) %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>% as.data.frame())

# Figura: mapa de calor da matriz de correlação (amostra completa), paises ordenados por grupo
cor_longa <- as.data.frame(as.table(C_full)) %>% setNames(c("Bi", "Bj", "Rho")) %>%
  mutate(Bi = factor(Bi, levels = rev(ordem_paises)), Bj = factor(Bj, levels = ordem_paises))
g_heat <- ggplot(cor_longa, aes(Bj, Bi, fill = Rho)) + geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Rho)), size = 2.2) +
  scale_fill_gradient(low = "#fdf2e9", high = "#c0392b", limits = c(min(C_full[lower.tri(C_full)]), 1), name = expression(rho)) +
  labs(title = tr("Correlação das variações diárias dos spreads (bps), países soberanos (amostra completa)", "Correlation of daily spread changes (bps), sovereign countries (full sample)"),
       subtitle = tr("Ordem: América do Sul; América Central e do Norte", "Order: South America; Central and North America"), x = NULL, y = NULL) +
  tema + theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 9,
                                          color = cores_grupo[grupo_de[ordem_paises]]),
               axis.text.y = element_text(size = 9, color = cores_grupo[grupo_de[rev(ordem_paises)]]), legend.position = "right")
ggsave(fig("heatmap_correlacao"), g_heat, width = 11, height = 7.5, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 4. Construção das redes
# ------------------------------------------------------------
# (a) Grafo completo: peso = |correlação| para centralidades; distância de Mantegna usa rho com sinal.
rede_completa <- function(C) {
  C <- (C + t(C)) / 2
  g <- graph_from_adjacency_matrix(abs(C), mode = "undirected", weighted = TRUE, diag = FALSE)
  el <- as_edgelist(g, names = FALSE)
  E(g)$rho <- C[cbind(el[, 1], el[, 2])]
  E(g)$dist <- sqrt(2 * (1 - E(g)$rho))
  V(g)$Grupo <- grupo_de[V(g)$name]
  g
}
# (b) Market graph (Boginski et al., 2005; Onnela et al., 2004): mantém só as arestas com rho >= theta
rede_limiar <- function(g_full, theta) delete_edges(g_full, E(g_full)[rho < theta])
# (c) Árvore geradora mínima (Mantegna, 1999): N - 1 arestas que ligam todos os nós com distância total mínima
arvore_mst <- function(g_full) mst(g_full, weights = E(g_full)$dist)
# (d) Rede de correlações parciais (modelo gráfico gaussiano): rho_ij|resto = -Omega_ij / sqrt(Omega_ii Omega_jj)
pcor_de <- function(C) {
  Om <- solve(C); Om <- (Om + t(Om)) / 2
  P  <- -Om / sqrt(outer(diag(Om), diag(Om)))
  diag(P) <- 1
  dimnames(P) <- dimnames(C)
  P
}
# Correlação média dentro e entre sub-regiões geográficas
mesmo_grupo <- outer(grupo_de[paises], grupo_de[paises], "==")
intra_inter <- function(C) { lt <- lower.tri(C); c(intra = mean(C[lt & mesmo_grupo]), inter = mean(C[lt & !mesmo_grupo])) }
teste_pcor <- function(P, n) {
  p  <- ncol(P); gl <- n - p                                  # graus de liberdade: n - 2 - (p - 2)
  tt <- P * sqrt(gl / pmax(1 - P^2, 1e-12))
  pv <- 2 * pt(-abs(tt), gl); diag(pv) <- NA
  lt <- lower.tri(P); pBH <- matrix(NA_real_, p, p, dimnames = dimnames(P))
  pBH[lt] <- p.adjust(pv[lt], "BH"); pBH[upper.tri(pBH)] <- t(pBH)[upper.tri(pBH)]
  list(P = P, t = tt, p = pv, pBH = pBH)
}
rede_parcial <- function(C, n, alpha = alpha_sig) {
  tt  <- teste_pcor(pcor_de(C), n)
  sig <- !is.na(tt$pBH) & tt$pBH < alpha
  A_pos <- ifelse(sig & tt$P > 0, tt$P, 0); diag(A_pos) <- 0
  g <- graph_from_adjacency_matrix(A_pos, mode = "undirected", weighted = TRUE, diag = FALSE)
  V(g)$Grupo <- grupo_de[V(g)$name]
  A_all <- ifelse(sig, tt$P, 0); diag(A_all) <- 0           # inclui arestas negativas (para a figura)
  g_all <- graph_from_adjacency_matrix(abs(A_all), mode = "undirected", weighted = TRUE, diag = FALSE)
  E(g_all)$sinal <- sign(A_all[as_edgelist(g_all, names = FALSE)])
  V(g_all)$Grupo <- grupo_de[V(g_all)$name]
  list(g = g, g_all = g_all, P = tt$P, pBH = tt$pBH, sig = sig,
       n_pos = sum((sig & tt$P > 0)[lower.tri(sig)]), n_neg = sum((sig & tt$P < 0)[lower.tri(sig)]),
       pcor_media = mean(abs(tt$P[lower.tri(tt$P)])),              # dependência direta média (não depende de n)
       n_fixo = sum(tt$P[lower.tri(tt$P)] > 0.10))                 # arestas com correlação parcial > 0,10 (limiar fixo)
}
chave_par <- function(a, b) paste(pmin(a, b), pmax(a, b), sep = "|")
arestas_de <- function(g) { el <- as_edgelist(g, names = TRUE); chave_par(el[, 1], el[, 2]) }
prop_intra <- function(g) { el <- as_edgelist(g, names = TRUE); if (nrow(el) == 0) NA else mean(grupo_de[el[, 1]] == grupo_de[el[, 2]]) }

# ------------------------------------------------------------
# 5. Medidas de rede
# ------------------------------------------------------------
# Medidas para redes esparsas (market graph, rede de correlações parciais).
# Topológicas (grau, intermediação, harmônica, aglomeração, k-core) usam a
# rede binária (weights = NA); as de intensidade (força, autovetor, PageRank)
# usam os pesos (rho ou correlação parcial).
medidas_rede <- function(g) {
  w <- if (!is.null(E(g)$weight)) E(g)$weight else NULL
  tibble(Pais = V(g)$name, Grupo = V(g)$Grupo,
         Grau = degree(g),
         Forca = strength(g, weights = w),
         Intermediacao = betweenness(g, directed = FALSE, weights = NA, normalized = TRUE),
         Harmonica = harmonic_centrality(g, weights = NA, normalized = TRUE),
         Autovetor = eigen_centrality(g, weights = w)$vector,
         PageRank = page_rank(g, weights = w)$vector,
         Aglomeracao = transitivity(g, type = "local", isolates = "zero"),
         Core = coreness(g))
}

# Katz-Bonacich e intercentralidade (Ballester, Calvó-Armengol & Zenou, 2006):
#   b = (I - aG)^{-1} 1 ;  c_i = b_i^2 / m_ii ;  key player = argmax c_i.
# Teorema: a remoção do nó i reduz a soma das centralidades de Katz-Bonacich exatamente em c_i.
katz_bcz <- function(A, phi = phi_katz) {
  n <- nrow(A)
  lam <- max(eigen(A, symmetric = TRUE, only.values = TRUE)$values)
  a <- phi / lam
  M <- solve(diag(n) - a * A)
  b <- as.vector(M %*% rep(1, n))
  c <- b^2 / diag(M)
  perda <- sapply(seq_len(n), function(i) { Mi <- solve(diag(n - 1) - a * A[-i, -i]); sum(b) - sum(Mi) })  # verificação numérica
  tibble(Pais = rownames(A), Katz = b, Intercentralidade = c, Perda_remocao = perda, a = a, lambda_max = lam)
}
# Key player por fragmentação (Borgatti, 2006; KPP-Neg): F = 1 - sum_k s_k(s_k - 1)/(n(n-1));
# DF = 1 - (2 / (n(n-1))) sum_{i<j} 1/d_ij. Reporta o aumento de F e DF ao remover cada nó.
frag_simples <- function(g) { n <- vcount(g); s <- components(g)$csize; 1 - sum(s * (s - 1)) / (n * (n - 1)) }
frag_dist <- function(g) { n <- vcount(g); D <- distances(g, weights = NA); inv <- 1 / D; inv[!is.finite(inv)] <- 0; diag(inv) <- 0; 1 - sum(inv) / (n * (n - 1)) }
kpp_neg <- function(g) {
  F0 <- frag_simples(g); DF0 <- frag_dist(g)
  res <- t(sapply(V(g)$name, function(v) { h <- delete_vertices(g, v); c(frag_simples(h) - F0, frag_dist(h) - DF0) }))
  tibble(Pais = V(g)$name, dF = res[, 1], dDF = res[, 2])
}

# Medidas da MST (Onnela et al., 2003): grau, intermediação, proximidade, nível a partir do vértice
# central (maior intermediação, desempate pelo grau), folhas e fragmentação ao remover cada nó.
medidas_mst <- function(t) {
  deg <- degree(t); btw <- betweenness(t, directed = FALSE, weights = NA, normalized = TRUE)
  central <- names(which.max(btw + 1e-6 * deg))
  niveis  <- distances(t, v = central, weights = NA)[1, ]
  kpp <- kpp_neg(t)
  tibble(Pais = V(t)$name, Grupo = V(t)$Grupo, Grau = deg, Intermediacao = btw,
         Proximidade = closeness(t, weights = NA, normalized = TRUE), Excentricidade = eccentricity(t),
         Nivel = niveis[V(t)$name], Folha = deg == 1, dF = kpp$dF, dDF = kpp$dDF, Central = V(t)$name == central)
}
resumo_mst <- function(t, m = medidas_mst(t)) {
  tibble(L = mean(E(t)$dist),                              # comprimento normalizado da árvore
         Rho_arestas = mean(E(t)$rho),
         Camada = mean(m$Nivel),                            # camada de ocupação média
         Folhas = mean(m$Folha), Diametro = diameter(t, weights = NA), Grau_max = max(m$Grau),
         Central = m$Pais[m$Central], Intra = prop_intra(t))
}
# Carteira de variância mínima sem venda a descoberto e sua "camada" na MST (Onnela et al., 2003)
camada_carteira <- function(Sigma, niveis) {
  n <- ncol(Sigma)
  sol <- solve.QP(Dmat = Sigma + diag(1e-8, n), dvec = rep(0, n), Amat = cbind(rep(1, n), diag(n)), bvec = c(1, rep(0, n)), meq = 1)
  w <- pmax(sol$solution, 0); w <- w / sum(w); names(w) <- colnames(Sigma)
  list(w = w, camada = sum(w * niveis[names(w)]), n_ativos = sum(w > 1e-4))
}

# Comunidades (Louvain), modularidade, partição por sub-região, NMI/ARI e assortatividade por grupo
comunidades <- function(g) {
  set.seed(1)
  cl   <- cluster_louvain(g, weights = E(g)$weight)
  memb <- membership(cl); gi <- grupo_int[V(g)$name]
  res <- tibble(Q = modularity(cl), Q_inst = modularity(g, gi, weights = E(g)$weight), k = length(unique(memb)),
                NMI = compare(memb, gi, method = "nmi"), ARI = compare(memb, gi, method = "adjusted.rand"),
                Assort = assortativity_nominal(g, types = gi, directed = FALSE))
  list(resumo = res, memb = memb)
}

# ------------------------------------------------------------
# 6. Inferência: bootstrap em blocos e modelos nulos
# ------------------------------------------------------------
idx_bloco <- function(n, b) {
  if (b <= 1) return(sample.int(n, n, replace = TRUE))
  nbl <- ceiling(n / b); ini <- sample.int(n - b + 1, nbl, replace = TRUE)
  as.vector(outer(0:(b - 1), ini, "+"))[seq_len(n)]
}
pares_mat <- t(combn(paises, 2)); chaves_pares <- chave_par(pares_mat[, 1], pares_mat[, 2]); n_pares <- length(chaves_pares)
lt_idx    <- which(lower.tri(diag(nb)))                                   # posições do triângulo inferior (ordem por coluna)
chaves_lt <- chave_par(paises[row(diag(nb))[lt_idx]], paises[col(diag(nb))[lt_idx]])
ord_lt    <- match(chaves_pares, chaves_lt)                               # reordena o triângulo inferior na ordem de chaves_pares
vetor_lt  <- function(M) M[lt_idx][ord_lt]                                # triângulo inferior de uma matriz nb x nb, nomeado por par
# Bootstrap: correlação -> MST (arestas, grau, intermediação), autovetor (1ª componente), correlações parciais
bootstrap_rede <- function(R, B = B_boot, b = bloco_boot) {
  n <- nrow(R); p <- ncol(R)
  arestas <- matrix(FALSE, B, n_pares, dimnames = list(NULL, chaves_pares))
  pc1 <- btw <- deg <- matrix(NA_real_, B, p, dimnames = list(NULL, colnames(R)))
  pcor <- matrix(NA_real_, B, n_pares, dimnames = list(NULL, chaves_pares))
  for (k in seq_len(B)) {
    Cb <- cor(R[idx_bloco(n, b), ])
    v1 <- eigen(abs(Cb), symmetric = TRUE)$vectors[, 1]; if (sum(v1) < 0) v1 <- -v1
    pc1[k, ] <- v1 / max(v1)
    tb <- arvore_mst(rede_completa(Cb))
    arestas[k, arestas_de(tb)] <- TRUE
    btw[k, ] <- betweenness(tb, directed = FALSE, weights = NA, normalized = TRUE)[colnames(R)]
    deg[k, ] <- degree(tb)[colnames(R)]
    pcor[k, ] <- vetor_lt(pcor_de(Cb))
  }
  list(arestas = arestas, pc1 = pc1, btw = btw, deg = deg, pcor = pcor)
}
prob_top <- function(M, k = 3) colMeans(apply(M, 1, function(x) rank(-x, ties.method = "min") <= k) |> t())

# Modelos nulos para redes esparsas: Erdős-Rényi G(n, m) e modelo de configuração (religação preservando graus)
estat_bin <- function(h) {
  if ("weight" %in% edge_attr_names(h)) h <- delete_edge_attr(h, "weight")
  c(C = transitivity(h, type = "global"), L = mean_distance(h, weights = NA, unconnected = TRUE),
    Q = modularity(cluster_louvain(h)))
}
nulos_rede <- function(g, B = B_nulo) {
  n <- vcount(g); m <- ecount(g)
  set.seed(7)
  obs  <- estat_bin(g)
  conf <- t(replicate(B, estat_bin(rewire(g, keeping_degseq(niter = 20 * m)))))
  er   <- t(replicate(B, estat_bin(sample_gnm(n, m))))
  z <- function(x, M) (x - mean(M, na.rm = TRUE)) / sd(M, na.rm = TRUE)
  tibble(Arestas = m, Densidade = edge_density(g),
         C_obs = obs["C"], C_ER = mean(er[, "C"]), C_conf = mean(conf[, "C"]), z_C_conf = z(obs["C"], conf[, "C"]),
         L_obs = obs["L"], L_ER = mean(er[, "L"]), L_conf = mean(conf[, "L"]),
         Q_obs = obs["Q"], Q_ER = mean(er[, "Q"]), Q_conf = mean(conf[, "Q"]), z_Q_conf = z(obs["Q"], conf[, "Q"]),
         p_Q_conf = mean(conf[, "Q"] >= obs["Q"]),
         Sigma_SW = (obs["C"] / mean(er[, "C"])) / (obs["L"] / mean(er[, "L"])))
}

# ------------------------------------------------------------
# 7. Resultados na amostra completa
# ------------------------------------------------------------
cat("\n========== AMOSTRA COMPLETA ==========\n")
n_full   <- sum(selecoes$Completa)
g_full   <- rede_completa(C_full)
mst_full <- arvore_mst(g_full)
mg_full  <- rede_limiar(g_full, theta)
ggm_full <- rede_parcial(C_full, n_full)

# (a) Grafo completo: força e autovetor na matriz de correlações absolutas; PCA assinada é reportada separadamente.
ev_full <- eigen(C_full, symmetric = TRUE)
ev_abs_full <- eigen(abs(C_full), symmetric = TRUE)
v1 <- ev_abs_full$vectors[, 1]; if (sum(v1) < 0) v1 <- -v1
med_completa <- tibble(Pais = paises, Grupo = grupo_de[paises],
                       Forca = strength(g_full)[paises], Rho_abs_medio = strength(g_full)[paises] / (nb - 1),
                       Dist_media = (rowSums(distancias$Completa) / (nb - 1))[paises],
                       Autovetor = eigen_centrality(g_full)$vector[paises],
                       Carga_PC1 = v1 / max(v1))
cat(sprintf("Autovetor do grafo completo = PC1 da matriz de correlações absolutas: diferença máxima %.2e\n",
            max(abs(med_completa$Autovetor - med_completa$Carga_PC1))))
cat(sprintf("1ª componente explica %.1f%% da variância; 2ª: %.1f%%\n", 100 * ev_full$values[1] / nb, 100 * ev_full$values[2] / nb))

# (b) Market graph: grau, aglomeração, cliques
med_mg <- medidas_rede(mg_full)
cliques_mg <- largest_cliques(mg_full)
cat(sprintf("\nMarket graph (rho >= %.3f): %d arestas, densidade %.3f, aglomeração global %.3f, maior clique com %d paises: %s\n",
            theta, ecount(mg_full), edge_density(mg_full), transitivity(mg_full, "global"), length(cliques_mg[[1]]),
            paste(V(mg_full)$name[cliques_mg[[1]]], collapse = ", ")))
cat("Componentes do market graph:", components(mg_full)$no, "| proporção de arestas intragrupo:", round(prop_intra(mg_full), 3), "\n")

# (c) MST
med_mst_full <- medidas_mst(mst_full)
res_mst_full <- resumo_mst(mst_full, med_mst_full)
cat("\nMST (amostra completa):\n"); print(as.data.frame(res_mst_full %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
cat("Arestas da MST:\n")
el_mst <- as_edgelist(mst_full); print(data.frame(De = el_mst[, 1], Para = el_mst[, 2], rho = round(E(mst_full)$rho, 3)))

# Carteira de variância mínima (sem venda a descoberto) e camada na MST
Sigma_full <- cov(R_all)
cart_full  <- camada_carteira(Sigma_full, setNames(med_mst_full$Nivel, med_mst_full$Pais))
cart_full_corr <- camada_carteira(C_full, setNames(med_mst_full$Nivel, med_mst_full$Pais))   # volatilidades iguais: só diversificação
cat(sprintf("Carteira de variância mínima (covariância): %d ativos; camada da carteira %.2f vs camada média %.2f\n",
            cart_full$n_ativos, cart_full$camada, res_mst_full$Camada))
cat("Pesos > 1%:", paste(sprintf("%s %.1f%%", names(cart_full$w)[cart_full$w > 0.01], 100 * cart_full$w[cart_full$w > 0.01]), collapse = "; "), "\n")
cat(sprintf("Carteira de variância mínima com volatilidades iguais (matriz de correlação): %d ativos; camada %.2f\n", cart_full_corr$n_ativos, cart_full_corr$camada))
cat("Pesos > 1%:", paste(sprintf("%s %.1f%%", names(cart_full_corr$w)[cart_full_corr$w > 0.01], 100 * cart_full_corr$w[cart_full_corr$w > 0.01]), collapse = "; "), "\n")
ii_full <- intra_inter(C_full)
cat(sprintf("Correlação média intragrupo %.3f vs entre grupos %.3f\n", ii_full["intra"], ii_full["inter"]))

# (d) Rede de correlações parciais
med_ggm_full <- medidas_rede(ggm_full$g)
med_ggm_full$Forca_bruta <- rowSums(pmax(ggm_full$P, 0) - diag(nb))[med_ggm_full$Pais]   # soma das correlações parciais positivas (sem filtro)
com_ggm_full <- comunidades(ggm_full$g)
A_ggm <- as_adjacency_matrix(ggm_full$g, attr = "weight", sparse = FALSE)[paises, paises]
katz_ggm_full <- katz_bcz(A_ggm)
kpp_ggm_full  <- kpp_neg(ggm_full$g)
cat(sprintf("\nRede de correlações parciais (FDR %.0f%%): %d arestas positivas, %d negativas, densidade %.3f, componentes %d, intragrupo %.3f\n",
            100 * alpha_sig, ggm_full$n_pos, ggm_full$n_neg, edge_density(ggm_full$g), components(ggm_full$g)$no, prop_intra(ggm_full$g)))
cat(sprintf("Katz-Bonacich: a = %.3f (lambda_max = %.3f); verificação do teorema (max |c_i - perda_i|) = %.2e\n",
            katz_ggm_full$a[1], katz_ggm_full$lambda_max[1], max(abs(katz_ggm_full$Intercentralidade - katz_ggm_full$Perda_remocao))))
cat("Comunidades (Louvain) na rede parcial:\n"); print(as.data.frame(com_ggm_full$resumo %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
print(split(names(com_ggm_full$memb), com_ggm_full$memb))

# Modelos nulos (market graph e rede parcial)
nulos_full <- bind_rows(nulos_rede(mg_full) %>% mutate(Rede = "Market graph", .before = 1),
                        nulos_rede(ggm_full$g) %>% mutate(Rede = "Correlacoes parciais", .before = 1))
cat("\nModelos nulos (amostra completa):\n"); print(as.data.frame(nulos_full %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# Bootstrap (amostra completa)
cat(sprintf("\nBootstrap em blocos (B = %d, bloco = %d dias)...\n", B_boot, bloco_boot))
set.seed(2024)
boot_full <- bootstrap_rede(R_all)
conf_arestas <- colMeans(boot_full$arestas)
E(mst_full)$conf <- conf_arestas[arestas_de(mst_full)]
pc1_ci <- apply(boot_full$pc1, 2, quantile, probs = c(0.025, 0.975))
pcor_ci <- apply(boot_full$pcor, 2, quantile, probs = c(0.025, 0.975))
valid_boot <- pcor_ci[1, ] > 0                                      # aresta positiva validada pelo bootstrap
sig_fdr <- setNames(vetor_lt(ggm_full$sig & ggm_full$P > 0), chaves_pares)
boot_resumo_full <- tibble(Pais = paises, Grupo = grupo_de[paises],
                           PC1 = med_completa$Carga_PC1, PC1_inf = pc1_ci[1, paises], PC1_sup = pc1_ci[2, paises],
                           P_top3_PC1 = prob_top(boot_full$pc1)[paises],
                           P_top3_btw_MST = prob_top(boot_full$btw)[paises],
                           P_folha_MST = colMeans(boot_full$deg == 1)[paises],
                           Grau_MST_medio = colMeans(boot_full$deg)[paises])
cat(sprintf("Confiabilidade média das arestas da MST: %.2f (mín. %.2f, máx. %.2f); arestas com confiabilidade >= 0,9: %d de %d\n",
            mean(E(mst_full)$conf), min(E(mst_full)$conf), max(E(mst_full)$conf), sum(E(mst_full)$conf >= 0.9), ecount(mst_full)))
cat(sprintf("Rede parcial: %d arestas pelo teste t + FDR; %d validadas pelo bootstrap (IC 95%% > 0); interseção %d\n",
            sum(sig_fdr), sum(valid_boot), sum(sig_fdr & valid_boot)))
print(as.data.frame(boot_resumo_full %>% arrange(desc(P_top3_PC1)) %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# Ranking consolidado (amostra completa)
ranking_full <- med_completa %>% select(Pais, Grupo, Forca, Autovetor) %>%
  left_join(med_mst_full %>% select(Pais, Grau_MST = Grau, Interm_MST = Intermediacao, dDF_MST = dDF), by = "Pais") %>%
  left_join(med_ggm_full %>% select(Pais, Grau_GGM = Grau, Forca_GGM = Forca, Interm_GGM = Intermediacao, Autovetor_GGM = Autovetor, PageRank_GGM = PageRank), by = "Pais") %>%
  left_join(katz_ggm_full %>% select(Pais, Intercentralidade), by = "Pais") %>%
  left_join(kpp_ggm_full %>% select(Pais, dDF_GGM = dDF), by = "Pais")
medidas_rank <- c("Forca", "Autovetor", "Grau_MST", "Interm_MST", "dDF_MST", "Grau_GGM", "Forca_GGM", "Interm_GGM", "Autovetor_GGM", "PageRank_GGM", "Intercentralidade", "dDF_GGM")
ranks_full <- ranking_full %>% mutate(across(all_of(medidas_rank), ~ rank(-.x, ties.method = "min"), .names = "r_{.col}"))
ranks_full$Rank_medio <- rowMeans(ranks_full[, paste0("r_", medidas_rank)])
ranks_full <- ranks_full %>% arrange(Rank_medio)
cat("\nRanking consolidado (média dos postos em 12 medidas):\n")
print(as.data.frame(ranks_full %>% select(Pais, Grupo, Rank_medio, starts_with("r_")) %>% mutate(Rank_medio = round(Rank_medio, 1))))

# ---------- Figuras da amostra completa ----------
tam <- function(x, a = 8, b = 24) a + (b - a) * (x - min(x)) / (max(x) - min(x) + 1e-12)
legenda_grupos <- function(pos = "bottomleft") legend(pos, legend = names(cores_plot), pt.bg = cores_plot, pch = 21, pt.cex = 2, bty = "n", title = tr("Grupo", "Group"))

# Market graph (layout de Kamada-Kawai, não ponderado)
set.seed(42); lay_mg <- layout_with_kk(mg_full, weights = NA)
png(fig("rede_limiar"), width = 2000, height = 1250, res = 160)
par(mar = c(0.5, 0.5, 3, 0.5))
plot(mg_full, layout = lay_mg, vertex.color = cores_grupo[V(mg_full)$Grupo], vertex.frame.color = "white",
     vertex.size = tam(strength(g_full)[V(mg_full)$name], 9, 20), vertex.label.color = "black", vertex.label.cex = 0.85, vertex.label.family = "sans",
     edge.width = 0.6 + 7 * (E(mg_full)$rho - theta) / (max(E(mg_full)$rho) - theta), edge.color = adjustcolor("grey40", 0.55),
     main = sprintf(tr("Market graph: arestas com rho >= %.2f (as 25%% mais fortes), %d arestas\ntamanho do nó = força no grafo completo; espessura = rho",
                       "Market graph: edges with rho >= %.2f (strongest 25%%), %d edges\nnode size = strength in the complete graph; width = rho"), theta, ecount(mg_full)), cex.main = 1)
legenda_grupos()
dev.off()

# MST (layout de Kamada-Kawai; confiabilidade bootstrap na cor da aresta)
set.seed(42); lay_mst <- layout_with_kk(mst_full, weights = NA)
png(fig("mst_completa"), width = 2000, height = 1250, res = 160)
par(mar = c(0.5, 0.5, 3, 0.5))
cores_conf <- grey.colors(5, start = 0.85, end = 0.05)[cut(E(mst_full)$conf, breaks = c(-0.01, 0.2, 0.4, 0.6, 0.8, 1.01))]
plot(mst_full, layout = lay_mst, vertex.color = cores_grupo[V(mst_full)$Grupo], vertex.frame.color = "white",
     vertex.size = tam(med_mst_full$Intermediacao[match(V(mst_full)$name, med_mst_full$Pais)], 10, 22),
     vertex.label.color = "black", vertex.label.cex = 0.85, vertex.label.family = "sans",
     edge.width = 1 + 6 * (E(mst_full)$rho - min(E(mst_full)$rho)) / diff(range(E(mst_full)$rho)), edge.color = cores_conf,
     edge.label = sprintf("%.2f", E(mst_full)$rho), edge.label.cex = 0.65, edge.label.color = "grey25", edge.label.family = "sans",
     main = sprintf(tr("Árvore geradora mínima (Mantegna), comprimento normalizado L = %.3f\ntamanho do nó = intermediação; rótulo = rho; cor da aresta = confiabilidade bootstrap",
                       "Minimum spanning tree (Mantegna), normalised tree length L = %.3f\nnode size = betweenness; label = rho; edge colour = bootstrap reliability"), res_mst_full$L), cex.main = 1)
legenda_grupos()
legend("bottomright", legend = c("0-0,2", "0,2-0,4", "0,4-0,6", "0,6-0,8", "0,8-1"), col = grey.colors(5, start = 0.85, end = 0.05), lwd = 4, bty = "n",
       title = tr("Confiabilidade", "Reliability"))
dev.off()

# Dendrograma (ligação simples = MST; ultramétrica subdominante)
hc <- hclust(as.dist(distancias$Completa), method = "single")
dend <- as.dendrogram(hc)
labels_colors(dend) <- cores_grupo[grupo_de[labels(dend)]]
png(fig("dendrograma"), width = 1800, height = 1000, res = 160)
par(mar = c(6, 4.5, 2.5, 0.5))
plot(dend, main = tr("Agrupamento hierárquico por ligação simples (equivalente à MST): distância d = sqrt(2(1 - rho))",
                     "Single-linkage hierarchical clustering (equivalent to the MST): distance d = sqrt(2(1 - rho))"),
     ylab = tr("Distância ultramétrica", "Ultrametric distance"), cex.main = 0.95)
legenda_grupos("left")
dev.off()

# Rede de correlações parciais (arestas negativas significativas tracejadas em vermelho)
ga <- ggm_full$g_all
set.seed(42); lay_ggm <- layout_with_fr(ga, weights = E(ga)$weight, niter = 3000)
png(fig("rede_parcial"), width = 2000, height = 1250, res = 160)
par(mar = c(0.5, 0.5, 2.5, 0.5))
plot(ga, layout = lay_ggm, vertex.color = cores_grupo[V(ga)$Grupo], vertex.frame.color = "white",
     vertex.size = tam(med_ggm_full$Autovetor[match(V(ga)$name, med_ggm_full$Pais)], 9, 26),
     vertex.label.color = "black", vertex.label.cex = 0.85, vertex.label.family = "sans",
     edge.width = 0.8 + 10 * E(ga)$weight, edge.color = ifelse(E(ga)$sinal > 0, adjustcolor("#2e86c1", 0.7), adjustcolor("#c0392b", 0.8)),
     edge.lty = ifelse(E(ga)$sinal > 0, 1, 2),
     main = sprintf(tr("Rede de correlações parciais (FDR 5%%): %d arestas positivas, %d negativas; tamanho do nó = autovetor",
                       "Partial-correlation network (FDR 5%%): %d positive edges, %d negative; node size = eigenvector"), ggm_full$n_pos, ggm_full$n_neg))
legenda_grupos()
dev.off()

# Comunidades (Louvain) na rede de correlações parciais
png(fig("comunidades_parcial"), width = 2000, height = 1250, res = 160)
par(mar = c(0.5, 0.5, 3, 0.5))
grupos_com <- lapply(split(V(ggm_full$g)$name, com_ggm_full$memb), function(v) match(v, V(ggm_full$g)$name))
plot(ggm_full$g, layout = lay_ggm[match(V(ggm_full$g)$name, V(ga)$name), ], vertex.color = cores_grupo[V(ggm_full$g)$Grupo], vertex.frame.color = "white",
     vertex.size = 14, vertex.label.color = "black", vertex.label.cex = 0.85, vertex.label.family = "sans",
     edge.width = 0.8 + 10 * E(ggm_full$g)$weight, edge.color = adjustcolor("grey40", 0.6),
     mark.groups = grupos_com, mark.col = adjustcolor(rep_len(c("#aed6f1", "#f9e79f", "#abebc6", "#f5b7b1", "#d7bde2", "#fad7a0", "#d5dbdb"), length(grupos_com)), 0.35),
     mark.border = NA,
     main = sprintf(tr("Comunidades de Louvain na rede de correlações parciais: %d comunidades, Q = %.3f\npartição por sub-região (%d grupos): Q = %.3f; NMI entre as duas partições = %.2f",
                       "Louvain communities in the partial-correlation network: %d communities, Q = %.3f\ngeographic sub-region partition (%d groups): Q = %.3f; NMI between the two partitions = %.2f"),
                   com_ggm_full$resumo$k, com_ggm_full$resumo$Q, length(unique(grupo_de)), com_ggm_full$resumo$Q_inst, com_ggm_full$resumo$NMI), cex.main = 1)
legenda_grupos()
dev.off()

# Mapa de postos (ranking consolidado)
rot_medidas <- c(Forca = tr("Força (completo)", "Strength (complete)"), Autovetor = tr("Autovetor em |cor| (completo)", "Eigenvector on |cor| (complete)"),
                 Grau_MST = tr("Grau (MST)", "Degree (MST)"), Interm_MST = tr("Intermediação (MST)", "Betweenness (MST)"), dDF_MST = tr("Fragmentação (MST)", "Fragmentation (MST)"),
                 Grau_GGM = tr("Grau (parcial)", "Degree (partial)"), Forca_GGM = tr("Força (parcial)", "Strength (partial)"), Interm_GGM = tr("Intermediação (parcial)", "Betweenness (partial)"),
                 Autovetor_GGM = tr("Autovetor (parcial)", "Eigenvector (partial)"), PageRank_GGM = tr("PageRank (parcial)", "PageRank (partial)"),
                 Intercentralidade = tr("Intercentralidade (key player)", "Intercentrality (key player)"), dDF_GGM = tr("Fragmentação (parcial)", "Fragmentation (partial)"))
ranks_longo <- ranks_full %>% select(Pais, Grupo, Rank_medio, starts_with("r_")) %>%
  pivot_longer(starts_with("r_"), names_to = "Medida", values_to = "Posto") %>%
  mutate(Medida = factor(rot_medidas[sub("^r_", "", Medida)], levels = rot_medidas),
         Pais = factor(Pais, levels = rev(ranks_full$Pais)))
g_rank <- ggplot(ranks_longo, aes(Medida, Pais, fill = Posto)) + geom_tile(color = "white") +
  geom_text(aes(label = Posto), size = 3) +
  scale_fill_viridis_c(direction = -1, option = "C", name = tr("Posto (1 = mais central)", "Rank (1 = most central)")) +
  labs(title = sprintf(tr("Postos dos %d países em 12 medidas de rede (amostra completa; países ordenados pelo posto médio)",
                          "Ranks of %d sovereign spreads in 12 network measures (full sample; countries ordered by mean rank)"), nb), x = NULL, y = NULL) +
  tema + theme(axis.text.x = element_text(angle = 35, hjust = 1, size = 9), axis.text.y = element_text(color = cores_grupo[grupo_de[rev(ranks_full$Pais)]], face = "bold"))
ggsave(fig("ranking_medidas"), g_rank, width = 11, height = 7.5, dpi = 150, bg = "white")

# Key players: intercentralidade (rede parcial) e fragmentação (MST)
kp_df <- com_grupo(katz_ggm_full %>% select(Pais, Intercentralidade, Katz) %>% mutate(Grupo = grupo_de[Pais]))
g_kp1 <- ggplot(kp_df, aes(reorder(Pais, Intercentralidade), Intercentralidade, fill = Grupo)) + geom_col() + coord_flip() +
  scale_fill_manual(values = cores_plot) +
  labs(title = tr("Key player por intercentralidade (Ballester et al., 2006)\nrede de correlações parciais", "Key player by intercentrality (Ballester et al., 2006)\npartial-correlation network"),
       subtitle = sprintf(tr("a = %.2f; perda agregada de centralidade de Katz-Bonacich ao remover o país", "a = %.2f; aggregate loss of Katz-Bonacich centrality when the country is removed"), katz_ggm_full$a[1]),
       x = NULL, y = tr("Intercentralidade c_i", "Intercentrality c_i")) + tema
kpm_df <- com_grupo(med_mst_full %>% select(Pais, Grupo, dDF, dF))
g_kp2 <- ggplot(kpm_df, aes(reorder(Pais, dDF), dDF, fill = Grupo)) + geom_col() + coord_flip() +
  scale_fill_manual(values = cores_plot, guide = "none") +
  labs(title = tr("Key player por fragmentação (Borgatti, 2006)\nárvore geradora mínima", "Key player by fragmentation (Borgatti, 2006)\nminimum spanning tree"),
       subtitle = tr("Aumento da fragmentação ponderada pela distância (DF) ao remover o país", "Increase in distance-weighted fragmentation (DF) when the country is removed"), x = NULL, y = expression(Delta * DF)) + tema

p_kp <- (g_kp1 + g_kp2) + 
  plot_layout(guides = "collect") + 
  plot_annotation(theme = theme(legend.position = "bottom"))

ggsave(fig("key_players"), p_kp, width = 13, height = 6.5, dpi = 150, bg = "white")

# Bootstrap: IC da carga PC1 da matriz |cor| e probabilidade de top-3 em intermediação na MST
bt <- com_grupo(boot_resumo_full)
g_b1 <- ggplot(bt, aes(x = reorder(Pais, PC1), y = PC1, color = Grupo)) + geom_pointrange(aes(ymin = PC1_inf, ymax = PC1_sup)) + coord_flip() +
  scale_color_manual(values = cores_plot) +
  labs(title = tr("Centralidade de autovetor em |cor| (PC1)\ncom intervalo de 95% do bootstrap em blocos", "Eigenvector centrality on |cor| (PC1)\nwith 95% block-bootstrap interval"), x = NULL, y = tr("Carga normalizada (máx. = 1)", "Normalised loading (max = 1)")) + tema
g_b2 <- ggplot(bt, aes(x = reorder(Pais, P_top3_btw_MST), y = P_top3_btw_MST, fill = Grupo)) + geom_col() + coord_flip() +
  scale_fill_manual(values = cores_plot, guide = "none") +
  labs(title = tr("Probabilidade bootstrap de estar entre os 3 países\nmais centrais da MST (intermediação)", "Bootstrap probability of ranking among the 3\nmost central countries in the MST (betweenness)"), x = NULL, y = tr("Probabilidade", "Probability")) + tema

p_final <- (g_b1 + g_b2) + 
  plot_layout(guides = "collect") +
  plot_annotation(theme = theme(legend.position = "bottom"))

ggsave(fig("bootstrap_centralidade"), p_final, width = 13, height = 6.5, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 8. Dinâmica em três períodos
# ------------------------------------------------------------
cat("\n========== TRÊS PERÍODOS ==========\n")
res_per <- list(); med_per <- list(); boot_per <- list()
for (k in periodos) {
  s <- selecoes[[k]]; C <- correlacoes[[k]]; n_k <- sum(s)
  g  <- rede_completa(C); arv <- arvore_mst(g); mg <- rede_limiar(g, theta); ggm <- rede_parcial(C, n_k)
  mm <- medidas_mst(arv); rm <- resumo_mst(arv, mm)
  ev <- eigen(C, symmetric = TRUE); v1 <- ev$vectors[, 1]; if (sum(v1) < 0) v1 <- -v1
  mc <- tibble(Pais = paises, Grupo = grupo_de[paises], Forca = strength(g)[paises], Autovetor = (v1 / max(v1)))
  mgg <- medidas_rede(ggm$g); cm <- comunidades(ggm$g)
  mgg$Forca_bruta <- rowSums(pmax(ggm$P, 0) - diag(nb))[mgg$Pais]        # soma das correlações parciais positivas, sem filtro (comparável entre períodos)
  A <- as_adjacency_matrix(ggm$g, attr = "weight", sparse = FALSE)[paises, paises]
  kz <- katz_bcz(A); kp <- kpp_neg(ggm$g)
  cart <- camada_carteira(cov(R_all[s, ]), setNames(mm$Nivel, mm$Pais))
  cart_c <- camada_carteira(C, setNames(mm$Nivel, mm$Pais))
  ii <- intra_inter(C)
  nul <- nulos_rede(ggm$g)
  set.seed(2024 + which(periodos == k)); bo <- bootstrap_rede(R_all[s, ])
  E(arv)$conf <- colMeans(bo$arestas)[arestas_de(arv)]
  res_per[[k]] <- tibble(Periodo = k, Dias = n_k, Rho_medio = mean(C[lower.tri(C)]), Rho_intra = ii["intra"], Rho_inter = ii["inter"], Lambda1_share = ev$values[1] / nb,
                         Dens_market = edge_density(mg), Clique_market = clique_num(mg),
                         L = rm$L, Camada = rm$Camada, Folhas = rm$Folhas, Diametro = rm$Diametro, Grau_max = rm$Grau_max, Central = rm$Central, Intra_MST = rm$Intra,
                         Conf_MST = mean(E(arv)$conf), Camada_carteira = cart$camada, N_ativos_carteira = cart$n_ativos, Camada_carteira_corr = cart_c$camada,
                         Arestas_GGM = ggm$n_pos, Neg_GGM = ggm$n_neg, Dens_GGM = edge_density(ggm$g), Intra_GGM = prop_intra(ggm$g),
                         Pcor_media = ggm$pcor_media, Arestas_pc_fixo = ggm$n_fixo,
                         Componentes_GGM = components(ggm$g)$no, Aglom_GGM = transitivity(ggm$g, "global"),
                         Q = cm$resumo$Q, Q_inst = cm$resumo$Q_inst, k_com = cm$resumo$k, NMI = cm$resumo$NMI, Assort = cm$resumo$Assort,
                         z_Q_conf = nul$z_Q_conf, z_C_conf = nul$z_C_conf, Sigma_SW = nul$Sigma_SW,
                         KP_intercentralidade = kz$Pais[which.max(kz$Intercentralidade)], KP_frag_MST = mm$Pais[which.max(mm$dDF)],
                         KP_frag_GGM = kp$Pais[which.max(kp$dDF)], Top_autovetor = mc$Pais[which.max(mc$Autovetor)])
  med_per[[k]] <- mc %>% left_join(mm %>% select(Pais, Grau_MST = Grau, Interm_MST = Intermediacao, Nivel_MST = Nivel, Folha_MST = Folha, dDF_MST = dDF), by = "Pais") %>%
    left_join(mgg %>% select(Pais, Grau_GGM = Grau, Forca_GGM = Forca, Forca_bruta_GGM = Forca_bruta, Interm_GGM = Intermediacao, Autovetor_GGM = Autovetor, PageRank_GGM = PageRank, Aglom_GGM = Aglomeracao, Core_GGM = Core), by = "Pais") %>%
    left_join(kz %>% select(Pais, Katz, Intercentralidade), by = "Pais") %>%
    left_join(kp %>% select(Pais, dDF_GGM = dDF), by = "Pais") %>%
    mutate(Comunidade = cm$memb[Pais], Periodo = k, P_top3_PC1 = prob_top(bo$pc1)[Pais], P_top3_btw_MST = prob_top(bo$btw)[Pais],
           PC1_inf = apply(bo$pc1, 2, quantile, 0.025)[Pais], PC1_sup = apply(bo$pc1, 2, quantile, 0.975)[Pais])
  boot_per[[k]] <- list(mst = arv, ggm = ggm, mg = mg, g = g, arestas = colMeans(bo$arestas))
  cat(sprintf("\n--- %s (%d dias) --- rho médio %.3f | L = %.3f | camada %.2f | central %s | GGM %d arestas (dens. %.2f, intra %.2f) | Q = %.3f, NMI = %.2f | key player (intercentralidade) %s | frag. MST %s\n",
              rot_per[k], n_k, res_per[[k]]$Rho_medio, rm$L, rm$Camada, rm$Central, ggm$n_pos, edge_density(ggm$g), prop_intra(ggm$g), cm$resumo$Q, cm$resumo$NMI,
              res_per[[k]]$KP_intercentralidade, res_per[[k]]$KP_frag_MST))
}
res_per  <- bind_rows(res_per)
med_per  <- bind_rows(med_per)
# Sobrevivência de arestas entre períodos consecutivos (MST e rede parcial) e correlações de postos
sobrev <- function(g1, g2) length(intersect(arestas_de(g1), arestas_de(g2))) / (nb - 1)
jacc   <- function(g1, g2) { a <- arestas_de(g1); b <- arestas_de(g2); length(intersect(a, b)) / length(union(a, b)) }
pares_per <- unique(rbind(cbind(head(periodos, -1), periodos[-1]), c(periodos[1], tail(periodos, 1))))    # períodos consecutivos e primeiro-último
transicoes <- tibble(De = pares_per[, 1], Para = pares_per[, 2]) %>% filter(De != Para) %>% rowwise() %>%
  mutate(Sobrev_MST = sobrev(boot_per[[De]]$mst, boot_per[[Para]]$mst), Jaccard_GGM = jacc(boot_per[[De]]$ggm$g, boot_per[[Para]]$ggm$g),
         Jaccard_market = jacc(boot_per[[De]]$mg, boot_per[[Para]]$mg),
         Rho_Autovetor = cor(med_per$Autovetor[med_per$Periodo == De], med_per$Autovetor[med_per$Periodo == Para], method = "spearman"),
         Rho_Interm_MST = cor(med_per$Interm_MST[med_per$Periodo == De], med_per$Interm_MST[med_per$Periodo == Para], method = "spearman"),
         Rho_Grau_GGM = cor(med_per$Grau_GGM[med_per$Periodo == De], med_per$Grau_GGM[med_per$Periodo == Para], method = "spearman"),
         Rho_Intercentr = cor(med_per$Intercentralidade[med_per$Periodo == De], med_per$Intercentralidade[med_per$Periodo == Para], method = "spearman")) %>% ungroup()
# Sobrevivência esperada ao acaso: duas árvores aleatórias compartilham em média (N-1)/C(N,2) = 2/N das arestas
cat("\nTransições entre períodos (sobrevivência da MST; acaso = 2/N = ", round(2 / nb, 3), "):\n", sep = "")
print(as.data.frame(transicoes %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
cat("\nResumo por período:\n"); print(as.data.frame(res_per %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
# Top 5 por período em quatro medidas
top5 <- med_per %>% group_by(Periodo) %>%
  summarise(Autovetor = paste(Pais[order(-Autovetor)][1:5], collapse = ", "),
            Interm_MST = paste(Pais[order(-Interm_MST, -Grau_MST)][1:5], collapse = ", "),
            Grau_GGM = paste(Pais[order(-Grau_GGM, -Forca_GGM)][1:5], collapse = ", "),
            Intercentralidade = paste(Pais[order(-Intercentralidade)][1:5], collapse = ", "),
            Folhas_MST = paste(Pais[Folha_MST], collapse = ", "), .groups = "drop")
cat("\nTop 5 por período:\n"); print(as.data.frame(top5))

# Figura: MST por período (layout circular por grupo, fixo)
ordem_circ <- match(ordem_paises, paises)
png(fig("mst_periodos"), width = 800 * length(periodos), height = 1000, res = 95)
par(mfrow = c(1, length(periodos)), mar = c(0.5, 0.5, 3, 0.5))
for (k in periodos) {
  arv <- boot_per[[k]]$mst; lay <- layout_in_circle(arv, order = match(ordem_paises, V(arv)$name))
  degk <- degree(arv)
  plot(arv, layout = lay, vertex.color = cores_grupo[V(arv)$Grupo], vertex.frame.color = "white", vertex.size = 8 + 2.5 * degk,
       vertex.label.color = "black", vertex.label.cex = 1.45, vertex.label.family = "sans",
       edge.width = pmax(0.6, 1 + 6 * (E(arv)$rho - 0.3) / 0.6), edge.color = adjustcolor(ifelse(grupo_de[as_edgelist(arv)[, 1]] == grupo_de[as_edgelist(arv)[, 2]], "grey30", "#8e44ad"), 0.75),
       main = sprintf("%s (%d %s)\nL = %.3f | %s = %.2f | %s: %s", rot_per[k], res_per$Dias[res_per$Periodo == k], tr("dias", "days"),
                      res_per$L[res_per$Periodo == k], tr("camada média", "mean layer"), res_per$Camada[res_per$Periodo == k], tr("central", "central"), res_per$Central[res_per$Periodo == k]), cex.main = 1.5)
}
dev.off()

# Figura: centralidade de autovetor e grau na rede parcial por período (gráfico de inclinação)
slope_df <- com_grupo(med_per %>% select(Pais, Grupo, Periodo, Autovetor, Forca_bruta_GGM, Interm_MST) %>%
                        mutate(Periodo = factor(rot_per_eixo[Periodo], levels = rot_per_eixo[periodos])))
g_s1 <- ggplot(slope_df, aes(Periodo, Autovetor, group = Pais, color = Grupo)) + geom_line(alpha = 0.7) + geom_point() +
  geom_text_repel(data = slope_df %>% filter(Periodo == levels(slope_df$Periodo)[nlevels(slope_df$Periodo)]), aes(label = Pais), size = 2.8, nudge_x = 0.25, direction = "y", segment.alpha = 0.3, max.overlaps = 30) +
  scale_color_manual(values = cores_plot) + labs(title = tr("Centralidade de autovetor (grafo completo)", "Eigenvector centrality (complete graph)"), subtitle = tr("carga normalizada na 1ª componente principal", "normalised loading on the first principal component"), x = NULL, y = tr("Carga normalizada", "Normalised loading")) + tema
g_s2 <- ggplot(slope_df, aes(Periodo, Forca_bruta_GGM, group = Pais, color = Grupo)) + geom_line(alpha = 0.7) + geom_point() +
  geom_text_repel(data = slope_df %>% filter(Periodo == levels(slope_df$Periodo)[nlevels(slope_df$Periodo)]), aes(label = Pais), size = 2.8, nudge_x = 0.25, direction = "y", segment.alpha = 0.3, max.overlaps = 30) +
  scale_color_manual(values = cores_plot) + labs(title = tr("Soma das correlações parciais positivas", "Sum of positive partial correlations"), subtitle = tr("dependência direta, sem filtro de significância", "direct dependence, no significance filter"), x = NULL, y = tr("Soma das correlações parciais", "Sum of partial correlations")) + tema


p_cp <- (g_s1 + g_s2) + 
  plot_layout(guides = "collect") + 
  plot_annotation(theme = theme(legend.position = "bottom"))

ggsave(fig("centralidade_periodos"), p_cp, width = 13, height = 6.5, dpi = 150, bg = "white")

# Figura: redes de correlações parciais por período
png(fig("parcial_periodos"), width = 800 * length(periodos), height = 1000, res = 95)
par(mfrow = c(1, length(periodos)), mar = c(0.5, 0.5, 3, 0.5))
for (k in periodos) {
  gg <- boot_per[[k]]$ggm$g; lay <- layout_in_circle(gg, order = match(ordem_paises, V(gg)$name))
  plot(gg, layout = lay, vertex.color = cores_grupo[V(gg)$Grupo], vertex.frame.color = "white", vertex.size = 8 + 1.4 * degree(gg),
       vertex.label.color = "black", vertex.label.cex = 1.45, vertex.label.family = "sans",
       edge.width = 0.6 + 12 * E(gg)$weight, edge.color = adjustcolor(ifelse(grupo_de[as_edgelist(gg)[, 1]] == grupo_de[as_edgelist(gg)[, 2]], "grey30", "#8e44ad"), 0.7),
       main = sprintf("%s\n%d %s | %s %.2f | Q = %.2f | key player: %s", rot_per[k], ecount(gg), tr("arestas", "edges"), tr("intragrupo", "within-group"),
                      res_per$Intra_GGM[res_per$Periodo == k], res_per$Q[res_per$Periodo == k], res_per$KP_intercentralidade[res_per$Periodo == k]), cex.main = 1.5)
}
dev.off()

# ------------------------------------------------------------
# 9. Dinâmica em janelas móveis
# ------------------------------------------------------------
cat("\n========== JANELAS MÓVEIS ==========\n")
fins <- seq(janela, n_ret, by = passo)
roll <- vector("list", length(fins)); pc1_roll <- matrix(NA_real_, length(fins), nb, dimnames = list(NULL, paises)); arestas_ant <- NULL
arestas_roll <- vector("list", length(fins)); defas_ano <- janela %/% passo          # janelas sem sobreposição: 250 dias atrás
for (i in seq_along(fins)) {
  idx <- (fins[i] - janela + 1):fins[i]; Rw <- R_all[idx, ]; C <- cor(Rw)
  ev <- eigen(C, symmetric = TRUE); v1 <- eigen(abs(C), symmetric = TRUE)$vectors[, 1]; if (sum(v1) < 0) v1 <- -v1; pc1_roll[i, ] <- v1 / max(v1)
  g <- rede_completa(C); arv <- arvore_mst(g); ar <- arestas_de(arv)
  btw <- betweenness(arv, directed = FALSE, weights = NA); deg <- degree(arv)
  ggm <- rede_parcial(C, janela)
  ii <- intra_inter(C)
  roll[[i]] <- tibble(Data = datas[fins[i]], Rho_medio = mean(C[lower.tri(C)]), Rho_intra = ii["intra"], Rho_inter = ii["inter"], Lambda1_share = ev$values[1] / nb, L = mean(E(arv)$dist),
                      Sobrev = if (is.null(arestas_ant)) NA else length(intersect(ar, arestas_ant)) / (nb - 1),
                      Sobrev_ano = if (i > defas_ano) length(intersect(ar, arestas_roll[[i - defas_ano]])) / (nb - 1) else NA,
                      Intra_MST = prop_intra(arv), Dens_market = edge_density(rede_limiar(g, theta)), Arestas_GGM = ggm$n_pos, Intra_GGM = prop_intra(ggm$g),
                      Pcor_media = ggm$pcor_media, Arestas_pc_fixo = ggm$n_fixo,
                      Central = names(which.max(btw + 1e-6 * deg)), Grau_max = max(deg),
                      PC1_SouthAmerica = mean(v1[grupo_de[paises] == "South America"]) / max(v1),
                      PC1_CentralNorthAmerica = mean(v1[grupo_de[paises] == "Central and North America"]) / max(v1))
  arestas_ant <- ar; arestas_roll[[i]] <- ar
}
roll <- bind_rows(roll)
cat(sprintf("%d janelas de %d dias (passo %d), de %s a %s\n", nrow(roll), janela, passo, format(min(roll$Data)), format(max(roll$Data))))
roll_resumo <- roll %>% mutate(Periodo = periodo_de(Data)) %>%
  group_by(Periodo) %>% summarise(Janelas = n(), Rho_max = max(Rho_medio), Data_rho_max = Data[which.max(Rho_medio)], Rho_medio = mean(Rho_medio),
                                  Rho_intra = mean(Rho_intra), Rho_inter = mean(Rho_inter),
                                  L_min = min(L), Data_L_min = Data[which.min(L)], L_medio = mean(L), Sobrev_media = mean(Sobrev, na.rm = TRUE), Sobrev_ano_media = mean(Sobrev_ano, na.rm = TRUE),
                                  Intra_MST = mean(Intra_MST), Dens_market = mean(Dens_market), Arestas_GGM = mean(Arestas_GGM), Pcor_media = mean(Pcor_media),
                                  PC1_SouthAmerica = mean(PC1_SouthAmerica), PC1_CentralNorthAmerica = mean(PC1_CentralNorthAmerica), .groups = "drop")
cat("\nJanelas móveis por período:\n"); print(as.data.frame(roll_resumo %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
centro_freq <- roll %>% count(Central, sort = TRUE) %>% mutate(Prop = n / sum(n))
cat("\nVértice central da MST (frequência nas janelas):\n"); print(as.data.frame(centro_freq %>% mutate(Prop = round(Prop, 3))))
cat(sprintf("Máximo da correlação média em janela: %.3f em %s; mínimo %.3f em %s\n", max(roll$Rho_medio), format(roll$Data[which.max(roll$Rho_medio)]), min(roll$Rho_medio), format(roll$Data[which.min(roll$Rho_medio)])))

# Figura: séries das medidas em janelas
roll_longo <- roll %>% select(Data, Rho_medio, Rho_intra, Rho_inter, Lambda1_share, L, Sobrev_ano, Intra_MST, Pcor_media, Dens_market) %>%
  pivot_longer(-c(Data, Rho_intra, Rho_inter), names_to = "Medida", values_to = "Valor") %>%
  mutate(Medida = factor(Medida, levels = c("Rho_medio", "Lambda1_share", "L", "Sobrev_ano", "Intra_MST", "Pcor_media", "Dens_market"),
                         labels = c(tr("Correlação: média, intra (verm.), entre (verde)", "Correlation: mean, within (red), between (green)"), tr("Variância da 1ª CP (fração)", "Share of variance, PC1"), tr("Comprimento normalizado da MST", "Normalised tree length"),
                                    tr("Sobrevivência da MST (vs. 1 ano antes)", "MST edge survival (vs. one year earlier)"), tr("Arestas intragrupo na MST", "Within-group MST edges"),
                                    tr("Correlação parcial média (módulo)", "Mean absolute partial correlation"), tr("Densidade do market graph (theta fixo)", "Market-graph density (fixed theta)"))))
g_roll <- ggplot(roll_longo, aes(Data, Valor)) + faixa_crise() + geom_line(color = "#1b4f72") +
  geom_line(data = roll_longo %>% filter(Medida == levels(Medida)[1]), aes(y = Rho_intra), color = "#c0392b", linewidth = 0.4) +
  geom_line(data = roll_longo %>% filter(Medida == levels(Medida)[1]), aes(y = Rho_inter), color = "#27ae60", linewidth = 0.4) +
  geom_vline(xintercept = cortes, linetype = "dashed", color = "grey40") +
  facet_wrap(~ Medida, scales = "free_y", ncol = 4) +
  labs(title = sprintf(tr("Medidas de rede em janelas móveis de %d dias (passo %d); linhas: 01/2020 e 01/2022", "Network measures in %d-day rolling windows (step %d); lines: Jan 2020 and Jan 2022"), janela, passo), x = NULL, y = NULL, caption = nota_crise) +
  tema + theme(plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("rolling_redes"), g_roll, width = 14, height = 6.8, dpi = 150, bg = "white")

# Figura: centralidade de autovetor média por grupo em janelas
pc_grp <- roll %>% select(Data, PC1_SouthAmerica, PC1_CentralNorthAmerica) %>%
  pivot_longer(-Data, names_to = "Grupo", values_to = "PC1") %>%
  mutate(Grupo = factor(c(PC1_SouthAmerica = "South America", PC1_CentralNorthAmerica = "Central and North America")[Grupo], levels = names(cores_plot)))
g_pcg <- ggplot(pc_grp, aes(Data, PC1, color = Grupo)) + faixa_crise() + geom_line(linewidth = 0.9) + geom_vline(xintercept = cortes, linetype = "dashed", color = "grey40") +
  scale_color_manual(values = cores_plot) +
  labs(title = tr("Centralidade de autovetor média por grupo (janelas de 250 dias)", "Mean eigenvector centrality by group (250-day windows)"), x = NULL, y = tr("Carga média normalizada", "Mean normalised loading")) + tema
# Mapa de postos da centralidade de autovetor ao longo do tempo
rank_roll <- t(apply(pc1_roll, 1, function(x) rank(-x, ties.method = "min")))
rank_longo <- as.data.frame(rank_roll) %>% mutate(Data = roll$Data) %>% pivot_longer(-Data, names_to = "Pais", values_to = "Posto") %>%
  mutate(Pais = factor(Pais, levels = rev(ordem_paises)))
g_rr <- ggplot(rank_longo, aes(Data, Pais, fill = Posto)) + geom_tile(width = 9) + geom_vline(xintercept = c(if (tem_crise) crise_fim, cortes), linetype = "dashed", color = "white") +
  (if (tem_crise) expand_limits(x = crise_x[1])) +                      # mesmo início do eixo de tempo do painel de cima
  scale_fill_viridis_c(direction = -1, option = "C", name = tr("Posto", "Rank")) +
  labs(title = tr("Posto de cada país na centralidade de autovetor, janelas de 250 dias (1 = mais central)", "Each country's centrality rank, 250-day windows (1 = most central)"), x = NULL, y = NULL,
       caption = if (tem_crise) paste0(nota_crise, tr("; no mapa, a primeira linha branca marca o fim da crise", "; in the heatmap, the first white line marks the end of the crisis")) else NULL) +
  tema + theme(axis.text.y = element_text(color = cores_grupo[grupo_de[rev(ordem_paises)]], face = "bold", size = 8), legend.position = "right", plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("rolling_ranking"), g_pcg / g_rr + plot_layout(heights = c(1, 2.2)), width = 14, height = 8, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 10. Sensibilidade
# ------------------------------------------------------------
cat("\n========== SENSIBILIDADE ==========\n")
# (a) Spearman vs. Pearson
C_sp <- cor(R_all, method = "spearman"); g_sp <- rede_completa(C_sp); t_sp <- arvore_mst(g_sp)
# (b) Resíduos de um fator (carteira igualmente ponderada do setor)
mkt <- rowMeans(R_all); resid <- apply(R_all, 2, function(y) residuals(lm(y ~ mkt)))
C_res <- cor(resid); g_res <- rede_completa(C_res); t_res <- arvore_mst(g_res)
ev_res <- eigen(abs(C_res), symmetric = TRUE)$vectors[, 1]; if (sum(ev_res) < 0) ev_res <- -ev_res
sens_cor <- tibble(Especificacao = c("Pearson (base)", "Spearman", "Residuos de 1 fator"),
                   Rho_medio = c(mean(C_full[lower.tri(C_full)]), mean(C_sp[lower.tri(C_sp)]), mean(C_res[lower.tri(C_res)])),
                   L = c(res_mst_full$L, mean(E(t_sp)$dist), mean(E(t_res)$dist)),
                   Intra_MST = c(prop_intra(mst_full), prop_intra(t_sp), prop_intra(t_res)),
                   Sobrev_vs_base = c(1, sobrev(mst_full, t_sp), sobrev(mst_full, t_res)),
                   Rho_autovetor_vs_base = c(1, cor(med_completa$Autovetor, eigen_centrality(g_sp)$vector[paises], method = "spearman"), cor(med_completa$Autovetor, ev_res, method = "spearman")),
                   Central_MST = c(res_mst_full$Central, resumo_mst(t_sp)$Central, resumo_mst(t_res)$Central))
cat("\nSensibilidade da MST e do autovetor à medida de dependência:\n"); print(as.data.frame(sens_cor %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
# Correlações residuais vs. parciais: a rede parcial é a versão "condicional em todos" dos resíduos de fator
cat(sprintf("Correlação (Spearman) entre correlações residuais de 1 fator e correlações parciais, pares país-país: %.2f\n",
            cor(C_res[lower.tri(C_res)], ggm_full$P[lower.tri(ggm_full$P)], method = "spearman")))
# (c) Fração de arestas do market graph
sens_limiar <- bind_rows(lapply(c(0.15, 0.25, 0.35, 0.50), function(f) {
  th <- unname(quantile(C_full[lower.tri(C_full)], 1 - f)); h <- rede_limiar(g_full, th)
  A <- as_adjacency_matrix(h, sparse = FALSE)[paises, paises]; kz <- katz_bcz(A)
  set.seed(1); cl <- cluster_louvain(h)
  tibble(Fracao = f, Theta = th, Arestas = ecount(h), Componentes = components(h)$no, Aglomeracao = transitivity(h, "global"), Clique = clique_num(h),
         Q = modularity(cl), Intra = prop_intra(h), KP = kz$Pais[which.max(kz$Intercentralidade)], Top_grau = paises[which.max(degree(h)[paises])])
}))
cat("\nSensibilidade ao limiar do market graph:\n"); print(as.data.frame(sens_limiar %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
# (d) Parâmetro de decaimento de Katz na rede parcial
sens_katz <- bind_rows(lapply(c(0.25, 0.5, 0.75, 0.9), function(ph) {
  kz <- katz_bcz(A_ggm, ph)
  tibble(Phi = ph, a = kz$a[1], KP = kz$Pais[which.max(kz$Intercentralidade)], Segundo = kz$Pais[order(-kz$Intercentralidade)][2],
         Rho_grau = cor(kz$Intercentralidade, med_ggm_full$Grau[match(kz$Pais, med_ggm_full$Pais)], method = "spearman"),
         Rho_autovetor = cor(kz$Intercentralidade, med_ggm_full$Autovetor[match(kz$Pais, med_ggm_full$Pais)], method = "spearman"))
}))
cat("\nSensibilidade ao parâmetro de Katz (rede parcial, amostra completa):\n"); print(as.data.frame(sens_katz %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
# (e) Bootstrap iid vs. blocos (confiabilidade das arestas da MST)
set.seed(99); boot_iid <- bootstrap_rede(R_all, B = min(B_boot, 300), b = 1)
cat(sprintf("Confiabilidade das arestas da MST: correlação entre bootstrap em blocos e iid = %.3f\n",
            cor(colMeans(boot_full$arestas)[arestas_de(mst_full)], colMeans(boot_iid$arestas)[arestas_de(mst_full)])))

# ------------------------------------------------------------
# 11. Correlação e spillovers dentro de cada grupo e entre os dois grupos
# ------------------------------------------------------------
# Correlação: média das correlações (e das correlações parciais) entre pares de países do mesmo
# grupo (SA-SA, CNA-CNA) e de grupos diferentes (SA-CNA).
# Spillovers (Diebold e Yilmaz, 2012): VAR(p) nas variações diárias dos spreads e decomposição
# generalizada da variância do erro de previsão H dias à frente (Pesaran e Shin, 1998), que não
# depende da ordenação das variáveis. theta_ij = % da variância do erro de previsão do país i
# atribuída a choques no país j (linhas somam 100). O índice total é a média, entre países, da
# parcela que vem dos outros; ele se decompõe exatamente em quatro blocos:
#   SA->SA e CNA->CNA (intragrupo, sem o próprio país), SA->CNA e CNA->SA (entre grupos).
# Como os grupos têm tamanhos diferentes, reporta-se também a média por par (i recebe de j).
# Controle do risco global: a variação diária do VIX entra em cada equação do VAR como variável
# exógena (no dia t e nas p defasagens). Os choques cuja variância é decomposta são, portanto, os
# movimentos dos spreads não explicados pelo VIX; sem esse controle, um choque global que move todos
# os países no mesmo dia aparece como transmissão entre eles.
cat("\n========== CORRELAÇÃO E SPILLOVERS: INTRAGRUPO E ENTRE GRUPOS ==========\n")
stopifnot(all(grupo_de[paises] %in% names(sig_grupo)))
sg <- setNames(sig_grupo[grupo_de[paises]], paises)                    # "SA" ou "CNA" por país
cat("Grupos: SA =", paste(names(sg)[sg == "SA"], collapse = ", "), "| CNA =", paste(names(sg)[sg == "CNA"], collapse = ", "), "\n")

# --- Funções: VAR por MQO, FEVD generalizada e estatísticas por bloco ---
var_dados <- function(Y, p, Z = NULL) {                                 # Y_t e regressores [1, Y_{t-1}, ..., Y_{t-p}, Z_t, Z_{t-1}, ..., Z_{t-p}]
  n <- nrow(Y)
  X <- cbind(1, do.call(cbind, lapply(seq_len(p), function(l) Y[(p + 1 - l):(n - l), , drop = FALSE])))
  if (!is.null(Z)) X <- cbind(X, do.call(cbind, lapply(0:p, function(l) Z[(p + 1 - l):(n - l), , drop = FALSE])))   # exógenas: mesmas linhas de Y
  list(Yt = Y[(p + 1):n, , drop = FALSE], X = X)
}
var_mqo <- function(Yt, X, p) {
  k <- ncol(Yt); B <- solve(crossprod(X), crossprod(X, Yt)); U <- Yt - X %*% B
  list(A = lapply(seq_len(p), function(l) t(B[1 + (l - 1) * k + seq_len(k), , drop = FALSE])),   # A_l[i, j]: efeito de y_{j,t-l} sobre y_{i,t}
       Sigma = crossprod(U) / (nrow(Yt) - ncol(X)), U = U)
}
var_bic <- function(Y, pmax, Z = NULL) sapply(seq_len(pmax), function(p) {   # mesma amostra efetiva para todas as defasagens
  li <- (pmax - p + 1):nrow(Y); d <- var_dados(Y[li, , drop = FALSE], p, if (is.null(Z)) NULL else Z[li, , drop = FALSE]); f <- var_mqo(d$Yt, d$X, p); Tn <- nrow(d$Yt)
  as.numeric(determinant(crossprod(f$U) / Tn)$modulus) + log(Tn) * ncol(d$X) * ncol(Y) / Tn
})
raiz_max <- function(A) {                                                # maior módulo das raízes da matriz companheira (< 1: VAR estável)
  k <- nrow(A[[1]]); p <- length(A); Comp <- matrix(0, k * p, k * p); Comp[seq_len(k), ] <- do.call(cbind, A)
  if (p > 1) Comp[(k + 1):(k * p), seq_len(k * (p - 1))] <- diag(k * (p - 1))
  max(Mod(eigen(Comp, only.values = TRUE)$values))
}
gfevd <- function(A, Sigma, H = var_H) {
  k <- nrow(Sigma); p <- length(A)
  Psi <- vector("list", H); Psi[[1]] <- diag(k)                          # Psi[[h]] = coeficiente MA de ordem h - 1
  if (H > 1) for (h in 2:H) { M <- matrix(0, k, k); for (l in seq_len(min(p, h - 1))) M <- M + A[[l]] %*% Psi[[h - l]]; Psi[[h]] <- M }
  num <- matrix(0, k, k); den <- numeric(k)
  for (h in seq_len(H)) { PS <- Psi[[h]] %*% Sigma; num <- num + PS^2; den <- den + rowSums(PS * Psi[[h]]) }
  Th <- sweep(num, 2, diag(Sigma), "/") / den                           # theta_ij = sigma_jj^-1 sum_h (e_i' Psi_h Sigma e_j)^2 / sum_h e_i' Psi_h Sigma Psi_h' e_i
  Th <- 100 * Th / rowSums(Th)                                           # normalização por linha (Diebold e Yilmaz, 2012)
  dimnames(Th) <- dimnames(Sigma); Th
}
fevd_de <- function(Y, p, Z = NULL, H = var_H) { d <- var_dados(Y, p, Z); f <- var_mqo(d$Yt, d$X, p); Th <- gfevd(f$A, f$Sigma, H); attr(Th, "raiz") <- raiz_max(f$A); Th }
tabela_dy <- function(Th) {                                              # tabela de conectividade por país
  proprio <- diag(Th); g <- sg[rownames(Th)]; mesmo <- outer(g, g, "=="); fora <- Th; diag(fora) <- 0
  tibble(Pais = rownames(Th), Grupo = grupo_de[rownames(Th)], Proprio = proprio,
         De_outros = rowSums(fora), Para_outros = colSums(fora), Liquido = colSums(fora) - rowSums(fora),
         De_mesmo_grupo = rowSums(fora * mesmo), De_outro_grupo = rowSums(fora * !mesmo),
         Para_mesmo_grupo = colSums(fora * mesmo), Para_outro_grupo = colSums(fora * !mesmo))
}
# Estatísticas por bloco. Nomes "X>Y": choques originados em X recebidos por Y.
#   C_ = contribuição ao índice total (soma do bloco / N; os quatro C_ somam o índice total)
#   P_ = média por par (theta_ij médio com i em Y, j em X, i != j); não depende do tamanho dos grupos
spill_stat <- function(Th) {
  g <- sg[rownames(Th)]; N <- nrow(Th); fora <- Th; diag(fora) <- NA
  bloco <- function(de, para) fora[g == para, g == de, drop = FALSE]
  C <- c("C_SA>SA" = sum(bloco("SA", "SA"), na.rm = TRUE), "C_CNA>CNA" = sum(bloco("CNA", "CNA"), na.rm = TRUE),
         "C_SA>CNA" = sum(bloco("SA", "CNA")), "C_CNA>SA" = sum(bloco("CNA", "SA"))) / N
  P <- c("P_SA>SA" = mean(bloco("SA", "SA"), na.rm = TRUE), "P_CNA>CNA" = mean(bloco("CNA", "CNA"), na.rm = TRUE),
         "P_SA>CNA" = mean(bloco("SA", "CNA")), "P_CNA>SA" = mean(bloco("CNA", "SA")))
  intra <- outer(g, g, "=="); diag(intra) <- NA
  c(Total = sum(C), C, P, Liq_C = unname(C["C_SA>CNA"] - C["C_CNA>SA"]), Liq_P = unname(P["P_SA>CNA"] - P["P_CNA>SA"]),
    Intra_menos_entre = mean(fora[which(intra)]) - mean(fora[which(!intra)]))
}
cor_stat <- function(C) {                                                # correlação e correlação parcial médias por bloco
  g <- sg[rownames(C)]; lt <- lower.tri(C); P <- pcor_de(C)
  m <- function(M, a, b) mean(M[lt & ((outer(g, g, function(x, y) x == a & y == b)) | (outer(g, g, function(x, y) x == b & y == a)))])
  r <- c(Rho_SA = m(C, "SA", "SA"), Rho_CNA = m(C, "CNA", "CNA"), Rho_entre = m(C, "SA", "CNA"),
         Pc_SA = m(P, "SA", "SA"), Pc_CNA = m(P, "CNA", "CNA"), Pc_entre = m(P, "SA", "CNA"))
  c(r, Dif_SA = unname(r["Rho_SA"] - r["Rho_entre"]), Dif_CNA = unname(r["Rho_CNA"] - r["Rho_entre"]), Dif_SA_CNA = unname(r["Rho_SA"] - r["Rho_CNA"]))
}
# Bootstrap em blocos sobre as tuplas (y_t, y_{t-1}, ..., y_{t-p}): cada réplica reestima correlações, VAR e FEVD
boot_grupos <- function(Y, p, Z = NULL, B = B_spill, b = bloco_boot) {
  d <- var_dados(Y, p, Z); Tn <- nrow(d$Yt)
  t(replicate(B, { ix <- idx_bloco(Tn, b); f <- var_mqo(d$Yt[ix, , drop = FALSE], d$X[ix, , drop = FALSE], p)
                   c(cor_stat(cor(d$Yt[ix, , drop = FALSE])), spill_stat(gfevd(f$A, f$Sigma))) }))
}

# --- Escolha da defasagem e estimação (amostra completa e períodos) ---
bic <- var_bic(R_all, var_p_max, Z_vix)
p_var <- if (is.na(var_p)) which.min(bic) else var_p
rot_var <- function(p) sprintf(if (tem_vix) tr("VAR(%d) com VIX exógeno", "VAR(%d) with exogenous VIX") else "VAR(%d)", p)
cat(sprintf("%s: BIC por defasagem (1 a %d): %s | p usado = %d | horizonte H = %d dias\n", rot_var(p_var), var_p_max, paste(round(bic, 3), collapse = ", "), p_var, var_H))
fevd <- lapply(selecoes, function(s) fevd_de(R_all[s, , drop = FALSE], p_var, zsub(s)))
# Efeito do VIX em cada equação (amostra completa): coeficiente da variação contemporânea e ganho de ajuste
if (tem_vix) {
  dv <- var_dados(R_all, p_var, Z_vix); XtXi <- solve(crossprod(dv$X)); Bv <- XtXi %*% crossprod(dv$X, dv$Yt); Uv <- dv$Yt - dv$X %*% Bv
  jz <- 1 + nb * p_var + 1                                              # coluna da variação do VIX no dia t
  d0 <- var_dados(R_all, p_var); U0 <- var_mqo(d0$Yt, d0$X, p_var)$U; sqt <- colSums(scale(dv$Yt, scale = FALSE)^2)
  vix_efeito <- tibble(Pais = paises, Grupo = grupo_de[paises], Coef_VIX = Bv[jz, ], t_MQO = Bv[jz, ] / sqrt(XtXi[jz, jz] * colSums(Uv^2) / (nrow(Uv) - ncol(dv$X))),
                       R2_sem_VIX = 1 - colSums(U0^2) / sqt, R2_com_VIX = 1 - colSums(Uv^2) / sqt)
  cat("\nEfeito do VIX em cada equação do VAR (Coef_VIX = bps de spread por ponto de VIX no mesmo dia):\n")
  print(as.data.frame(vix_efeito %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
  cat(sprintf("Índice total de spillover sem o controle do VIX: %.1f%%\n", spill_stat(fevd_de(R_all, p_var))["Total"]))
}
cat("Maior raiz do VAR por amostra (estável se < 1):", paste(sprintf("%s %.3f", names(fevd), sapply(fevd, attr, "raiz")), collapse = " | "), "\n")
dy_full <- tabela_dy(fevd$Completa)
cat(sprintf("\nÍndice total de spillover (amostra completa, %s): %.1f%%\n", rot_var(p_var), mean(dy_full$De_outros)))
cat("Conectividade por país (%, amostra completa; Liquido = Para_outros - De_outros):\n")
print(as.data.frame(dy_full %>% arrange(desc(Liquido)) %>% mutate(across(where(is.numeric), ~ round(.x, 1)))))

# Estimativas pontuais e intervalos de 95% (bootstrap em blocos) por amostra
cat(sprintf("\nBootstrap em blocos das estatísticas por grupo (B = %d, bloco = %d dias)...\n", B_spill, bloco_boot))
set.seed(4321)
grupos_est <- bind_rows(lapply(names(selecoes), function(k) {
  Y <- R_all[selecoes[[k]], , drop = FALSE]; d <- var_dados(Y, p_var)
  obs <- c(cor_stat(cor(d$Yt)), spill_stat(fevd[[k]])); bt <- boot_grupos(Y, p_var, zsub(selecoes[[k]]))
  tibble(Amostra = k, Medida = names(obs), Estimativa = unname(obs), IC_inf = apply(bt, 2, quantile, 0.025), IC_sup = apply(bt, 2, quantile, 0.975),
         P_boot_positivo = colMeans(bt > 0))
}))
tab_grupos <- function(medidas) grupos_est %>% filter(Medida %in% medidas) %>%
  mutate(Valor = sprintf("%.3f [%.3f; %.3f]", Estimativa, IC_inf, IC_sup), Medida = factor(Medida, levels = medidas)) %>%
  select(Amostra, Medida, Valor) %>% pivot_wider(names_from = Amostra, values_from = Valor) %>% arrange(Medida) %>% as.data.frame()
cat("\nCorrelação média por bloco [IC 95%]: Rho = correlação, Pc = correlação parcial; Dif = diferenças (intra - entre; SA - CNA):\n")
print(tab_grupos(c("Rho_SA", "Rho_CNA", "Rho_entre", "Dif_SA", "Dif_CNA", "Dif_SA_CNA", "Pc_SA", "Pc_CNA", "Pc_entre")))
cat("\nSpillover por bloco, % [IC 95%]: C = contribuição ao índice total; P = média por par; X>Y = de X para Y; Liq = (SA>CNA) - (CNA>SA):\n")
print(tab_grupos(c("Total", "C_SA>SA", "C_CNA>CNA", "C_SA>CNA", "C_CNA>SA", "Liq_C", "P_SA>SA", "P_CNA>CNA", "P_SA>CNA", "P_CNA>SA", "Liq_P", "Intra_menos_entre")))
# Arestas diretas (rede de correlações parciais, FDR) por bloco: quantas das ligações possíveis são significativas
arestas_bloco <- bind_rows(lapply(names(selecoes), function(k) {
  gk <- rede_parcial(correlacoes[[k]], sum(selecoes[[k]])); lt <- lower.tri(gk$sig); pos <- gk$sig & gk$P > 0
  par <- outer(sg, sg, function(x, y) ifelse(x == y, x, "Entre"))
  tibble(Amostra = k, Bloco = c("SA", "CNA", "Entre")) %>% rowwise() %>%
    mutate(Pares = sum(lt & par == Bloco), Arestas = sum(pos[lt & par == Bloco]), Densidade = Arestas / Pares) %>% ungroup()
}))
cat("\nArestas positivas significativas na rede de correlações parciais, por bloco:\n")
print(as.data.frame(arestas_bloco %>% mutate(Densidade = round(Densidade, 3))))

# Robustez: sem o controle do VIX, sem os países excluídos da Figura 8 e sem os países de alto spread
esp_sens <- list(Base = list(fora = character(0), vix = TRUE), Sem_fig8 = list(fora = fora_fig8, vix = TRUE), Sem_alto_spread = list(fora = alto_spread, vix = TRUE))
if (tem_vix) esp_sens <- c(esp_sens[1], list(Sem_controle_VIX = list(fora = character(0), vix = FALSE)), esp_sens[-1])
sens_spill <- bind_rows(lapply(esp_sens, function(e) {
  mant <- setdiff(paises, e$fora); Th <- fevd_de(R_all[, mant, drop = FALSE], p_var, if (e$vix) Z_vix else NULL)
  as_tibble(as.list(c(N = length(mant), spill_stat(Th), cor_stat(cor(R_all[, mant]))[c("Rho_SA", "Rho_CNA", "Rho_entre")])))
}), .id = "Sistema")
cat("\nRobustez das estatísticas por grupo ao controle do VIX e à exclusão de países (amostra completa):\n")
print(as.data.frame(sens_spill %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# --- Janelas móveis: correlação e spillover por bloco ---
roll_grp <- bind_rows(lapply(seq_along(fins), function(i) {
  idx <- (fins[i] - janela + 1):fins[i]; Rw <- R_all[idx, , drop = FALSE]
  as_tibble(as.list(c(cor_stat(cor(Rw)), spill_stat(fevd_de(Rw, var_p_roll, zsub(idx))),
                      Total_sem_VIX = if (tem_vix) unname(spill_stat(fevd_de(Rw, var_p_roll))["Total"]) else NA_real_))) %>% mutate(Data = datas[fins[i]], .before = 1)
}))
roll_grp_resumo <- roll_grp %>% mutate(Periodo = periodo_de(Data)) %>%
  group_by(Periodo) %>% summarise(Janelas = n(), across(c(Rho_SA, Rho_CNA, Rho_entre, Total, Total_sem_VIX, starts_with("P_"), Liq_P), mean), .groups = "drop")
cat(sprintf("\nJanelas móveis (%d dias, %s): médias por período\n", janela, rot_var(var_p_roll))); print(as.data.frame(roll_grp_resumo %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
cat(sprintf("Índice total de spillover em janela: máximo %.1f%% em %s; mínimo %.1f%% em %s\n", max(roll_grp$Total), format(roll_grp$Data[which.max(roll_grp$Total)]),
            min(roll_grp$Total), format(roll_grp$Data[which.min(roll_grp$Total)])))

# --- Figura 8: matriz FEVD generalizada (sem os países em fora_fig8, que saem do sistema estimado) ---
# Linha i, coluna j: % da variância do erro de previsão de i devida a choques em j. A diagonal (parcela própria)
# fica em cinza para que a escala de cor mostre os spillovers. Margens: DE outros, PARA outros e líquido.
fig_fevd <- function(Th, titulo, subtitulo) {
  nm <- ordem_paises[ordem_paises %in% rownames(Th)]; Th <- Th[nm, nm]; tb <- tabela_dy(Th)
  r_de <- tr("DE outros", "FROM others"); r_para <- tr("PARA outros", "TO others"); r_liq <- tr("Líquido", "Net")
  cel <- as.data.frame(as.table(Th), stringsAsFactors = FALSE) %>% setNames(c("Lin", "Col", "Valor")) %>% mutate(Tipo = ifelse(Lin == Col, "diag", "fora"))
  marg <- bind_rows(tibble(Lin = tb$Pais, Col = r_de, Valor = tb$De_outros), tibble(Lin = r_para, Col = tb$Pais, Valor = tb$Para_outros),
                    tibble(Lin = r_liq, Col = tb$Pais, Valor = tb$Liquido), tibble(Lin = r_para, Col = r_de, Valor = mean(tb$De_outros))) %>% mutate(Tipo = "marg")
  cel <- bind_rows(cel, marg) %>% mutate(Rot = ifelse(Tipo == "marg" & Lin == r_liq, sprintf("%+.1f", Valor), sprintf("%.1f", Valor)))
  lim <- max(cel$Valor[cel$Tipo == "fora"]); k <- length(nm); n1 <- sum(sg[nm] == sg[nm][1])    # n1 = países do primeiro grupo
  ord_x <- c(nm, r_de); ord_y <- c(r_liq, r_para, rev(nm))                                      # eixo y de baixo para cima
  ggplot(cel, aes(Col, Lin)) +
    geom_tile(data = cel %>% filter(Tipo == "fora"), aes(fill = Valor), color = "white", linewidth = 0.6) +
    geom_tile(data = cel %>% filter(Tipo == "diag"), fill = "grey88", color = "white", linewidth = 0.6) +
    geom_tile(data = cel %>% filter(Tipo == "marg"), fill = "grey96", color = "white", linewidth = 0.6) +
    geom_text(aes(label = Rot, color = Tipo == "fora" & Valor > 0.6 * lim, fontface = ifelse(Tipo == "marg", "bold", "plain")), size = 2.9, show.legend = FALSE) +
    annotate("segment", x = n1 + 0.5, xend = n1 + 0.5, y = 2.5, yend = k + 2.5, color = "grey25", linewidth = 0.5) +
    annotate("segment", x = 0.5, xend = k + 0.5, y = k - n1 + 2.5, yend = k - n1 + 2.5, color = "grey25", linewidth = 0.5) +
    scale_fill_gradient(low = "#eaf3fe", high = "#0e3d7e", limits = c(0, lim), name = tr("% da variância", "% of variance")) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "grey15")) + scale_x_discrete(limits = ord_x, position = "top") + scale_y_discrete(limits = ord_y) +
    labs(title = titulo, subtitle = subtitulo, x = tr("Origem do choque (país j)", "Source of the shock (country j)"), y = tr("País que recebe (i)", "Receiving country (i)")) +
    tema + theme(panel.grid = element_blank(), legend.position = "right", plot.subtitle = element_text(size = 9, color = "grey35"),
                 axis.text.x.top = element_text(size = 9, face = "bold", color = c(cores_grupo[grupo_de[nm]], "grey15")),
                 axis.text.y = element_text(size = 9, face = "bold", color = c("grey15", "grey15", rev(cores_grupo[grupo_de[nm]]))))
}
sub_fevd <- function(Th, extra = "") sprintf(tr("%s, horizonte de %d dias; índice total de spillover = %.1f%%%s\nCor do rótulo = grupo; linhas pretas separam os grupos; diagonal em cinza = parcela própria",
                                                "%s, %d-day horizon; total spillover index = %.1f%%%s\nLabel colour = group; black lines separate the groups; grey diagonal = own share"),
                                             rot_var(p_var), var_H, mean(100 - diag(Th)), extra)
fora_fig8 <- intersect(fora_fig8, paises)                               # só os que existem na planilha
mant8 <- setdiff(paises, fora_fig8)
fevd_fig8 <- fevd_de(R_all[, mant8, drop = FALSE], p_var, Z_vix)
g_fig8 <- fig_fevd(fevd_fig8, tr("Figura 8: matriz FEVD generalizada", "Figure 8: Generalized FEVD Matrix"),
                   sub_fevd(fevd_fig8, if (length(fora_fig8) > 0) sprintf(tr("; sistema sem %s", "; system without %s"), paste(fora_fig8, collapse = tr(" e ", " and "))) else ""))
ggsave(fig("fig8_fevd_heatmap"), g_fig8, width = 12, height = 8.5, dpi = 150, bg = "white")
# Mesma matriz com todos os países (base das tabelas por grupo)
ggsave(fig("fevd_heatmap_todos"), fig_fevd(fevd$Completa, tr("Matriz FEVD generalizada, todos os países", "Generalized FEVD Matrix, all countries"), sub_fevd(fevd$Completa)),
       width = 13, height = 9, dpi = 150, bg = "white")

# --- Figura: spillover por país, separado em intragrupo e entre grupos ---
cores_dir <- c(intra = "grey45", entre = "#8e44ad"); rot_dir <- c(intra = tr("Mesmo grupo", "Same group"), entre = tr("Outro grupo", "Other group"))
dir_longo <- dy_full %>% select(Pais, Grupo, Para_mesmo_grupo, Para_outro_grupo, De_mesmo_grupo, De_outro_grupo) %>%
  pivot_longer(-c(Pais, Grupo), names_to = "Nome", values_to = "Valor") %>%
  mutate(Sentido = factor(ifelse(grepl("^Para", Nome), tr("Transmitido a outros (PARA)", "Transmitted to others (TO)"), tr("Recebido de outros (DE)", "Received from others (FROM)")),
                          levels = c(tr("Transmitido a outros (PARA)", "Transmitted to others (TO)"), tr("Recebido de outros (DE)", "Received from others (FROM)"))),
         Destino = factor(ifelse(grepl("mesmo", Nome), "intra", "entre"), levels = c("entre", "intra")),
         Pais = factor(Pais, levels = dy_full$Pais[order(dy_full$Liquido)]))
cor_eixo <- cores_grupo[grupo_de[levels(dir_longo$Pais)]]
g_sp1 <- ggplot(dir_longo, aes(Valor, Pais, fill = Destino)) + geom_col(width = 0.7, color = "white", linewidth = 0.4) + facet_wrap(~ Sentido) +
  scale_fill_manual(values = cores_dir, labels = rot_dir, breaks = c("intra", "entre"), name = NULL) +
  labs(title = tr("Spillover por país: dentro do grupo e entre grupos", "Spillover by country: within and between groups"),
       subtitle = paste0(tr("% da variância do erro de previsão; cor do rótulo = grupo do país; ", "% of forecast-error variance; label colour = the country's group; "), rot_var(p_var)), x = NULL, y = NULL) +
  tema + theme(axis.text.y = element_text(face = "bold", color = cor_eixo), panel.grid.major.y = element_blank())
g_sp2 <- ggplot(com_grupo(dy_full %>% mutate(Pais = factor(Pais, levels = levels(dir_longo$Pais)))), aes(Liquido, Pais, fill = Grupo)) +
  geom_col(width = 0.7) + geom_vline(xintercept = 0, color = "grey40", linewidth = 0.3) + scale_fill_manual(values = cores_plot, name = NULL) +
  labs(title = tr("Spillover líquido (PARA - DE)", "Net spillover (TO - FROM)"), subtitle = tr("positivo = transmissor líquido", "positive = net transmitter"), x = NULL, y = NULL) +
  tema + theme(axis.text.y = element_text(face = "bold", color = cor_eixo), panel.grid.major.y = element_blank())
ggsave(fig("spillover_paises"), g_sp1 + g_sp2 + plot_layout(widths = c(2, 1)), width = 14, height = 6.8, dpi = 150, bg = "white")

# --- Figura: correlação e spillover por bloco, por amostra, com IC de 95% ---
cores_bloco <- c(SA = unname(cores_grupo["South America"]), CNA = unname(cores_grupo["Central and North America"]), Entre = "grey35", "SA>CNA" = "#8e44ad", "CNA>SA" = "#f2a600")
formas_bloco <- c(SA = 16, CNA = 15, Entre = 4, "SA>CNA" = 17, "CNA>SA" = 18)
rot_bloco <- c(SA = tr("Dentro de SA", "Within SA"), CNA = tr("Dentro de CNA", "Within CNA"), Entre = tr("Entre SA e CNA", "Between SA and CNA"),
               "SA>CNA" = tr("De SA para CNA", "From SA to CNA"), "CNA>SA" = tr("De CNA para SA", "From CNA to SA"))
mapa_bloco <- c(Rho_SA = "SA", Rho_CNA = "CNA", Rho_entre = "Entre", Pc_SA = "SA", Pc_CNA = "CNA", Pc_entre = "Entre", "P_SA>SA" = "SA", "P_CNA>CNA" = "CNA", "P_SA>CNA" = "SA>CNA", "P_CNA>SA" = "CNA>SA")
paineis_bloco <- c(Rho = tr("Correlação média", "Mean correlation"), Pc = tr("Correlação parcial média", "Mean partial correlation"), P = tr("Spillover médio por par (% da variância)", "Mean pairwise spillover (% of variance)"))
bloco_df <- grupos_est %>% filter(Medida %in% names(mapa_bloco)) %>%
  mutate(Bloco = factor(mapa_bloco[Medida], levels = names(cores_bloco)), Painel = factor(paineis_bloco[sub("_.*$", "", Medida)], levels = paineis_bloco),
         Amostra = factor(rot_per_eixo[Amostra], levels = rot_per_eixo))
g_bloco <- ggplot(bloco_df, aes(Amostra, Estimativa, color = Bloco, shape = Bloco)) +
  geom_pointrange(aes(ymin = IC_inf, ymax = IC_sup), position = position_dodge(width = 0.55), size = 0.55, linewidth = 0.6) +
  facet_wrap(~ Painel, scales = "free_y") + scale_color_manual(values = cores_bloco, labels = rot_bloco, name = NULL) + scale_shape_manual(values = formas_bloco, labels = rot_bloco, name = NULL) +
  labs(title = tr("Correlação e spillover dentro de cada grupo e entre os grupos", "Correlation and spillover within each group and between the groups"),
       subtitle = sprintf(tr("SA = América do Sul, CNA = América Central e do Norte; barras = IC de 95%% (bootstrap em blocos, B = %d); spillover: %s", "SA = South America, CNA = Central and North America; bars = 95%% CI (block bootstrap, B = %d); spillover: %s"), B_spill, rot_var(p_var)),
       x = NULL, y = NULL) + tema + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 8.5))
ggsave(fig("blocos_grupos"), g_bloco, width = 15, height = 6.2, dpi = 150, bg = "white")

# --- Figura: correlação e spillover por bloco em janelas móveis ---
rot_total <- tr("Índice total de spillover (%)", "Total spillover index (%)")
roll_bloco <- roll_grp %>% select(Data, Rho_SA, Rho_CNA, Rho_entre, starts_with("P_"), Total, if (tem_vix) "Total_sem_VIX") %>% pivot_longer(-Data, names_to = "Medida", values_to = "Valor") %>%
  mutate(Bloco = factor(ifelse(grepl("^Total", Medida), Medida, mapa_bloco[Medida]), levels = c(names(cores_bloco), "Total", "Total_sem_VIX")),
         Painel = factor(ifelse(grepl("^Total", Medida), rot_total, paineis_bloco[sub("_.*$", "", Medida)]), levels = c(paineis_bloco[c("Rho", "P")], rot_total)))
g_roll_grp <- ggplot(roll_bloco, aes(Data, Valor, color = Bloco)) + faixa_crise() + geom_line(linewidth = 0.6) + geom_vline(xintercept = cortes, linetype = "dashed", color = "grey40") +
  facet_wrap(~ Painel, scales = "free_y", ncol = 1) +
  scale_color_manual(values = c(cores_bloco, Total = "grey15", Total_sem_VIX = "#00a888"), name = NULL,
                     labels = c(rot_bloco, Total = if (tem_vix) tr("Índice total (com controle do VIX)", "Total index (with VIX control)") else tr("Índice total", "Total index"),
                                Total_sem_VIX = tr("Índice total sem controle do VIX", "Total index without VIX control"))) +
  labs(title = sprintf(tr("Correlação e spillover por bloco em janelas móveis de %d dias", "Correlation and spillover by block in %d-day rolling windows"), janela),
       subtitle = sprintf(tr("Passo de %d dias; spillover: %s; linhas tracejadas: 01/2020 e 01/2022", "Step of %d days; spillover: %s; dashed lines: Jan 2020 and Jan 2022"), passo, rot_var(var_p_roll)),
       x = NULL, y = NULL, caption = nota_crise) + tema + theme(plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("rolling_grupos"), g_roll_grp, width = 12, height = 10, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 12. Exportação
# ------------------------------------------------------------
cat("\n========== EXPORTAÇÃO ==========\n")
w <- function(df, nome) write.csv(df, file.path(dir_out, nome), row.names = FALSE)
w(dy_full, "spillover_paises.csv"); w(grupos_est, "grupos_correlacao_spillover.csv"); w(arestas_bloco, "grupos_arestas_parcial.csv")
w(sens_spill, "spillover_sensibilidade_paises.csv"); w(roll_grp, "rolling_grupos.csv"); w(roll_grp_resumo, "rolling_grupos_resumo.csv")
if (tem_vix) w(vix_efeito, "vix_efeito_var.csv")
w(data.frame(Periodo = names(selecoes), Rotulo = unname(rot_per), Inicio = as.Date(sapply(selecoes, function(s) min(datas[s]))), Fim = as.Date(sapply(selecoes, function(s) max(datas[s]))), Dias = sapply(selecoes, sum)), "periodos.csv")
w(data.frame(Recebe = rownames(fevd$Completa), round(fevd$Completa, 4), check.names = FALSE), "fevd_todos.csv")
w(data.frame(Recebe = rownames(fevd_fig8), round(fevd_fig8, 4), check.names = FALSE), "fevd_fig8.csv")
w(descr_per, "descritivas_periodos.csv"); w(blocos_cor, "blocos_correlacao.csv")
w(med_completa, "medidas_completo.csv"); w(med_mst_full, "medidas_mst.csv"); w(med_ggm_full, "medidas_parcial.csv"); w(med_mg, "medidas_market.csv")
w(katz_ggm_full, "katz_parcial.csv"); w(kpp_ggm_full, "kpp_parcial.csv"); w(com_ggm_full$resumo %>% mutate(Rede = "Correlacoes parciais"), "comunidades_resumo.csv")
w(tibble(Pais = names(com_ggm_full$memb), Comunidade = as.integer(com_ggm_full$memb), Grupo = grupo_de[names(com_ggm_full$memb)]), "comunidades_membros.csv")
w(data.frame(De = el_mst[, 1], Para = el_mst[, 2], Rho = E(mst_full)$rho, Dist = E(mst_full)$dist, Conf = E(mst_full)$conf, Intra = grupo_de[el_mst[, 1]] == grupo_de[el_mst[, 2]]), "arestas_mst.csv")
el_ggm <- as_edgelist(ggm_full$g); w(data.frame(De = el_ggm[, 1], Para = el_ggm[, 2], Pcor = E(ggm_full$g)$weight, Intra = grupo_de[el_ggm[, 1]] == grupo_de[el_ggm[, 2]], Conf_boot = valid_boot[chave_par(el_ggm[, 1], el_ggm[, 2])]), "arestas_parcial.csv")
w(nulos_full, "modelos_nulos.csv"); w(boot_resumo_full, "bootstrap_completo.csv"); w(ranks_full, "ranking_consolidado.csv")
w(res_mst_full %>% mutate(Camada_carteira = cart_full$camada, N_ativos_carteira = cart_full$n_ativos, Camada_carteira_corr = cart_full_corr$camada, N_ativos_carteira_corr = cart_full_corr$n_ativos,
                           Clique_market = length(cliques_mg[[1]]), Dens_market = edge_density(mg_full), Aglom_market = transitivity(mg_full, "global"), Theta = theta,
                           Arestas_GGM = ggm_full$n_pos, Neg_GGM = ggm_full$n_neg, Dens_GGM = edge_density(ggm_full$g), Intra_GGM = prop_intra(ggm_full$g), Pcor_media = ggm_full$pcor_media,
                           Lambda1_share = ev_full$values[1] / nb, Lambda2_share = ev_full$values[2] / nb, Rho_intra = ii_full["intra"], Rho_inter = ii_full["inter"],
                           Conf_MST_media = mean(E(mst_full)$conf), Conf_MST_90 = sum(E(mst_full)$conf >= 0.9), GGM_boot_valid = sum(valid_boot), GGM_intersec = sum(sig_fdr & valid_boot),
                           Katz_a = katz_ggm_full$a[1], Katz_lambda = katz_ggm_full$lambda_max[1]), "resumo_completo.csv")
w(tibble(Pais = names(cart_full$w), Peso = cart_full$w, Peso_corr = cart_full_corr$w[names(cart_full$w)], Nivel = med_mst_full$Nivel[match(names(cart_full$w), med_mst_full$Pais)]), "carteira_minvar.csv")
w(res_per, "resumo_periodos.csv"); w(med_per, "medidas_periodos.csv"); w(transicoes, "transicoes_periodos.csv"); w(top5, "top5_periodos.csv")
w(roll, "rolling_redes.csv"); w(roll_resumo, "rolling_resumo.csv"); w(centro_freq, "rolling_central.csv")
w(sens_cor, "sensibilidade_dependencia.csv"); w(sens_limiar, "sensibilidade_limiar.csv"); w(sens_katz, "sensibilidade_katz.csv")

# Tabelas LaTeX (xtable) de apoio
print(xtable(ranks_full %>% select(Pais, Grupo, Rank_medio, starts_with("r_")) %>% mutate(Rank_medio = round(Rank_medio, 1)), digits = 0),
      file = file.path(dir_out, paste0("tab_ranking", suf, ".tex")), include.rownames = FALSE, booktabs = TRUE, floating = FALSE)
print(xtable(res_per %>% select(Periodo, Dias, Rho_medio, L, Camada, Folhas, Intra_MST, Arestas_GGM, Dens_GGM, Q, NMI, Assort), digits = 3),
      file = file.path(dir_out, paste0("tab_periodos", suf, ".tex")), include.rownames = FALSE, booktabs = TRUE, floating = FALSE)

cat(sprintf("\nTempo total: %.1f min\n", as.numeric(difftime(Sys.time(), t_inicio, units = "mins"))))







