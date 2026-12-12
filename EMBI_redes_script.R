# ============================================================
# Finanças Empíricas II – Redes de spreads soberanos EMBI
# Correlações, árvore geradora mínima (MST), centralidades,
# comunidades, inferência bootstrap e dinâmica temporal
# ============================================================
# Dados: séries diárias EMBI para 17 países latino-americanos.
# Os índices compostos Global e Latin são excluídos da rede
# para evitar misturar agregados com seus próprios países componentes.
# A análise usa variações diárias dos spreads em pontos-base (bps),
# não retornos percentuais de preços.
# Entrada padrão: arquivo EMBI_8-nov-26.xlsx na pasta indicada abaixo.
# Saídas: subpasta aula4_embi junto à planilha.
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

# Períodos: [início, 2020-01-01), [2020-01-01, 2022-01-01), [2022-01-01, fim]
cortes      <- as.Date(c("2020-01-01", "2022-01-01"))
frac_limiar <- 0.25    # market graph: fração das arestas mais fortes (limiar theta = quantil 75% da amostra completa)
alpha_sig   <- 0.05    # FDR (Benjamini-Hochberg) para as arestas da rede de correlações parciais
phi_katz    <- 0.75    # Katz-Bonacich: a = phi / lambda_max (phi < 1 garante convergência)
B_boot      <- 1000    # réplicas do bootstrap em blocos
bloco_boot  <- 20      # comprimento do bloco (dias)
B_nulo      <- 1000    # redes nulas (Erdős-Rényi e modelo de configuração)
janela      <- 250     # janela móvel (~1 ano útil)
passo       <- 5       # passo da janela móvel (dias)
modo_teste  <- FALSE
if (modo_teste) { B_boot <- 50; B_nulo <- 50; passo <- 50 }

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
stopifnot("Data" %in% names(dados_brutos), all(dicionario$Codigo %in% names(dados_brutos)))
dados <- dados_brutos %>%
  select(Data, all_of(dicionario$Codigo)) %>%
  mutate(across(-Data, as.numeric)) %>%
  arrange(Data)
stopifnot(!anyNA(dados$Data), !anyDuplicated(dados$Data))
log_limpeza <- tibble(Etapa = "Leitura do Excel (séries diárias de spreads)", Linhas = nrow(dados), Series = ncol(dados) - 1)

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
ordem_paises <- dicionario$Sigla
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
per_id  <- cut(datas, breaks = c(as.Date("1900-01-01"), cortes, as.Date("2100-01-01")),
               labels = c("P1", "P2", "P3"), right = FALSE)
selecoes <- list(Completa = rep(TRUE, n_ret), P1 = per_id == "P1", P2 = per_id == "P2", P3 = per_id == "P3")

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

rot_per  <- c(Completa = tr("Amostra completa", "Full sample"), P1 = tr("Pré-2020", "Pre-2020"),
              P2 = tr("2020 a 2021", "2020 to 2021"), P3 = tr("2022 em diante", "2022 onwards"))
periodos <- c("P1", "P2", "P3")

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
       subtitle = tr("Ordem: América do Sul, América Central, Caribe, América do Norte", "Order: South America, Central America, Caribbean, North America"), x = NULL, y = NULL) +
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
     main = sprintf(tr("Comunidades de Louvain na rede de correlações parciais: %d comunidades, Q = %.3f\npartição por sub-região (4 grupos): Q = %.3f; NMI entre as duas partições = %.2f",
                       "Louvain communities in the partial-correlation network: %d communities, Q = %.3f\ngeographic sub-region partition (4 groups): Q = %.3f; NMI between the two partitions = %.2f"),
                   com_ggm_full$resumo$k, com_ggm_full$resumo$Q, com_ggm_full$resumo$Q_inst, com_ggm_full$resumo$NMI), cex.main = 1)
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
  labs(title = tr("Postos dos 17 países em 12 medidas de rede (amostra completa; paises ordenados pelo posto médio)",
                  "Ranks of 17 sovereign spreads in 12 network measures (full sample; countries ordered by mean rank)"), x = NULL, y = NULL) +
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
transicoes <- tibble(De = c("P1", "P2", "P1"), Para = c("P2", "P3", "P3")) %>% rowwise() %>%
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
png(fig("mst_periodos"), width = 2400, height = 1000, res = 95)
par(mfrow = c(1, 3), mar = c(0.5, 0.5, 3, 0.5))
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
                        mutate(Periodo = factor(rot_per[Periodo], levels = rot_per[periodos])))
g_s1 <- ggplot(slope_df, aes(Periodo, Autovetor, group = Pais, color = Grupo)) + geom_line(alpha = 0.7) + geom_point() +
  geom_text_repel(data = slope_df %>% filter(Periodo == levels(slope_df$Periodo)[3]), aes(label = Pais), size = 2.8, nudge_x = 0.25, direction = "y", segment.alpha = 0.3, max.overlaps = 30) +
  scale_color_manual(values = cores_plot) + labs(title = tr("Centralidade de autovetor (grafo completo)", "Eigenvector centrality (complete graph)"), subtitle = tr("carga normalizada na 1ª componente principal", "normalised loading on the first principal component"), x = NULL, y = tr("Carga normalizada", "Normalised loading")) + tema
g_s2 <- ggplot(slope_df, aes(Periodo, Forca_bruta_GGM, group = Pais, color = Grupo)) + geom_line(alpha = 0.7) + geom_point() +
  geom_text_repel(data = slope_df %>% filter(Periodo == levels(slope_df$Periodo)[3]), aes(label = Pais), size = 2.8, nudge_x = 0.25, direction = "y", segment.alpha = 0.3, max.overlaps = 30) +
  scale_color_manual(values = cores_plot) + labs(title = tr("Soma das correlações parciais positivas", "Sum of positive partial correlations"), subtitle = tr("dependência direta, sem filtro de significância", "direct dependence, no significance filter"), x = NULL, y = tr("Soma das correlações parciais", "Sum of partial correlations")) + tema


p_cp <- (g_s1 + g_s2) + 
  plot_layout(guides = "collect") + 
  plot_annotation(theme = theme(legend.position = "bottom"))

ggsave(fig("centralidade_periodos"), p_cp, width = 13, height = 6.5, dpi = 150, bg = "white")

# Figura: redes de correlações parciais por período
png(fig("parcial_periodos"), width = 2400, height = 1000, res = 95)
par(mfrow = c(1, 3), mar = c(0.5, 0.5, 3, 0.5))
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
                      PC1_SouthAmerica = mean(v1[grupo_de[paises] == "South America"]) / max(v1), PC1_CentralAmerica = mean(v1[grupo_de[paises] == "Central America"]) / max(v1),
                      PC1_Caribbean = mean(v1[grupo_de[paises] == "Caribbean"]) / max(v1), PC1_NorthAmerica = mean(v1[grupo_de[paises] == "North America"]) / max(v1))
  arestas_ant <- ar; arestas_roll[[i]] <- ar
}
roll <- bind_rows(roll)
cat(sprintf("%d janelas de %d dias (passo %d), de %s a %s\n", nrow(roll), janela, passo, format(min(roll$Data)), format(max(roll$Data))))
roll_resumo <- roll %>% mutate(Periodo = as.character(cut(Data, breaks = c(as.Date("1900-01-01"), cortes, as.Date("2100-01-01")), labels = periodos, right = FALSE))) %>%
  group_by(Periodo) %>% summarise(Janelas = n(), Rho_max = max(Rho_medio), Data_rho_max = Data[which.max(Rho_medio)], Rho_medio = mean(Rho_medio),
                                  Rho_intra = mean(Rho_intra), Rho_inter = mean(Rho_inter),
                                  L_min = min(L), Data_L_min = Data[which.min(L)], L_medio = mean(L), Sobrev_media = mean(Sobrev, na.rm = TRUE), Sobrev_ano_media = mean(Sobrev_ano, na.rm = TRUE),
                                  Intra_MST = mean(Intra_MST), Dens_market = mean(Dens_market), Arestas_GGM = mean(Arestas_GGM), Pcor_media = mean(Pcor_media),
                                  PC1_SouthAmerica = mean(PC1_SouthAmerica), PC1_CentralAmerica = mean(PC1_CentralAmerica), PC1_Caribbean = mean(PC1_Caribbean), PC1_NorthAmerica = mean(PC1_NorthAmerica), .groups = "drop")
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
g_roll <- ggplot(roll_longo, aes(Data, Valor)) + geom_line(color = "#1b4f72") +
  geom_line(data = roll_longo %>% filter(Medida == levels(Medida)[1]), aes(y = Rho_intra), color = "#c0392b", linewidth = 0.4) +
  geom_line(data = roll_longo %>% filter(Medida == levels(Medida)[1]), aes(y = Rho_inter), color = "#27ae60", linewidth = 0.4) +
  geom_vline(xintercept = cortes, linetype = "dashed", color = "grey40") +
  facet_wrap(~ Medida, scales = "free_y", ncol = 4) +
  labs(title = sprintf(tr("Medidas de rede em janelas móveis de %d dias (passo %d); linhas: 01/2020 e 01/2022", "Network measures in %d-day rolling windows (step %d); lines: Jan 2020 and Jan 2022"), janela, passo), x = NULL, y = NULL) + tema
ggsave(fig("rolling_redes"), g_roll, width = 14, height = 6.8, dpi = 150, bg = "white")

# Figura: centralidade de autovetor média por grupo em janelas
pc_grp <- roll %>% select(Data, PC1_SouthAmerica, PC1_CentralAmerica, PC1_Caribbean, PC1_NorthAmerica) %>%
  pivot_longer(-Data, names_to = "Grupo", values_to = "PC1") %>%
  mutate(Grupo = factor(traduz_grupo(c(PC1_SouthAmerica = "South America", PC1_CentralAmerica = "Central America", PC1_Caribbean = "Caribbean", PC1_NorthAmerica = "North America")[Grupo]), levels = names(cores_plot)))
g_pcg <- ggplot(pc_grp, aes(Data, PC1, color = Grupo)) + geom_line(linewidth = 0.9) + geom_vline(xintercept = cortes, linetype = "dashed", color = "grey40") +
  scale_color_manual(values = cores_plot) +
  labs(title = tr("Centralidade de autovetor média por grupo (janelas de 250 dias)", "Mean eigenvector centrality by group (250-day windows)"), x = NULL, y = tr("Carga média normalizada", "Mean normalised loading")) + tema
# Mapa de postos da centralidade de autovetor ao longo do tempo
rank_roll <- t(apply(pc1_roll, 1, function(x) rank(-x, ties.method = "min")))
rank_longo <- as.data.frame(rank_roll) %>% mutate(Data = roll$Data) %>% pivot_longer(-Data, names_to = "Pais", values_to = "Posto") %>%
  mutate(Pais = factor(Pais, levels = rev(ordem_paises)))
g_rr <- ggplot(rank_longo, aes(Data, Pais, fill = Posto)) + geom_tile(width = 9) + geom_vline(xintercept = cortes, linetype = "dashed", color = "white") +
  scale_fill_viridis_c(direction = -1, option = "C", name = tr("Posto", "Rank")) +
  labs(title = tr("Posto de cada país na centralidade de autovetor, janelas de 250 dias (1 = mais central)", "Each country's centrality rank, 250-day windows (1 = most central)"), x = NULL, y = NULL) +
  tema + theme(axis.text.y = element_text(color = cores_grupo[grupo_de[rev(ordem_paises)]], face = "bold", size = 8), legend.position = "right")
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
# 11. Exportação
# ------------------------------------------------------------
cat("\n========== EXPORTAÇÃO ==========\n")
w <- function(df, nome) write.csv(df, file.path(dir_out, nome), row.names = FALSE)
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







