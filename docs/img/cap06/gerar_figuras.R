# ---------------------------------------------------------------------------
# Figuras do capítulo/aula 6 — testes diagnósticos
#
# Modelo ilustrativo: biomarcador contínuo, saudáveis ~ N(40, 10) e doentes
# ~ N(60, 10). São as mesmas curvas usadas nos widgets diag-*.html.
# A simulação com 500 pessoas por grupo do capítulo tem a mesma estrutura;
# os números variam um pouco em torno dos valores teóricos (é a amostragem).
#
# Dados reais: aSAH (pROC) — 113 pacientes com hemorragia subaracnóidea
# aneurismática; desfecho funcional bom (72) ou ruim (41). Fonte: Turck N,
# Vutskits L, Sanchez-Pena P, et al. (2010) A multiparameter panel method for
# outcome prediction following aneurysmal subarachnoid hemorrhage.
# Intensive Care Medicine 36(1):107-115. doi:10.1007/s00134-009-1641-y.
# pROC: Robin X, Turck N, Hainard A, et al. (2011) BMC Bioinformatics 12:77.
#
# Executar da raiz do livro: Rscript img/cap06/gerar_figuras.R
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(ggplot2)
  library(pROC)
  library(patchwork)
  library(ragg)
})

dir.create("img/cap06", showWarnings = FALSE)

teal   <- "#0d9488"
indigo <- "#4f46e5"
amber  <- "#d97706"
verde  <- "#1b9e77"
laranja<- "#d95f02"
muted  <- "#64748b"
grid   <- "#eef2f8"
ink    <- "#0b1220"

num <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
eixo01 <- function(v) ifelse(v == 0 | v == 1, formatC(v, format = "f", digits = 0, decimal.mark = ","),
                             formatC(v, format = "f", digits = 2, decimal.mark = ","))

tema <- theme_minimal(base_size = 16.5, base_family = "Inter") +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(colour = grid, linewidth = 0.35),
    panel.grid.major.x = element_line(colour = grid, linewidth = 0.3),
    axis.text          = element_text(colour = muted, size = 13.5),
    axis.title         = element_text(colour = muted, size = 14),
    legend.position    = "top",
    legend.justification = "left",
    legend.text        = element_text(size = 12.5, colour = "#334155"),
    legend.key.size    = unit(1.0, "lines"),
    legend.margin      = margin(0, 0, 2, 0),
    plot.margin        = margin(4, 8, 2, 4),
    plot.background    = element_rect(fill = "transparent", colour = NA),
    panel.background   = element_rect(fill = "transparent", colour = NA)
  )

salvar <- function(p, arquivo, w, h) {
  ggsave(arquivo, p, width = w, height = h, dpi = 192, bg = "transparent")
}

# ---------------------------------------------------------------------------
# 1. O ponto de corte em três posições (curvas teóricas)
# ---------------------------------------------------------------------------
cortes <- c(30, 50, 70)
x <- sort(unique(c(seq(10, 90, by = 0.15), cortes)))
d <- do.call(rbind, lapply(cortes, function(cc) {
  data.frame(
    x = x, corte = cc,
    saudavel = dnorm(x, 40, 10),
    doente   = dnorm(x, 60, 10),
    sens     = 100 * (1 - pnorm((cc - 60) / 10)),
    espec    = 100 * pnorm((cc - 40) / 10)
  )
}))
d$fn <- ifelse(d$x <= d$corte, d$doente, 0)
d$fp <- ifelse(d$x >= d$corte, d$saudavel, 0)
rotulos <- sprintf("corte %d\nsens %s%% · espec %s%%", cortes,
                   num(100 * (1 - pnorm((cortes - 60) / 10))),
                   num(100 * pnorm((cortes - 40) / 10)))
d$painel <- factor(
  sprintf("corte %d\nsens %s%% · espec %s%%", d$corte, num(d$sens), num(d$espec)),
  levels = rotulos
)

p_corte <- ggplot(d, aes(x)) +
  geom_area(aes(y = saudavel), fill = verde, alpha = 0.13) +
  geom_area(aes(y = doente), fill = laranja, alpha = 0.13) +
  geom_area(aes(y = fn), fill = laranja, alpha = 0.38) +
  geom_area(aes(y = fp), fill = verde, alpha = 0.38) +
  geom_line(aes(y = saudavel, colour = "Saudável"), linewidth = 0.75) +
  geom_line(aes(y = doente, colour = "Doente"), linewidth = 0.75) +
  geom_vline(aes(xintercept = corte), linewidth = 0.45, linetype = "dashed", colour = ink) +
  facet_wrap(~ painel, nrow = 1) +
  scale_colour_manual(values = c(Saudável = verde, Doente = laranja), name = NULL,
                       breaks = c("Saudável", "Doente")) +
  scale_x_continuous(breaks = c(20, 40, 60, 80), limits = c(10, 90), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 0.047), breaks = seq(0, 0.04, 0.01),
                     labels = function(v) formatC(v, format = "f", digits = 2, decimal.mark = ","),
                     expand = c(0, 0)) +
  labs(x = "valor do biomarcador", y = "densidade") +
  tema +
  theme(
    strip.text = element_text(size = 12, colour = ink, lineheight = 1.05,
                              margin = margin(2, 0, 4, 0)),
    panel.spacing = unit(1.0, "lines"),
    legend.text = element_text(size = 12)
  )

salvar(p_corte, "img/cap06/fig06_corte.png", 8.6, 3.5)

# ---------------------------------------------------------------------------
# 2. Sensibilidade, especificidade e J ao longo do corte (dois painéis)
# ---------------------------------------------------------------------------
cortes2 <- seq(15, 95, by = 0.25)
j <- data.frame(
  corte = cortes2,
  sens  = 100 * (1 - pnorm((cortes2 - 60) / 10)),
  espec = 100 * pnorm((cortes2 - 40) / 10)
)
j$J <- j$sens + j$espec - 100

long <- rbind(
  data.frame(corte = j$corte, valor = j$sens,  indicador = "Sensibilidade"),
  data.frame(corte = j$corte, valor = j$espec, indicador = "Especificidade")
)
long$indicador <- factor(long$indicador, levels = c("Sensibilidade", "Especificidade"))

p_youden_sens <- ggplot(long, aes(corte, valor, colour = indicador)) +
  geom_line(linewidth = 0.95) +
  geom_vline(xintercept = 50, linetype = "dotted", colour = "#94a3b8", linewidth = 0.45) +
  scale_colour_manual(values = c(Sensibilidade = laranja, Especificidade = verde), name = NULL) +
  scale_x_continuous(breaks = seq(20, 90, by = 10), limits = c(15, 95), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 100, by = 20), limits = c(0, 100), expand = c(0, 0)) +
  labs(x = NULL, y = "valor (%)") +
  tema +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        axis.title.x = element_blank())

p_youden_j <- ggplot(j, aes(corte, J)) +
  geom_area(fill = amber, alpha = 0.18) +
  geom_line(colour = amber, linewidth = 1.1) +
  geom_vline(xintercept = 50, linetype = "dotted", colour = "#94a3b8", linewidth = 0.45) +
  annotate("point", x = 50, y = 68.27, colour = amber, size = 2.8) +
  annotate("text", x = 50, y = 77, label = "máx. J = 68,3% (corte 50)",
           colour = "#92400e", size = 3.2, fontface = "bold", hjust = 0.5) +
  annotate("text", x = 17, y = 92, label = "J = sens. + espec. − 100",
           colour = amber, size = 3.2, fontface = "bold", hjust = 0) +
  scale_x_continuous(breaks = seq(20, 90, by = 10), limits = c(15, 95), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 80, by = 20), limits = c(0, 100), expand = c(0, 0)) +
  labs(x = "ponto de corte", y = "J (%)") +
  tema

p_youden <- p_youden_sens / p_youden_j + plot_layout(heights = c(2, 1))
salvar(p_youden, "img/cap06/fig06_youden.png", 6.6, 5.7)

# ---------------------------------------------------------------------------
# 3. Três testes, três curvas ROC (AUC)
# ---------------------------------------------------------------------------
seps <- c(20, 12, 5)
nomes <- c("bom", "médio", "fraco")
roc_df <- do.call(rbind, lapply(seq_along(seps), function(i) {
  dd <- seps[i]
  cc <- seq(-40, 140, by = 0.5)
  fpr <- 1 - pnorm((cc - 40) / 10)
  tpr <- 1 - pnorm((cc - (40 + dd)) / 10)
  data.frame(fpr = c(0, fpr, 1), tpr = c(0, tpr, 1),
             teste = sprintf("%s · AUC %s", nomes[i],
                             num(pnorm(dd / (10 * sqrt(2))), 2)))
}))
roc_df$teste <- factor(roc_df$teste, levels = unique(roc_df$teste))

p_roc <- ggplot(roc_df, aes(fpr, tpr, colour = teste)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              colour = "#94a3b8", linewidth = 0.45) +
  geom_line(linewidth = 0.95) +
  scale_colour_manual(values = c(teal, indigo, amber), name = NULL) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25),
                     labels = eixo01,
                     expand = c(0.01, 0)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25),
                     labels = eixo01,
                     expand = c(0.01, 0)) +
  labs(x = "1 − especificidade", y = "sensibilidade") +
  tema +
  theme(panel.grid.major.x = element_line(colour = grid, linewidth = 0.3))

salvar(p_roc, "img/cap06/fig06_roc.png", 6.6, 4.8)

# ---------------------------------------------------------------------------
# 4. O VPP depende da prevalência
# ---------------------------------------------------------------------------
prev <- seq(0.001, 0.40, by = 0.0005)
sens <- 0.90; espec <- 0.90
ppv <- sens * prev / (sens * prev + (1 - espec) * (1 - prev))
npv <- espec * (1 - prev) / (espec * (1 - prev) + (1 - sens) * prev)
pv <- rbind(
  data.frame(prev = prev, valor = 100 * ppv, indicador = "VPP"),
  data.frame(prev = prev, valor = 100 * npv, indicador = "VPN")
)
pv$indicador <- factor(pv$indicador, levels = c("VPP", "VPN"))

pontos <- data.frame(prev = c(0.01, 0.01, 0.20, 0.20),
                     ind = c("VPP", "VPN", "VPP", "VPN"))
pontos$valor <- ifelse(pontos$ind == "VPP",
  sens * pontos$prev / (sens * pontos$prev + (1 - espec) * (1 - pontos$prev)) * 100,
  espec * (1 - pontos$prev) / (espec * (1 - pontos$prev) + (1 - sens) * pontos$prev) * 100)

p_prev <- ggplot(pv, aes(prev * 100, valor, colour = indicador)) +
  geom_vline(xintercept = c(1, 20), linetype = "dotted", colour = "#cbd5e1", linewidth = 0.4) +
  geom_line(linewidth = 0.95) +
  geom_point(data = pontos, aes(prev * 100, valor, colour = ind), size = 2.2,
             show.legend = FALSE) +
  annotate("text", x = 1.4, y = 4, label = "VPP 8,3%", colour = indigo, size = 3.1,
           fontface = "bold", hjust = 0) +
  annotate("text", x = 1.4, y = 89, label = "VPN 99,9%", colour = teal, size = 3.1,
           fontface = "bold", hjust = 0) +
  annotate("text", x = 20.6, y = 58, label = "VPP 69,2%", colour = indigo, size = 3.1,
           fontface = "bold", hjust = 0) +
  annotate("text", x = 20.6, y = 88, label = "VPN 97,3%", colour = teal, size = 3.1,
           fontface = "bold", hjust = 0) +
  annotate("text", x = 1.3, y = 52, label = "1%", colour = muted, size = 3.0, hjust = 0) +
  scale_colour_manual(values = c(VPP = indigo, VPN = teal), name = NULL) +
  scale_x_continuous(breaks = seq(0, 40, by = 10), limits = c(0, 40), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 100, by = 20), limits = c(0, 100), expand = c(0, 0)) +
  labs(x = "prevalência da doença (%)", y = "valor preditivo (%)") +
  tema

salvar(p_prev, "img/cap06/fig06_prevalencia.png", 6.6, 4.3)

# ---------------------------------------------------------------------------
# 5. Dados reais: s100b na hemorragia subaracnóidea aneurismática (pROC::aSAH)
# ---------------------------------------------------------------------------
data(aSAH, package = "pROC")
curva <- roc(aSAH$outcome, aSAH$s100b, quiet = TRUE, levels = c("Good", "Poor"),
             direction = "<")
auc_obs <- as.numeric(auc(curva))
ic_obs  <- as.numeric(ci.auc(curva))
co      <- coords(curva, "best", best.method = "youden",
                  ret = c("threshold", "sensitivity", "specificity"))

p_dist <- ggplot(aSAH, aes(x = s100b, y = outcome, colour = outcome)) +
  geom_boxplot(outlier.shape = NA, width = 0.5, alpha = 0.20, colour = "#334155",
               linewidth = 0.35, fill = NA, orientation = "y") +
  geom_jitter(height = 0.13, width = 0, size = 1.15, alpha = 0.55) +
  scale_x_log10(limits = c(0.028, 2.6),
                breaks = c(0.05, 0.1, 0.2, 0.5, 1, 2),
                labels = c("0,05", "0,1", "0,2", "0,5", "1", "2")) +
  scale_y_discrete(labels = c(Good = "bom", Poor = "ruim")) +
  scale_colour_manual(values = c(Good = verde, Poor = laranja), guide = "none") +
  labs(title = "s100b por desfecho", x = "s100b", y = NULL) +
  tema +
  theme(plot.title = element_text(size = 14, colour = ink, face = "bold"),
        panel.grid.major.y = element_blank())

roc_df2 <- data.frame(
  fpr = c(0, 1 - curva$specificities, 1),
  tpr = c(0, curva$sensitivities, 1)
)
roc_df2 <- roc_df2[order(roc_df2$fpr, roc_df2$tpr), ]

p_roc2 <- ggplot(roc_df2, aes(fpr, tpr)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              colour = "#94a3b8", linewidth = 0.45) +
  geom_step(colour = teal, linewidth = 0.95, direction = "hv") +
  annotate("point", x = 1 - co$specificity, y = co$sensitivity, colour = amber, size = 2.6) +
  annotate("segment", x = 1 - co$specificity, y = 0, xend = 1 - co$specificity,
           yend = co$sensitivity, linetype = "dotted", colour = amber,
           linewidth = 0.45) +
  annotate("segment", x = 0, y = co$sensitivity, xend = 1 - co$specificity,
           yend = co$sensitivity, linetype = "dotted", colour = amber,
           linewidth = 0.45) +
  annotate("text", x = 0.62, y = 0.18,
           label = sprintf("AUC = %s\nIC 95%%: %s–%s",
                           num(auc_obs, 3), num(ic_obs[1], 3), num(ic_obs[3], 3)),
           colour = "#0f766e", size = 3.4, fontface = "bold") +
  annotate("text", x = 0.23, y = 0.84, label = sprintf("corte %s", num(co$threshold, 3)),
           colour = "#92400e", size = 3.1, hjust = 0) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25),
                     labels = eixo01,
                     expand = c(0.01, 0)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25),
                     labels = eixo01,
                     expand = c(0.01, 0)) +
  labs(title = "ROC do s100b", x = "1 − especificidade", y = "sensibilidade") +
  tema +
  theme(plot.title = element_text(size = 14, colour = ink, face = "bold"))

p_asah <- (p_dist | p_roc2) + plot_layout(widths = c(1, 1)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 14, colour = ink))
salvar(p_asah, "img/cap06/fig06_asah.png", 8.8, 3.9)

cat("Figuras geradas em img/cap06/\n")
