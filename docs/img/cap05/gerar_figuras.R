# ---------------------------------------------------------------------------
# Figuras da aula 5 (slides) — histogramas de dados reais + modelo ajustado
#
# Dados: MASS::bacteria, MASS::epil, MASS::birthwt. Fontes originais citadas
# no help() de cada base:
#   bacteria — A. Leach, Menzies School of Health Research (1999-2000);
#              Venables & Ripley (2002), Modern Applied Statistics with S.
#   epil     — Thall & Vail (1990), Biometrics 46, 657-671.
#   birthwt  — Baystate Medical Center (Springfield, Mass, 1986);
#              Hosmer & Lemeshow (1989), Applied Logistic Regression.
#
# Executar da raiz do livro:  Rscript img/cap05/gerar-figuras.R
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(ggplot2)
  library(MASS)
  library(ragg)
})

dir.create("img/cap05", showWarnings = FALSE)

teal   <- "#0d9488"
indigo <- "#4f46e5"
muted  <- "#64748b"
grid   <- "#eef2f8"

tema <- theme_minimal(base_size = 16.5, base_family = "Inter") +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(colour = grid, linewidth = 0.35),
    panel.grid.major.x = element_blank(),
    axis.text          = element_text(colour = muted, size = 14.5),
    axis.title         = element_text(colour = muted, size = 15),
    legend.position    = "top",
    legend.justification = "left",
    legend.text        = element_text(size = 14, colour = "#334155"),
    legend.key.size    = unit(1.1, "lines"),
    legend.margin      = margin(0, 0, 4, 0),
    plot.margin        = margin(4, 10, 2, 4),
    plot.background    = element_rect(fill = "transparent", colour = NA),
    panel.background   = element_rect(fill = "transparent", colour = NA)
  )

salvar <- function(p, arquivo, w = 6.4, h = 4.0) {
  ggsave(arquivo, p, width = w, height = h, dpi = 192, bg = "transparent")
}

# ---------------------------------------------------------------------------
# 1. Binomial — H. influenzae em crianças com otite media (MASS::bacteria)
#    31 criancas com 5 coletas cada; numero de coletas positivas.
# ---------------------------------------------------------------------------
b <- bacteria
b$pos <- as.integer(b$y == "y")
tot <- table(b$ID)
pos <- tapply(b$pos, b$ID, sum)
criancas <- data.frame(n = as.integer(tot), k = as.integer(pos))
d5 <- criancas[criancas$n == 5, ]
p_hat <- sum(d5$k) / (5 * nrow(d5))          # 0,813

obs_bin <- data.frame(k = 0:5,
                      freq = as.integer(table(factor(d5$k, levels = 0:5))))
obs_bin$prop <- obs_bin$freq / sum(obs_bin$freq)
mod_bin <- data.frame(k = 0:5, prop = dbinom(0:5, size = 5, prob = p_hat))

p_bin <- ggplot() +
  geom_col(data = obs_bin, aes(k, prop, fill = "Observado"),
           width = 0.68, colour = "white", linewidth = 0.25) +
  geom_line(data = mod_bin, aes(k, prop, colour = "Binomial(5; 0,81)"),
            linewidth = 0.85) +
  geom_point(data = mod_bin, aes(k, prop, colour = "Binomial(5; 0,81)"),
             size = 2.1) +
  scale_fill_manual(values = c(Observado = teal), name = NULL) +
  scale_colour_manual(values = c("Binomial(5; 0,81)" = indigo), name = NULL) +
  scale_x_continuous(breaks = 0:5, limits = c(-0.6, 5.6), expand = c(0, 0)) +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%"),
                     limits = c(0, 0.50), expand = c(0, 0)) +
  labs(x = "coletas positivas (de 5)", y = "proporção das crianças") +
  guides(fill = guide_legend(order = 1), colour = guide_legend(order = 2)) +
  tema +
  theme(panel.grid.major.x = element_line(colour = grid, linewidth = 0.35),
        legend.position = "top")

salvar(p_bin, "img/cap05/fig05_binomial.png")

# ---------------------------------------------------------------------------
# 2. Poisson — crises epilepticas em 2 semanas (MASS::epil)
#    59 pacientes x 4 periodos = 236 registros; media 8,25.
#    O eixo vai ate 48; 5 dos 236 valores ficam acima (max 102) — anotado.
# ---------------------------------------------------------------------------
y <- epil$y
lambda <- mean(y)
cortes <- seq(0, 48, by = 4)
## valores >= 48 (5 dos 236) ficam fora do eixo e sao apenas anotados
faixas <- cut(y, breaks = cortes, right = FALSE, include.lowest = TRUE)
obs_pois <- as.data.frame(table(faixas))
names(obs_pois) <- c("faixa", "freq")
obs_pois$x <- cortes[-length(cortes)] + 2
obs_pois$prop <- obs_pois$freq / length(y)
mod_pois <- data.frame(
  x = seq(2, 46, by = 4),
  prop = sapply(seq(0, 44, by = 4), function(i) ppois(i + 3, lambda) - ppois(i - 1, lambda))
)

p_pois <- ggplot() +
  geom_col(data = obs_pois, aes(x, prop, fill = "Observado"),
           width = 3.45, colour = "white", linewidth = 0.25) +
  geom_line(data = mod_pois, aes(x, prop, colour = "Poisson(8,25)"),
            linewidth = 0.85) +
  geom_point(data = mod_pois, aes(x, prop, colour = "Poisson(8,25)"),
             size = 2.1) +
  scale_fill_manual(values = c(Observado = teal), name = NULL) +
  scale_colour_manual(values = c("Poisson(8,25)" = indigo), name = NULL) +
  scale_x_continuous(breaks = seq(0, 48, by = 8), limits = c(-1, 49), expand = c(0, 0)) +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%"),
                     limits = c(0, 0.45), expand = c(0, 0)) +
  labs(x = "crises em 2 semanas", y = "proporção dos 236 períodos") +
  annotate("text", x = 48, y = 0.42, hjust = 1, size = 3.1, colour = muted,
           label = "5 valores acima de 48 (máx. 102)") +
  guides(fill = guide_legend(order = 1), colour = guide_legend(order = 2)) +
  tema

salvar(p_pois, "img/cap05/fig05_poisson.png")

# ---------------------------------------------------------------------------
# 3. Normal — peso ao nascer (MASS::birthwt), 189 bebes, 1986
#    media 2.945 g; dp 729 g; 31% abaixo de 2.500 g (normal prevê 27%).
# ---------------------------------------------------------------------------
mu <- mean(birthwt$bwt)
sd_bwt <- sd(birthwt$bwt)

larg <- 150
p_norm <- ggplot(birthwt, aes(x = bwt)) +
  geom_histogram(aes(y = after_stat(count) / sum(count), fill = "Observado"),
                 binwidth = larg, boundary = 0, colour = "white", linewidth = 0.25) +
  stat_function(aes(colour = "Normal(2.945; 729)"),
                fun = function(x) dnorm(x, mean = mu, sd = sd_bwt) * larg,
                linewidth = 0.9, n = 300) +
  geom_vline(xintercept = 2500, linetype = "dashed", colour = "#94a3b8",
             linewidth = 0.45) +
  annotate("text", x = 2440, y = 0.113, hjust = 1, size = 3.0, colour = muted,
           label = "2.500 g") +
  scale_fill_manual(values = c(Observado = teal), name = NULL) +
  scale_colour_manual(values = c("Normal(2.945; 729)" = indigo), name = NULL) +
  scale_x_continuous(breaks = seq(1000, 5000, by = 1000),
                     limits = c(600, 5100), expand = c(0, 0)) +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%"),
                     breaks = seq(0, 0.12, by = 0.02),
                     limits = c(0, 0.125), expand = c(0, 0)) +
  labs(x = "peso ao nascer (g)", y = "proporção dos 189 bebês") +
  guides(fill = guide_legend(order = 1), colour = guide_legend(order = 2)) +
  tema

salvar(p_norm, "img/cap05/fig05_normal.png")

cat("Figuras geradas em img/cap05/\n")
