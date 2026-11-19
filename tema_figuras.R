# Tema e funções das figuras do artigo (textos em inglês). Usado pelos scripts 03, 04, 05, 07, 08 e 10 e pelos relatórios.
# Cada função recebe as tabelas que os scripts gravam em resultados/ e devolve um ggplot (ou grava o PNG).
suppressPackageStartupMessages({library(ggplot2); library(dplyr)})

# Fonte: Arial (padrão de revista); no Linux, a Liberation Sans tem as mesmas métricas.
FONTE_FIG <- local({ f <- tryCatch(unique(systemfonts::system_fonts()$family), error = function(e) character())
  if ("Arial" %in% f) "Arial" else if ("Liberation Sans" %in% f) "Liberation Sans" else "sans" })

theme_paper <- function(base_size = 9) {
  theme_classic(base_size = base_size, base_family = FONTE_FIG) %+replace%
    theme(axis.line = element_line(linewidth = .3, colour = "grey15"),
          axis.ticks = element_line(linewidth = .3, colour = "grey15"),
          axis.text = element_text(colour = "grey15", size = rel(.9)),
          axis.title = element_text(colour = "grey5"),
          strip.background = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0, size = rel(.95), margin = margin(2, 0, 4, 0)),
          legend.key.size = unit(.38, "cm"), legend.title = element_text(size = rel(.9)),
          legend.text = element_text(size = rel(.85)), legend.background = element_blank(),
          panel.spacing = unit(.8, "lines"), plot.margin = margin(6, 10, 6, 6))
}
salva <- function(p, arq, w, h) ggsave(arq, p, width = w, height = h, dpi = 300, device = ragg::agg_png, bg = "white")

# Cores
COR_CHUVA <- "#3B6E9C"; COR_SECO <- c("#F1E4C8", "#D8B07A", "#A86F3A", "#5E3A1E")   # azul-aço e terra
COR_NEG <- "#3B6E9C"; COR_POS <- "#B5452F"                                           # efeito: diminui / aumenta
COR_BANDA <- c(simult = "grey85", pontual = "grey65")
JANELA <- function(...) annotate("rect", xmin = 110, xmax = 160, ymin = -Inf, ymax = Inf, fill = "grey50", alpha = .08, ...)

# Rótulos em inglês
LAB_DAS <- "Days after sowing"
ROT_SOFR <- c(wet = "Rain day", dry_run = "Ongoing dry spell (d)", trans7 = "Rain/dry transitions (7 d)",
              isol7 = "Isolated rains (7 d)", rain7 = "7-d rainfall (mm)", h_rh90 = "Hours RH ≥ 90%",
              h_fav = "Favourable hours (20–28 °C)", night_wet = "Wet night (≥ 6 h RH ≥ 90%)",
              tmean = "Mean temperature (°C)")
LAB_EXP <- c(veranico = "Ongoing dry spell (d)", chuva = "Daily rainfall (mm)")
REG_EN <- c("Oeste da BA" = "Western BA", "MT médio-norte" = "Central-north MT", "MT oeste/Parecis" = "Western MT (Parecis)",
            "MT sudeste" = "Southeastern MT", "Chapadão (MS/GO)" = "Chapadão (MS/GO)", "Sudoeste de GO" = "Southwestern GO",
            "Leste de GO/DF" = "Eastern GO/DF")
data_en <- function(ddmm) { d <- as.integer(substr(ddmm, 1, 2)); m <- as.integer(substr(ddmm, 4, 5)); paste(d, month.abb[m]) }

# ---- Figura descritiva: veranicos × DAS em blocos de 5 dias, epidemias ordenadas pela severidade ----
fig_veranico_blocos <- function(S, D0 = 60L, W = 5L) {
  g <- S$g; ord <- order(g$sev_final); n <- nrow(g)
  niv <- c(sprintf("Rain (≥ %s mm)", S$lim_chuva), "Dry 1–4 d", "Dry 5–9 d", "Dry 10–14 d", "Dry ≥ 15 d")
  M <- S$dry_run[ord, ]; colnames(M) <- S$das
  db <- tibble::as_tibble(M, .name_repair = "minimal") |> mutate(pos = seq_len(n)) |>
    tidyr::pivot_longer(-pos, names_to = "das", values_to = "v") |> mutate(das = as.integer(das)) |> filter(das >= D0) |>
    mutate(cl = as.integer(cut(v, c(-Inf, 0, 4, 9, 14, Inf))), bloco = pmin(D0 + ((das - D0) %/% W) * W, 160L - W)) |>
    group_by(pos, bloco) |> summarise(cl = { t <- tabulate(cl, 5); max(which(t == max(t))) }, .groups = "drop") |>
    mutate(classe = factor(niv[cl], levels = niv))
  tr <- ntile(g$sev_final, 3)[ord]; ter <- c(sum(tr == 1), sum(tr <= 2)) + .5
  q1 <- ggplot(db, aes(bloco + W / 2, pos, fill = classe)) + geom_tile(width = W, height = 1) +
    geom_hline(yintercept = ter, colour = "white", linewidth = 1) +
    annotate("rect", xmin = 110, xmax = 160, ymin = .5, ymax = n + .5, fill = NA, colour = "grey10", linewidth = .5) +
    scale_fill_manual(values = c(COR_CHUVA, COR_SECO), name = NULL, drop = FALSE) +
    scale_x_continuous(breaks = seq(D0, 160, 10), expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0)) +
    labs(x = paste(LAB_DAS, "(5-day blocks)"), y = sprintf("Epidemics (n = %d), ranked by final severity", n)) +
    theme_paper() + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank(),
                          legend.position = "top") + guides(fill = guide_legend(nrow = 1))
  q2 <- ggplot(tibble(pos = seq_len(n), sev = g$sev_final[ord], t = c("Low", "Medium", "High")[tr]), aes(sev, pos, fill = t)) +
    geom_col(orientation = "y", width = .8, show.legend = FALSE) + geom_hline(yintercept = ter, colour = "grey60", linewidth = .3) +
    annotate("text", x = 72, y = c(mean(c(.5, ter[1])), mean(ter), mean(c(ter[2], n + .5))), label = c("Low", "Medium", "High"),
             angle = -90, size = 2.9, colour = "grey25", family = FONTE_FIG) +
    scale_fill_manual(values = c(Low = "grey75", Medium = "grey55", High = "grey30")) +
    scale_x_continuous(breaks = c(0, 30, 60)) + scale_y_continuous(expand = c(0, 0)) + coord_cartesian(xlim = c(0, 75), clip = "off") +
    labs(x = "Final severity (%)", y = NULL) + theme_paper() +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank())
  patchwork::wrap_plots(q1, q2, widths = c(5, 1))
}

# Versão diária (0–160 DAS) com o nome de cada ensaio (apoio)
fig_veranico_diario <- function(S) {
  g <- S$g; ord <- order(g$sev_final)
  lab <- sprintf("%s %s · %s", g$safra, g$municipio, substr(g$empresa, 1, 18))[ord]
  M <- S$dry_run[ord, ]; colnames(M) <- S$das
  niv <- c(sprintf("Rain (≥ %s mm)", S$lim_chuva), "Dry 1–4 d", "Dry 5–9 d", "Dry 10–14 d", "Dry ≥ 15 d")
  d <- tibble::as_tibble(M, .name_repair = "minimal") |> mutate(ep = factor(lab, levels = lab)) |>
    tidyr::pivot_longer(-ep, names_to = "das", values_to = "v") |> mutate(das = as.integer(das),
    classe = factor(niv[as.integer(cut(v, c(-Inf, 0, 4, 9, 14, Inf)))], levels = niv))
  p1 <- ggplot(d, aes(das, ep, fill = classe)) + geom_raster() +
    annotate("rect", xmin = 109.5, xmax = 160.5, ymin = .5, ymax = length(lab) + .5, fill = NA, colour = "grey10", linewidth = .4) +
    scale_fill_manual(values = c(COR_CHUVA, COR_SECO), name = NULL, drop = FALSE) +
    scale_x_continuous(breaks = seq(0, 160, 20), expand = c(0, 0)) +
    labs(x = LAB_DAS, y = NULL) + theme_paper(8) +
    theme(axis.text.y = element_text(size = 4.5), axis.line.y = element_blank(), axis.ticks.y = element_blank(), legend.position = "top") +
    guides(fill = guide_legend(nrow = 1))
  p2 <- ggplot(tibble(ep = factor(lab, levels = lab), sev = g$sev_final[ord]), aes(sev, ep)) + geom_col(fill = "grey40", width = .8) +
    labs(x = "Final severity (%)", y = NULL) + theme_paper(8) +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank())
  patchwork::wrap_plots(p1, p2, widths = c(5, 1))
}

# ---- SoFR: γ(t) com banda pontual (escura) e simultânea (clara) ----
fig_sofr <- function(cc) {
  cc <- mutate(cc, rot = factor(ROT_SOFR[var], levels = ROT_SOFR))
  ggplot(cc, aes(das, gamma)) + JANELA() +
    geom_ribbon(aes(ymin = lo_sim, ymax = hi_sim), fill = COR_BANDA["simult"]) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = COR_BANDA["pontual"]) +
    geom_hline(yintercept = 0, linetype = 2, linewidth = .3) + geom_line(linewidth = .6) +
    facet_wrap(~rot, scales = "free_y", ncol = 3) + scale_x_continuous(breaks = seq(0, 160, 40)) +
    labs(x = LAB_DAS, y = expression(gamma(t)~"(effect on logit final severity)")) + theme_paper()
}
alt_sofr <- function(cc) 2.1 * ceiling(length(unique(cc$var)) / 3) + .5

# ---- Superfícies de DLNM (mgcv ou EpiExposure): efeito por dia relativo a exposição 0 ----
fig_superficie <- function(sup, exposicao, col_efeito = "efeito") {
  sup$z <- sup[[col_efeito]]; lim <- max(abs(sup$z), na.rm = TRUE)
  p <- ggplot(sup, aes(das, x, fill = z)) + geom_raster(interpolate = TRUE) +
    geom_contour(aes(z = z), colour = "grey25", linewidth = .15, bins = 8) +
    scale_fill_gradient2(low = COR_NEG, mid = "white", high = COR_POS, limits = c(-lim, lim), name = "Effect\n(logit/day)") +
    scale_x_continuous(breaks = seq(0, 160, 20), expand = c(0, 0)) +
    labs(x = LAB_DAS, y = LAB_EXP[exposicao]) + theme_paper()
  if (exposicao == "chuva") p + scale_y_continuous(trans = "log1p", breaks = c(0, 2, 5, 10, 20, 40, 60), expand = c(0, 0))
  else p + scale_y_continuous(expand = c(0, 0))
}

# Cortes: efeito por dia em valores fixos da exposição, com IC 95%
fig_cortes <- function(cc, exposicao, col = c(valor = "valor", efeito = "efeito", lo = "lo", hi = "hi")) {
  cc <- tibble(valor = round(cc[[col["valor"]]], 1), das = cc$das, efeito = cc[[col["efeito"]]], lo = cc[[col["lo"]]], hi = cc[[col["hi"]]])
  un <- if (exposicao == "chuva") "mm" else "d"
  cc$painel <- factor(paste(cc$valor, un), levels = paste(sort(unique(cc$valor)), un))
  ggplot(cc, aes(das, efeito)) + JANELA() + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") +
    geom_hline(yintercept = 0, linetype = 2, linewidth = .3) + geom_line(linewidth = .6) +
    facet_wrap(~painel, nrow = 1, scales = "free_y") + scale_x_continuous(breaks = seq(0, 160, 40)) +
    labs(x = LAB_DAS, y = "Effect vs no exposure (logit/day)") + theme_paper()
}

# EpiExposure: efeito acumulado em 110–160 DAS (exposição constante na janela vs 0)
fig_acumulado <- function(ac, exposicao) {
  p <- ggplot(ac, aes(x, efeito)) + geom_hline(yintercept = 0, linetype = 2, linewidth = .3) +
    geom_line(linewidth = .6) + geom_point(size = 1.4) +
    labs(x = LAB_EXP[exposicao], y = "Cumulative effect, 110–160 DAS (logit)") + theme_paper()
  if (exposicao == "chuva") p + scale_x_log10() else p + scale_x_continuous(breaks = seq(0, 20, 4))
}

# ---- Risco climatológico: % de anos com fim de ciclo intermitente por região × semeadura ----
fig_risco <- function(P) {
  ordem <- format(as.Date("2001-11-01") + 10 * 0:11, "%d/%m")
  P <- P |> mutate(sem = factor(data_en(sem_lab), levels = data_en(ordem)),
                   reg = factor(REG_EN[as.character(regiao)], levels = rev(REG_EN)))
  ggplot(P, aes(sem, reg, fill = prob_intermitente)) + geom_tile(colour = "white", linewidth = .6) +
    geom_text(aes(label = sprintf("%.0f", 100 * prob_intermitente), colour = prob_intermitente > .6), size = 2.6,
              family = FONTE_FIG, show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15")) +
    scale_fill_gradient(low = "#F7F3EA", high = COR_POS, limits = c(0, 1), labels = scales::percent, name = "% of years") +
    labs(x = "Sowing date", y = NULL) + theme_paper() +
    theme(axis.line = element_blank(), axis.ticks = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
}
