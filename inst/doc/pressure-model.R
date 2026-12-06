## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  message = FALSE, warning = FALSE,
  fig.width = 6, fig.height = 5, fig.align = "center"
)

## ----libraries----------------------------------------------------------------
library(ggmosaic2)
# Short Sex labels, so they fit in the narrow columns of three-way mosaics
HEC <- HairEyeColor
dimnames(HEC)$Sex <- c("M", "F")
hec <- as.data.frame(HEC)
theme_set(theme_mosaic(base_size = 12))

## ----grid-helper, include = FALSE---------------------------------------------
# Arrange several ggplots in a grid (without extra packages)
show_grid <- function(plots, nrow, ncol) {
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow, ncol)))
  for (i in seq_along(plots)) {
    print(plots[[i]], vp = grid::viewport(layout.pos.row = (i - 1) %/% ncol + 1,
                                          layout.pos.col = (i - 1) %% ncol + 1))
  }
}

## ----pressure-energy, echo = FALSE, fig.width = 6.5, fig.height = 4.5---------
# Friendly (1995), Fig. 2: the same observations at ambient pressure (left)
# and compressed to height p (right)
n_red <- sum(hec$Freq[hec$Hair == "Red"])
p <- n_red / sum(hec$Freq)
set.seed(1995)
gas <- data.frame(x = runif(n_red, 0.06, 0.94), y = runif(n_red, 0.01, 0.99))
gas <- rbind(transform(gas, chamber = "ambient"),
             transform(gas, x = x + 1.6, y = y * p, chamber = "compressed"))
ggplot() +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
           fill = NA, color = "black") +
  annotate("rect", xmin = 1.6, xmax = 2.6, ymin = 0, ymax = p,
           fill = "#B2182B", alpha = 0.12, color = "black") +
  annotate("segment", x = 1.55, xend = 2.65, y = p, yend = p, linewidth = 1.5) +
  annotate("segment", x = 2.1, xend = 2.1, y = 1, yend = p + 0.03,
           linetype = "dashed", color = "grey40",
           arrow = grid::arrow(length = grid::unit(2.5, "mm"), type = "closed")) +
  geom_point(data = gas, aes(x, y), size = 1.4) +
  annotate("text", x = 2.7, y = 1, hjust = 0, size = 3.5, parse = TRUE,
           label = "pressure(1) == 0") +
  annotate("text", x = 2.7, y = p + 0.06, hjust = 0, size = 3.5, parse = TRUE,
           label = "pressure(p) %prop% 1/p") +
  annotate("text", x = 2.7, y = 0.7, hjust = 0, size = 3.5, parse = TRUE,
           label = "energy == integral(over(dh, h), p, 1) ~~ '=' ~~ -log(p)") +
  annotate("label", x = 2.7, y = 0.45, hjust = 0, size = 3.3,
           label = "pressure  \u2194  observation density\nenergy  \u2194  \u2212log likelihood") +
  annotate("text", x = c(0.5, 2.1), y = -0.06, size = 3.3,
           label = c("p = 1", sprintf("p = %d/%d = %.2f", n_red, sum(hec$Freq), p))) +
  scale_x_continuous(limits = c(-0.05, 4.4), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 1, 0.2), limits = c(-0.09, 1.02)) +
  labs(x = NULL, y = "height = probability",
       title = sprintf("The %d red-haired people, at ambient pressure and compressed", n_red)) +
  guides(y = guide_axis(cap = "both")) +
  theme_classic(base_size = 11) +
  theme(axis.line.x = element_blank(), axis.ticks.x = element_blank(),
        axis.text.x = element_blank())

## ----oneway-observed----------------------------------------------------------
ggplot(hec, aes(x = product(Hair), weight = Freq)) +
  geom_mosaic(aes(fill = Hair), alpha = 0.15, jitter = TRUE, seed = 1995,
              divider = "vspine") +
  labs(title = "Observed: partitions in balance, minimum energy") +
  theme(legend.position = "none", axis.text.x = element_blank())

## ----oneway-equal-------------------------------------------------------------
ggplot(hec, aes(x = product(Hair), weight = Freq)) +
  geom_mosaic(expected = "equal", area = "expected", jitter = TRUE,
              jitter_color = "black", seed = 1995, divider = "vspine") +
  scale_fill_residual() +
  labs(title = "H0: equal probabilities") +
  theme(axis.text.x = element_blank())

## ----twoway-observed----------------------------------------------------------
ggplot(hec, aes(x = product(Hair, Eye), weight = Freq)) +
  geom_mosaic(aes(fill = Hair), alpha = 0.15, jitter = TRUE, seed = 1995) +
  labs(title = "Observed") +
  theme(legend.position = "none")

## ----twoway-expected----------------------------------------------------------
ggplot(hec, aes(x = product(Hair, Eye), weight = Freq)) +
  geom_mosaic(aes(fill = Hair), expected = "independence", area = "expected",
              alpha = 0.15, jitter = TRUE, seed = 1995) +
  labs(title = "Independence: expected areas") +
  theme(legend.position = "none")

## ----twoway-residuals---------------------------------------------------------
ggplot(hec, aes(x = product(Hair, Eye), weight = Freq)) +
  geom_mosaic(expected = "independence", area = "expected",
              jitter = TRUE, jitter_color = "black", seed = 1995) +
  scale_fill_residual() +
  labs(title = "Pressure = Pearson residual")

## ----point-options, fig.width = 8, fig.height = 7-----------------------------
base <- ggplot(hec, aes(x = product(Hair, Eye), weight = Freq))
opts <- list(
  "jitter_shape = \"first\" (default)" =
    geom_mosaic(expected = "independence", area = "expected", alpha = 0.1,
                jitter = TRUE, jitter_color = "black", seed = 1),
  "jitter_shape = 1 (one shape)" =
    geom_mosaic(expected = "independence", area = "expected", alpha = 0.1,
                jitter = TRUE, jitter_shape = 1, jitter_color = "black", seed = 1),
  "jitter_color = \"fill\", aes(fill = Hair)" =
    geom_mosaic(aes(fill = Hair), expected = "independence", area = "expected",
                alpha = 0.1, jitter = TRUE, jitter_color = "fill", seed = 1),
  "jitter_size = 2, jitter_alpha = 0.4" =
    geom_mosaic(aes(fill = Hair), expected = "independence", area = "expected",
                alpha = 0.1, jitter = TRUE, jitter_size = 2,
                jitter_alpha = 0.4, seed = 1)
)
plots <- lapply(names(opts), function(nm)
  base + opts[[nm]] + labs(title = nm) +
    theme_mosaic(base_size = 9) + theme(legend.position = "none"))
show_grid(plots, 2, 2)

## ----threeway, fig.width = 9, fig.height = 4----------------------------------
models <- list(
  "Mutual: ~ Hair + Eye + Sex" = "independence",
  "Joint: ~ Hair*Eye + Sex" = ~ Hair * Eye + Sex,
  "Saturated: areas = observed" = "saturated"
)
plots <- lapply(names(models), function(nm)
  ggplot(hec, aes(x = product(Sex, Hair, Eye), weight = Freq)) +
    geom_mosaic(expected = models[[nm]], area = "expected",
                jitter = TRUE, jitter_color = "black", jitter_size = 1,
                seed = 1995) +
    scale_fill_residual(limits = c(-4, 4)) +
    labs(title = nm) +
    theme_mosaic(base_size = 8) + theme(legend.position = "none"))
show_grid(plots, 1, 3)

## ----ipf-steps----------------------------------------------------------------
steps <- ipf_steps(HEC, ~ (Hair + Eye + Sex)^2)
steps

## ----ipf-trace, fig.width = 6, fig.height = 3---------------------------------
ggplot(steps$steps, aes(step, G2)) +
  geom_line(color = "grey50") +
  geom_point(aes(color = margin), size = 2.5) +
  scale_y_log10() +
  labs(x = "IPF step", y = "G² (log scale)", color = "Margin balanced") +
  theme_minimal(base_size = 11)

## ----ipf-step-plot------------------------------------------------------------
ipf_step_plot <- function(k, base_size = 8) {
  s <- steps$steps[k + 1, ]
  title <- if (k == 0) {
    "Start: all cells equal"
  } else if (k == nrow(steps$steps) - 1) {
    sprintf("Step %d: converged fit", k)
  } else {
    sprintf("Step %d (cycle %d): balance %s", k, s$cycle, s$margin)
  }
  ggplot(hec, aes(x = product(Sex, Hair, Eye), weight = Freq)) +
    geom_mosaic(expected = steps$fits[[k + 1]], area = "expected",
                jitter = TRUE, jitter_color = "black", jitter_size = 0.8,
                seed = 1995) +
    scale_fill_residual(limits = c(-4, 4), breaks = c(-4, -2, 0, 2, 4)) +
    labs(title = title, subtitle = sprintf("G² = %.1f", s$G2)) +
    theme_mosaic(base_size = base_size) +
    theme(legend.position = "none")
}

## ----ipf-panels, fig.width = 9, fig.height = 7.5------------------------------
final <- nrow(steps$steps) - 1
show_grid(lapply(c(0, 1, 2, 3, 6, final), ipf_step_plot), 2, 3)

## ----show-gif, include = FALSE------------------------------------------------
# The GIFs (made by dev/make-ipf-gif.R) are kept out of the package: the
# pkgdown site uses the files, other builds link to the copies on GitHub
# rather than embed them.
show_gif <- function(file, alt) {
  if (identical(Sys.getenv("IN_PKGDOWN"), "true")) {
    knitr::include_graphics(file.path("fig", file))
  } else {
    knitr::asis_output(paste0(
      '<img src="https://raw.githubusercontent.com/friendly/ggmosaic2/master/',
      'vignettes/fig/', file, '" data-external="1" width="90%" ',
      'alt="', alt, '">'))
  }
}

## ----ipf-gif, echo = FALSE, out.width = "90%"---------------------------------
show_gif("ipf-hec.gif", "Animation of iterative proportional fitting")

## ----ipf-gif-independence, echo = FALSE, out.width = "90%"--------------------
show_gif("ipf-hec-independence.gif",
         "Animation of iterative proportional fitting for mutual independence")

## ----ipf-frame, eval = FALSE--------------------------------------------------
# fit <- (1 - t) * steps$fits[[a + 1]] + t * steps$fits[[b + 1]]
# ggplot(hec, aes(x = product(Sex, Hair, Eye), weight = Freq)) +
#   geom_mosaic(expected = fit, area = "expected", jitter = TRUE,
#               jitter_color = "black", seed = 1995) +
#   scale_fill_residual(limits = c(-4, 4), breaks = c(-4, -2, 0, 2, 4))

## ----two-layer----------------------------------------------------------------
ggplot(hec, aes(x = product(Hair, Eye), weight = Freq)) +
  mosaic_settings(expected = "independence", area = "expected") +
  geom_mosaic(alpha = 0.15) +
  geom_mosaic_jitter(aes(color = Hair, shape = Hair), seed = 1995) +
  scale_shape_manual(values = 15:18) +
  labs(title = "geom_mosaic() + geom_mosaic_jitter()")

## ----labels-------------------------------------------------------------------
ggplot(hec, aes(x = product(Hair, Eye), weight = Freq)) +
  mosaic_settings(expected = "independence", area = "expected") +
  geom_mosaic() +
  geom_mosaic_text(display_values = "observed", format_digits = 0) +
  scale_fill_residual() +
  labs(title = "Observed counts in expected-area cells")

## ----vcd, fig.width = 5, fig.height = 5, eval = requireNamespace("vcd", quietly = TRUE)----
vcd::mosaic(margin.table(HairEyeColor, 1:2), expected = ~ Hair + Eye,
            type = "expected", gp = vcd::shading_Friendly, legend = FALSE)

