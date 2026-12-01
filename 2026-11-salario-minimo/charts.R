# Las gráficas del artículo, con ggplot2. Lee los CSV de data/ y escribe charts/.
#   Rscript charts.R
# Necesita ggplot2, dplyr, readr y ragg.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(readr)
})

dir.create("charts", showWarnings = FALSE)

# Inter si está instalada; si no, la sans del sistema.
inter <- path.expand("~/.local/share/fonts")
if (file.exists(file.path(inter, "Inter-Regular.otf")) && requireNamespace("systemfonts", quietly = TRUE)) {
  systemfonts::register_font("Croma Sans",
    plain = file.path(inter, "Inter-Regular.otf"), bold = file.path(inter, "Inter-SemiBold.otf"),
    italic = file.path(inter, "Inter-Italic.otf"), bolditalic = file.path(inter, "Inter-SemiBoldItalic.otf"))
  FONT <- "Croma Sans"
} else {
  FONT <- "sans"
}

INK <- "#191919"; INK_2 <- "#666666"; GRID <- "#e7e7e7"; AXIS <- "#c2c2c2"; QUIET <- "#c9c9c9"
BLUE <- "#257de0"; ORANGE <- "#f47230"
SOURCE <- "Fuente: DANE, GEIH (microdatos vía Croma). Ocupados que reportan ingresos, mes promedio de enero a septiembre.  ·  usecroma.com"

miles <- function(x) format(round(x / 1000), big.mark = ".", decimal.mark = ",", trim = TRUE)
pct <- function(x) format(round(x * 100, 1), nsmall = 1, decimal.mark = ",", trim = TRUE)
pesos <- function(x) paste0("$", format(x, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE))

theme_croma <- function() {
  theme_minimal(base_family = FONT, base_size = 15) +
    theme(
      plot.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(28, 34, 20, 30),
      plot.title = element_text(face = "bold", size = 22, colour = INK, margin = margin(b = 8), lineheight = 1.05),
      plot.subtitle = element_text(size = 13.5, colour = INK_2, margin = margin(b = 22), lineheight = 1.25),
      plot.caption = element_text(size = 10.5, colour = "#8a8a8a", hjust = 0, margin = margin(t = 22)),
      plot.title.position = "plot", plot.caption.position = "plot",
      panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = GRID, linewidth = 0.35),
      axis.title = element_blank(),
      axis.text = element_text(colour = INK_2, size = 13),
      legend.position = "top", legend.justification = "left", legend.title = element_blank(),
      legend.text = element_text(colour = INK_2, size = 13.5), legend.margin = margin(0, 0, 4, -6),
      legend.key.width = unit(18, "pt"), legend.box.spacing = unit(4, "pt"),
      strip.text = element_text(face = "bold", size = 15, colour = INK, hjust = 0, margin = margin(b = 12))
    )
}

save <- function(plot, name, height = 9) {
  ggsave(file.path("charts", name), plot, width = 16, height = height, units = "in", dpi = 150,
         device = ragg::agg_png, scaling = 1.4)
}

rangos <- read_csv("data/rangos.csv", show_col_types = FALSE)
cerca <- read_csv("data/cerca-del-minimo.csv", show_col_types = FALSE)
CRITERIOS <- c("1" = "Exactamente el salario mínimo (criterio del DANE)", "0.99" = "Desde el 99% del salario mínimo")

# 1. La bifurcación: la misma serie con los dos criterios -----------------------------------------

PANELES <- c("1 SMMLV" = "Ganan un salario mínimo", "Menos de 1 SMMLV" = "Ganan menos de un salario mínimo")
serie <- rangos |>
  filter(desde %in% c(1, 0.99), rango %in% names(PANELES)) |>
  mutate(criterio = factor(CRITERIOS[as.character(desde)], levels = CRITERIOS),
         panel = factor(PANELES[rango], levels = PANELES), valor = participacion * 100)

etiquetas <- serie |> filter(year == 2026)

# El mismo tramo de 14 puntos en los dos paneles, para que las pendientes se puedan comparar.
limites <- tibble(panel = factor(PANELES, levels = PANELES), year = 2023, valor = c(3, 41, 17, 55)[c(1, 2)],
                  tope = c(17, 55))

p1 <- ggplot(serie, aes(year, valor, colour = criterio)) +
  geom_blank(data = limites, aes(year, valor), inherit.aes = FALSE) +
  geom_blank(data = limites, aes(year, tope), inherit.aes = FALSE) +
  geom_line(linewidth = 1.1, lineend = "round", linejoin = "round") +
  geom_point(size = 3.6, stroke = 1.2, shape = 21, aes(fill = criterio), colour = "white") +
  geom_text(data = etiquetas, aes(label = paste0(pct(participacion), "%")), hjust = 0, nudge_x = 0.13,
            colour = INK, family = FONT, fontface = "bold", size = 5.2, show.legend = FALSE) +
  facet_wrap(~panel, scales = "free_y") +
  scale_colour_manual(values = setNames(c(ORANGE, BLUE), CRITERIOS), aesthetics = c("colour", "fill")) +
  scale_x_continuous(breaks = 2023:2026, expand = expansion(mult = c(0.06, 0.24))) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), breaks = scales::breaks_width(4)) +
  labs(title = "El mismo dato, contado de dos formas",
       subtitle = "Porcentaje de los ocupados en cada rango, según dónde empieza el rango de un salario mínimo.\nHasta 2024 el mínimo era un número redondo y los dos criterios coinciden.",
       caption = SOURCE) +
  theme_croma() +
  theme(panel.spacing.x = unit(46, "pt"))
save(p1, "01-dos-criterios.png")

# 2. El redondeo: qué reporta la gente cerca del mínimo en 2026 ------------------------------------

S26 <- 1750905
top <- cerca |>
  filter(year == 2026) |>
  slice_max(personas, n = 6) |>
  arrange(ingreso) |>
  mutate(etiqueta = factor(pesos(ingreso), levels = pesos(ingreso)),
         grupo = case_when(ingreso == S26 ~ "exacto", ingreso < S26 & ingreso >= round(S26 * 0.99) ~ "cerca", TRUE ~ "otro"))

p2 <- ggplot(top, aes(etiqueta, personas / 1000, fill = grupo)) +
  geom_col(width = 0.3) +
  geom_text(aes(label = miles(personas)), vjust = -0.7, colour = INK, family = FONT, fontface = "bold", size = 5.4) +
  annotate("text", x = 3.24, y = 1330, hjust = 0, vjust = 1, family = FONT, size = 4.6, colour = INK_2, lineheight = 1.2,
           label = "1,5 millones de personas\nreportan $1.750.000.\nLes faltan $905 para\nel mínimo exacto.") +
  annotate("text", x = 5.24, y = 1010, hjust = 0, vjust = 1, family = FONT, size = 4.6, colour = INK_2, lineheight = 1.2,
           label = "El salario mínimo\nde 2026.") +
  scale_fill_manual(values = c(exacto = ORANGE, cerca = BLUE, otro = QUIET), breaks = c("cerca", "exacto", "otro"),
                    labels = c("Justo debajo del mínimo", "El salario mínimo exacto", "Otros valores")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12)), labels = function(x) format(x, big.mark = ".", decimal.mark = ",")) +
  labs(title = "Más gente reporta $1.750.000 que el mínimo exacto",
       subtitle = "Miles de personas según el ingreso mensual que reportan, enero a septiembre de 2026.\nLos seis valores más frecuentes cerca del salario mínimo.",
       caption = SOURCE) +
  theme_croma() +
  theme(axis.text.x = element_text(colour = INK, size = 14), axis.line.x = element_line(colour = AXIS, linewidth = 0.4))
save(p2, "02-el-redondeo.png")

# 3. Qué tanto depende del corte: 2025 contra 2026 con cada criterio --------------------------------

CORTES <- c("1" = "Exactamente el mínimo\n(criterio del DANE)", "0.99" = "Desde el 99%", "0.98" = "Desde el 98%", "0.95" = "Desde el 95%")
corte <- rangos |>
  filter(rango == "1 SMMLV", year %in% c(2025, 2026)) |>
  mutate(fila = factor(CORTES[as.character(desde)], levels = rev(CORTES)), valor = participacion * 100,
         periodo = factor(year, levels = c(2025, 2026), labels = c("Enero a septiembre 2025", "Enero a septiembre 2026")))
tramo <- corte |>
  group_by(fila) |>
  summarise(desde_v = valor[year == 2025], hasta_v = valor[year == 2026], .groups = "drop") |>
  mutate(cambio = hasta_v - desde_v,
         texto = paste0(ifelse(cambio < 0, "−", "+"), format(abs(round(cambio, 1)), nsmall = 1, decimal.mark = ","), " puntos"))

p3 <- ggplot(corte, aes(valor, fila)) +
  geom_segment(data = tramo, aes(x = desde_v, xend = hasta_v, y = fila, yend = fila), colour = "#d9d9d9", linewidth = 2.2, lineend = "round") +
  geom_point(aes(fill = periodo), shape = 21, colour = "white", size = 6.2, stroke = 1.6) +
  geom_text(aes(label = paste0(pct(participacion), "%"), hjust = ifelse(year == 2026, 1.38, -0.38)),
            colour = INK, family = FONT, fontface = "bold", size = 5.2) +
  geom_text(data = tramo, aes(x = 21.5, y = fila, label = texto), hjust = 1, colour = INK_2, family = FONT, size = 5) +
  annotate("text", x = 21.5, y = 4.56, label = "Cambio", hjust = 1, colour = INK_2, family = FONT, size = 4.4) +
  scale_fill_manual(values = c("Enero a septiembre 2025" = "#a9a9a9", "Enero a septiembre 2026" = INK)) +
  scale_x_continuous(limits = c(2.5, 21.5), breaks = seq(4, 16, 4), labels = function(x) paste0(x, "%")) +
  scale_y_discrete(expand = expansion(add = c(0.55, 0.75))) +
  labs(title = "De la mitad a unos tres puntos, según dónde se corte",
       subtitle = "Porcentaje de los ocupados que gana un salario mínimo, con cuatro formas de definir ese rango.",
       caption = SOURCE) +
  theme_croma() +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = GRID, linewidth = 0.35),
        axis.text.y = element_text(colour = INK, size = 15, lineheight = 1.1, hjust = 0, margin = margin(r = 18)))
save(p3, "03-segun-el-corte.png", height = 8)

cat("charts:", paste(list.files("charts"), collapse = ", "), "\n")
