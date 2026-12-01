# Las gráficas del artículo, con ggplot2. Lee los CSV de data/ y escribe charts/.
#   Rscript charts.R
# Necesita ggplot2, dplyr, readr y ragg.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(readr)
})

dir.create("charts", showWarnings = FALSE)

# Inter para el texto y Ronzino para los títulos si están instaladas; si no, las fuentes del sistema.
FONT <- "sans"; DISPLAY <- "serif"
if (requireNamespace("systemfonts", quietly = TRUE)) {
  inter <- path.expand("~/.local/share/fonts")
  if (file.exists(file.path(inter, "Inter-Regular.otf"))) {
    systemfonts::register_font("Croma Sans",
      plain = file.path(inter, "Inter-Regular.otf"), bold = file.path(inter, "Inter-SemiBold.otf"),
      italic = file.path(inter, "Inter-Italic.otf"), bolditalic = file.path(inter, "Inter-SemiBoldItalic.otf"))
    FONT <- "Croma Sans"
  }
  ronzino <- Sys.getenv("CROMA_DISPLAY_FONT", path.expand("~/hackathons/new-case-pilot/croma/apps/marketing/src/fonts/og/Ronzino-Medium.ttf"))
  if (file.exists(ronzino)) {
    systemfonts::register_font("Croma Display", plain = ronzino, bold = ronzino, italic = ronzino, bolditalic = ronzino)
    DISPLAY <- "Croma Display"
  }
}

# Monocromo: negro para lo que cuenta la historia, gris para el contexto.
PAPER <- "#fafafa"; INK <- "#0a0a0a"; INK_2 <- "#5c5c5c"; MID <- "#9b9b9b"; QUIET <- "#d4d4d4"; RULE <- "#e6e6e6"
SOURCE <- "Fuente: DANE, GEIH (microdatos vía Croma). Ocupados que reportan ingresos, mes promedio de enero a septiembre.  ·  usecroma.com"

miles <- function(x) format(round(x / 1000), big.mark = ".", decimal.mark = ",", trim = TRUE)
pct <- function(x) format(round(x * 100, 1), nsmall = 1, decimal.mark = ",", trim = TRUE)
pesos <- function(x) paste0("$", format(x, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE))

theme_croma <- function() {
  theme_minimal(base_family = FONT, base_size = 15) +
    theme(
      plot.background = element_rect(fill = PAPER, colour = NA),
      plot.margin = margin(34, 40, 22, 36),
      plot.title = element_text(family = DISPLAY, size = 27, colour = INK, margin = margin(b = 10), lineheight = 1.05),
      plot.subtitle = element_text(size = 13.5, colour = INK_2, margin = margin(b = 30), lineheight = 1.3),
      plot.caption = element_text(size = 10, colour = MID, hjust = 0, margin = margin(t = 26)),
      plot.title.position = "plot", plot.caption.position = "plot",
      panel.grid = element_blank(),
      axis.title = element_blank(),
      axis.text = element_text(colour = INK_2, size = 12.5),
      legend.position = "none",
      strip.text = element_text(face = "bold", size = 14.5, colour = INK, hjust = 0, margin = margin(b = 16))
    )
}

save <- function(plot, name, height = 9) {
  ggsave(file.path("charts", name), plot, width = 16, height = height, units = "in", dpi = 150,
         device = ragg::agg_png, scaling = 1.4)
}

rangos <- read_csv("data/rangos.csv", show_col_types = FALSE)
cerca <- read_csv("data/cerca-del-minimo.csv", show_col_types = FALSE)

# 1. La bifurcación: la misma serie con los dos criterios -----------------------------------------

CRITERIOS <- c("1" = "el mínimo exacto\n(criterio del DANE)", "0.99" = "desde el 99%\ndel mínimo")
PANELES <- c("1 SMMLV" = "Ganan un salario mínimo", "Menos de 1 SMMLV" = "Ganan menos de un salario mínimo")
serie <- rangos |>
  filter(desde %in% c(1, 0.99), rango %in% names(PANELES)) |>
  mutate(criterio = factor(CRITERIOS[as.character(desde)], levels = CRITERIOS),
         panel = factor(PANELES[rango], levels = PANELES), valor = participacion * 100)
final <- serie |> filter(year == 2026)

# El mismo tramo de 14 puntos en los dos paneles, para que las pendientes se puedan comparar.
limites <- tibble(panel = factor(PANELES, levels = PANELES), year = 2023, piso = c(3, 41), tope = c(17, 55))

p1 <- ggplot(serie, aes(year, valor, colour = criterio)) +
  geom_blank(data = limites, aes(year, piso), inherit.aes = FALSE) +
  geom_blank(data = limites, aes(year, tope), inherit.aes = FALSE) +
  geom_line(linewidth = 1.05, lineend = "round", linejoin = "round") +
  geom_point(data = final, size = 3.4) +
  geom_text(data = final, aes(label = paste0(pct(participacion), "%")), hjust = 0, nudge_x = 0.14, vjust = 0.2,
            colour = INK, family = FONT, fontface = "bold", size = 5.6) +
  geom_text(data = final, aes(label = criterio), hjust = 0, nudge_x = 0.14, vjust = 1.35,
            colour = INK_2, family = FONT, size = 3.9, lineheight = 1.05) +
  facet_wrap(~panel, scales = "free_y") +
  coord_cartesian(clip = "off") +
  scale_colour_manual(values = setNames(c(MID, INK), CRITERIOS)) +
  scale_x_continuous(breaks = 2023:2026, expand = expansion(mult = c(0.04, 0.5))) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), breaks = scales::breaks_width(4)) +
  labs(title = "El mismo dato, contado de dos formas",
       subtitle = "Porcentaje de los ocupados en cada rango, según dónde empieza el rango de un salario mínimo.\nHasta 2024 el mínimo era un número redondo y las dos líneas son la misma.",
       caption = SOURCE) +
  theme_croma() +
  theme(panel.spacing.x = unit(40, "pt"))
save(p1, "01-dos-criterios.png")

# 2. El redondeo: qué reporta la gente cerca del mínimo en 2026 ------------------------------------

S26 <- 1750905
top <- cerca |>
  filter(year == 2026) |>
  slice_max(personas, n = 6) |>
  arrange(ingreso) |>
  mutate(etiqueta = factor(pesos(ingreso), levels = pesos(ingreso)),
         grupo = case_when(ingreso == 1750000 ~ "redondo", ingreso == S26 ~ "exacto", TRUE ~ "otro"))

p2 <- ggplot(top, aes(etiqueta, personas / 1000, fill = grupo)) +
  geom_col(width = 0.26) +
  geom_hline(yintercept = 0, colour = INK, linewidth = 0.4) +
  geom_text(aes(label = miles(personas), colour = grupo), vjust = -0.75, family = FONT, fontface = "bold", size = 5.6) +
  annotate("text", x = 3.22, y = 1500, hjust = 0, vjust = 1, family = FONT, size = 4.5, colour = INK, lineheight = 1.25,
           label = "1,5 millones de personas\ndicen ganar $1.750.000.\nLes faltan $905 para el\nmínimo exacto.") +
  annotate("text", x = 5.22, y = 1133, hjust = 0, vjust = 1, family = FONT, size = 4.5, colour = INK_2, lineheight = 1.25,
           label = "El salario mínimo\nde 2026, al peso.") +
  scale_fill_manual(values = c(redondo = INK, exacto = MID, otro = QUIET)) +
  scale_colour_manual(values = c(redondo = INK, exacto = INK_2, otro = MID)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Más gente reporta $1.750.000 que el mínimo exacto",
       subtitle = "Miles de personas según el ingreso mensual que reportan, enero a septiembre de 2026.\nLos seis valores más frecuentes cerca del salario mínimo.",
       caption = SOURCE) +
  theme_croma() +
  theme(axis.text.y = element_blank(), axis.text.x = element_text(colour = INK, size = 13.5, margin = margin(t = 8)))
save(p2, "02-el-redondeo.png")

# 3. Qué tanto depende del corte: 2025 contra 2026 con cada criterio --------------------------------

CORTES <- c("1" = "Exactamente el mínimo\n(criterio del DANE)", "0.99" = "Desde el 99%", "0.98" = "Desde el 98%", "0.95" = "Desde el 95%")
corte <- rangos |>
  filter(rango == "1 SMMLV", year %in% c(2025, 2026)) |>
  mutate(fila = factor(CORTES[as.character(desde)], levels = rev(CORTES)), valor = participacion * 100,
         periodo = factor(year))
tramo <- corte |>
  group_by(fila) |>
  summarise(desde_v = valor[year == 2025], hasta_v = valor[year == 2026], .groups = "drop") |>
  mutate(cambio = hasta_v - desde_v,
         texto = paste0(ifelse(cambio < 0, "\u2212", "+"), format(abs(round(cambio, 1)), nsmall = 1, decimal.mark = ","), " puntos"))
cabeza <- corte |> filter(desde == 1)

p3 <- ggplot(corte, aes(valor, fila)) +
  geom_segment(data = tramo, aes(x = desde_v, xend = hasta_v, y = fila, yend = fila), colour = QUIET, linewidth = 1.6, lineend = "round") +
  geom_point(aes(fill = periodo, colour = periodo), shape = 21, size = 5.6, stroke = 1.5) +
  geom_text(aes(label = paste0(pct(participacion), "%"), hjust = ifelse(year == 2026, 1.4, -0.4), colour = periodo),
            family = FONT, fontface = "bold", size = 5.2) +
  geom_text(data = cabeza, aes(label = year), vjust = -2.2, colour = INK_2, family = FONT, size = 4.2) +
  geom_text(data = tramo, aes(x = 21.5, y = fila, label = texto), hjust = 1, colour = INK, family = FONT, size = 5) +
  annotate("text", x = 21.5, y = 4.5, label = "Cambio", hjust = 1, colour = INK_2, family = FONT, size = 4.2) +
  scale_fill_manual(values = c("2025" = PAPER, "2026" = INK)) +
  scale_colour_manual(values = c("2025" = MID, "2026" = INK)) +
  scale_x_continuous(limits = c(2.5, 21.5)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.8))) +
  labs(title = "De la mitad a unos tres puntos, según dónde se corte",
       subtitle = "Porcentaje de los ocupados que gana un salario mínimo, con cuatro formas de definir ese rango.",
       caption = SOURCE) +
  theme_croma() +
  theme(axis.text.x = element_blank(),
        axis.text.y = element_text(colour = INK, size = 14.5, lineheight = 1.1, hjust = 0, margin = margin(r = 18)))
save(p3, "03-segun-el-corte.png", height = 7.6)

cat("charts:", paste(list.files("charts"), collapse = ", "), "\n")
