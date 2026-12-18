# Tablero analítico – Diagnóstico de VBG en el sur del Caquetá
# Pastoral Social, Arquidiócesis de Florencia · Proyecto Caminos Solidarios · Con el apoyo de ACNUR
# Complemento del tablero oficial en Data Studio:
# https://datastudio.google.com/reporting/f61f6478-f926-474a-84bc-c4bcfbe1d4b3
# Los datos son agregados y anonimizados (Anexo B del Producto 4). Las cifras entre 1 y 4 están suprimidas.

library(shiny)
library(bslib)
library(plotly)
library(DT)

# ---------------------------------------------------------------- datos
leer <- function(x) read.csv(file.path("data", x), encoding = "UTF-8", check.names = FALSE,
                             stringsAsFactors = FALSE, na.strings = "")
datos    <- leer("datos_oficiales.csv")
cifras   <- leer("cifras_clave.csv")
cobert   <- leer("cobertura.csv")
formas   <- leer("formas_vbg.csv")
riesgos  <- leer("riesgos.csv")
barreras <- leer("barreras.csv")
munis    <- leer("municipios.csv")
alertas  <- leer("alertas_tempranas.csv")
recos    <- leer("recomendaciones.csv")
fuentes  <- leer("fuentes.csv")
matriz   <- leer("matriz_capacidad.csv")
pobl     <- leer("poblacion.csv")
names(munis) <- c("Municipio", "Riesgo", "Capacidad", "Mecanismo", "Grupos", "Alertas", "Casos")
COLS_MUN <- c("Municipio", "Nivel de riesgo", "Capacidad de respuesta", "Mecanismo articulador",
              "Grupos de mayor riesgo", "Alertas tempranas", "Casos 2022\u20132026*")

MUN5  <- c("Florencia", "San José del Fragua", "Curillo", "Solita", "Solano")
DEPTO <- "Caquetá (total departamental)"
names(datos) <- c("Fuente", "Municipio", "Anio", "Periodo", "Indicador", "Categoria", "Casos", "Nota", "Corte")
datos$Casos <- suppressWarnings(as.numeric(datos$Casos))

# ---------------------------------------------------------------- estilo
AZUL <- "#1B2A6D"; AZ2 <- "#1F6FB4"; VERDE <- "#3B9A34"; NAR <- "#F28D01"
MAG <- "#E0306E"; MOR <- "#7E2E8F"; ROJO <- "#C62828"
col_nivel <- c("Alto" = ROJO, "Medio" = NAR, "Bajo" = VERDE,
               "Alta" = VERDE, "Media" = NAR, "Baja" = ROJO)

tema <- bs_theme(version = 5, bg = "#F5F6FB", fg = "#222222", primary = AZUL,
                 secondary = AZ2, success = VERDE, warning = NAR, danger = MAG,
                 base_font = font_collection("Arial", "Helvetica", "sans-serif"),
                 "navbar-bg" = AZUL)

fmt <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
pct <- function(x) paste0(fmt(100 * as.numeric(x), 1), " %")

caja <- function(titulo, valor, color) {
  value_box(title = titulo, value = valor, theme = value_box_theme(bg = color, fg = "#FFFFFF"),
            height = "120px")
}

nota <- function(...) p(class = "text-muted small mb-0", ...)

tabla <- function(df, pageLength = 10, ...) {
  datatable(df, rownames = FALSE, class = "compact stripe",
            options = list(pageLength = pageLength, dom = "tip", scrollX = TRUE,
                           language = list(search = "Buscar:", info = "_START_–_END_ de _TOTAL_",
                                           paginate = list(previous = "Anterior", `next` = "Siguiente"),
                                           emptyTable = "Sin datos para los filtros elegidos")), ...)
}

pie <- tags$footer(
  class = "text-center small py-2 mt-3",
  style = paste0("background:", AZUL, ";color:#fff"),
  "Pastoral Social, Arquidiócesis de Florencia · Proyecto Caminos Solidarios · Con el apoyo de ACNUR · Diciembre de 2026"
)

# ---------------------------------------------------------------- tasas (cálculo propio)
tot <- subset(datos, Indicador == "Casos notificados" & Categoria == "Total")
tasas <- do.call(rbind, lapply(c(MUN5, DEPTO), function(m) {
  t <- subset(tot, Municipio == m & Anio %in% 2022:2025)
  p <- pobl$poblacion_2026[pobl$municipio == m]
  data.frame(Municipio = m, promedio = mean(t$Casos, na.rm = TRUE), poblacion = p,
             tasa = 1e5 * mean(t$Casos, na.rm = TRUE) / p)
}))

# ---------------------------------------------------------------- UI
ui <- page_navbar(
  title = tags$span(tags$img(src = "logo.png", height = "34px", style = "margin-right:10px;background:#fff;border-radius:4px;padding:2px"),
                    "VBG en el sur del Caquetá"),
  theme = tema, fillable = FALSE, lang = "es", bg = AZUL, inverse = TRUE,
  footer = pie,

  # 1. Panorama -------------------------------------------------
  nav_panel("Panorama",
    h4("Diagnóstico de la violencia basada en género asociada al conflicto armado y la movilidad humana", class = "mt-2", style = paste0("color:", AZUL)),
    nota("Florencia, San José del Fragua, Curillo, Solita y Solano · SIVIGILA 2022 a semana epidemiológica 44 de 2026 · Trabajo de campo, noviembre de 2026"),
    layout_column_wrap(width = 1/4, class = "mt-3",
      caja("Casos notificados en los 5 municipios", fmt(cifras[1, 1]), AZUL),
      caja("Casos notificados en todo el Caquetá", fmt(cifras[1, 2]), AZ2),
      caja("Víctimas menores de 18 años", pct(cifras[1, 3]), MOR),
      caja("Casos de violencia sexual", pct(cifras[1, 4]), MAG),
      caja("Hechos ocurridos en la vivienda", pct(cifras[1, 5]), NAR),
      caja("Quejas por VBG ante la Defensoría", fmt(cifras[1, 6]), "#2E7D2A"),
      caja("Espacios de campo realizados", fmt(cifras[1, 7]), AZ2),
      caja("Municipios en riesgo alto", paste(cifras[1, 8], "de 5"), ROJO)
    ),
    layout_columns(col_widths = c(6, 6), class = "mt-3",
      card(card_header("Semáforo de riesgo por municipio"), plotlyOutput("mapa", height = "420px"),
           card_footer(nota("El color indica el nivel de riesgo; el tamaño, los casos notificados 2022–2026."))),
      card(card_header("Riesgo y capacidad de respuesta"), DTOutput("tab_rc"))
    )
  ),

  # 2. Datos oficiales ------------------------------------------
  nav_panel("Datos oficiales",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("ind", "Indicador", choices = unique(datos$Indicador), selected = "Naturaleza de la violencia"),
        selectInput("mun", "Municipio", choices = c(DEPTO, MUN5), selected = DEPTO),
        checkboxGroupInput("per", "Periodo", choices = c("2022", "2023", "2024", "2025", "2026"),
                           selected = c("2022", "2023", "2024", "2025", "2026")),
        hr(),
        downloadButton("descarga", "Descargar datos filtrados (CSV)", class = "btn-primary w-100"),
        nota(class = "mt-2", "Las cifras entre 1 y 4 aparecen vacías (<5) para proteger a las personas. 2026 está incompleto.")
      ),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Casos por categoría"), plotlyOutput("barras", height = "380px")),
        card(card_header("Evolución anual"), plotlyOutput("linea", height = "380px"))
      ),
      card(card_header("Detalle"), DTOutput("tab_datos"))
    )
  ),

  # 3. Riesgos y capacidad --------------------------------------
  nav_panel("Riesgos y capacidad",
    layout_columns(col_widths = c(7, 5), class = "mt-2",
      card(card_header("Capacidad de respuesta por componente (Tabla 5 del informe)"),
           plotlyOutput("calor", height = "340px"),
           card_footer(nota("Valoración cualitativa a partir de entrevistas, grupos focales y respuestas institucionales."))),
      card(card_header("Riesgo frente a capacidad"), plotlyOutput("rxc", height = "340px"))
    ),
    navset_card_tab(
      nav_panel("Perfil municipal", DTOutput("tab_perfil")),
      nav_panel("Riesgos por grupo", DTOutput("tab_riesgos")),
      nav_panel("Formas de VBG en campo", DTOutput("tab_formas")),
      nav_panel("Barreras", DTOutput("tab_barreras")),
      nav_panel("Alertas tempranas", DTOutput("tab_alertas"))
    )
  ),

  # 4. Tasas -------------------------------------------------------
  nav_panel("Tasas",
    layout_columns(col_widths = c(7, 5), class = "mt-2",
      card(card_header("Tasa promedio anual de casos notificados por 100.000 habitantes, 2022–2025"),
           plotlyOutput("g_tasas", height = "380px")),
      card(card_header("Cálculo"), DTOutput("tab_tasas"),
           card_footer(nota("Cálculo propio: promedio anual de casos notificados al SIVIGILA entre 2022 y 2025 (años completos), dividido por la población proyectada por el DANE para 2026. ",
                            "Es una aproximación: el denominador es la población total, no solo la de mujeres, y en municipios pequeños pocos casos cambian mucho la tasa. ",
                            "El informe no presenta tasas; esta vista es complementaria.")))
    )
  ),

  # 5. Recomendaciones -------------------------------------------
  nav_panel("Recomendaciones",
    layout_sidebar(
      sidebar = sidebar(width = 260,
        selectInput("prio", "Prioridad", c("Todas", unique(recos$Prioridad))),
        selectInput("plazo", "Plazo", c("Todos", unique(recos$Plazo))),
        selectInput("estado", "Estado", c("Todos", unique(recos$Estado)))
      ),
      card(card_header("Recomendaciones por actor, prioridad y plazo"), DTOutput("tab_recos"))
    )
  ),

  # 6. Notas ----------------------------------------------------------
  nav_panel("Notas metodológicas",
    card(card_header("Cómo leer este tablero"),
      tags$ul(
        tags$li("Las cifras oficiales muestran casos notificados o quejas recibidas, no el total de hechos ocurridos: el subregistro es alto, sobre todo en violencia sexual asociada al conflicto y en población indígena, migrante y OSIGD."),
        tags$li("Las cifras mayores de 0 y menores de 5 no se publican, para evitar la identificación de personas."),
        tags$li("2026 tiene corte a la semana epidemiológica 44 y no es comparable con los años completos."),
        tags$li("Los niveles de riesgo y de capacidad son valoraciones del diagnóstico con los criterios del capítulo 6 del informe, no indicadores oficiales."),
        tags$li(HTML("El tablero oficial del producto está en Data Studio: <a href='https://datastudio.google.com/reporting/f61f6478-f926-474a-84bc-c4bcfbe1d4b3' target='_blank'>Tablero VBG sur del Caquetá – Caminos Solidarios</a>. Esta versión en Shiny es complementaria."))
      )
    ),
    card(card_header("Fuentes"), DTOutput("tab_fuentes")),
    card(card_header("Cobertura del trabajo de campo"), DTOutput("tab_cob"))
  ),

  nav_spacer(),
  nav_item(tags$a("Tablero oficial (Data Studio)", href = "https://datastudio.google.com/reporting/f61f6478-f926-474a-84bc-c4bcfbe1d4b3",
                  target = "_blank", style = "color:#fff"))
)

# ---------------------------------------------------------------- server
server <- function(input, output, session) {

  cfg <- function(p) config(p, displaylogo = FALSE, locale = "es",
                            modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))

  # Panorama
  output$mapa <- renderPlotly({
    m <- merge(munis, pobl, by.x = "Municipio", by.y = "municipio")
    m$casos <- m$Casos
    p <- plot_ly(m, type = "scattermapbox", mode = "markers+text", lat = ~lat, lon = ~lon,
                 text = ~Municipio, textposition = "top right",
                 marker = list(size = ~8 + 4 * log10(casos + 1) * 3, color = unname(col_nivel[m$Riesgo]), opacity = .85),
                 hovertext = ~paste0("<b>", Municipio, "</b><br>Riesgo: ", Riesgo,
                                     "<br>Capacidad: ", Capacidad, "<br>Casos 2022–2026: ", fmt(casos)),
                 hoverinfo = "text")
    cfg(layout(p, mapbox = list(style = "open-street-map", zoom = 6.4, center = list(lat = 1.2, lon = -75.6)),
               margin = list(l = 0, r = 0, t = 0, b = 0), showlegend = FALSE))
  })

  output$tab_rc <- renderDT({
    d <- munis[, c("Municipio", "Riesgo", "Capacidad", "Casos")]
    tabla(d, pageLength = 5, colnames = COLS_MUN[c(1, 2, 3, 7)]) |>
      formatStyle("Riesgo", color = "#fff", fontWeight = "bold",
                  backgroundColor = styleEqual(c("Alto", "Medio", "Bajo"), c(ROJO, NAR, VERDE))) |>
      formatStyle("Capacidad", color = "#fff", fontWeight = "bold",
                  backgroundColor = styleEqual(c("Baja", "Media", "Alta"), c(ROJO, NAR, VERDE))) |>
      formatCurrency(4, currency = "", digits = 0, mark = ".")
  })

  # Datos oficiales
  filtrados <- reactive({
    d <- subset(datos, Indicador == input$ind & Municipio == input$mun)
    if (any(!is.na(d$Anio))) d <- subset(d, as.character(Anio) %in% input$per | is.na(Anio))
    d
  })

  output$barras <- renderPlotly({
    d <- filtrados(); validate(need(nrow(d) > 0, "Sin datos para los filtros elegidos."))
    a <- aggregate(Casos ~ Categoria, data = d, FUN = function(x) sum(x, na.rm = TRUE), na.action = na.pass)
    a$Casos[is.na(a$Casos)] <- 0
    a <- a[order(a$Casos), ]
    a$Categoria <- factor(a$Categoria, levels = a$Categoria)
    cfg(plot_ly(a, x = ~Casos, y = ~Categoria, type = "bar", orientation = "h", marker = list(color = AZUL),
                hovertemplate = "%{y}: %{x}<extra></extra>") |>
          layout(xaxis = list(title = "Casos (suma de los años elegidos)"), yaxis = list(title = ""),
                 margin = list(l = 10)))
  })

  output$linea <- renderPlotly({
    d <- subset(filtrados(), !is.na(Anio))
    validate(need(nrow(d) > 0, "Este indicador no tiene serie anual."))
    a <- aggregate(Casos ~ Anio, data = d, FUN = function(x) sum(x, na.rm = TRUE), na.action = na.pass)
    cfg(plot_ly(a, x = ~factor(Anio), y = ~Casos, type = "bar", marker = list(color = AZ2),
                text = ~fmt(Casos), textposition = "outside", hovertemplate = "%{x}: %{y}<extra></extra>") |>
          layout(xaxis = list(title = ""), yaxis = list(title = "Casos"),
                 annotations = list(list(x = 1, y = 1.08, xref = "paper", yref = "paper", showarrow = FALSE,
                                         text = "2026: hasta la semana 44", font = list(size = 11, color = "#666")))))
  })

  output$tab_datos <- renderDT({
    d <- filtrados()[, c("Fuente", "Municipio", "Periodo", "Indicador", "Categoria", "Casos", "Nota")]
    names(d)[5] <- "Categor\u00eda"
    tabla(d)
  })

  output$descarga <- downloadHandler(
    filename = function() paste0("datos_vbg_", gsub("[^A-Za-z0-9]+", "_", iconv(input$ind, to = "ASCII//TRANSLIT")), ".csv"),
    content = function(file) {
      out <- filtrados(); names(out) <- c("Fuente", "Municipio", "A\u00f1o", "Periodo", "Indicador", "Categor\u00eda", "Casos", "Nota", "Fecha de corte")
      con <- file(file, open = "wb"); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con); close(con)
      suppressWarnings(write.table(out, file, sep = ";", dec = ",", row.names = FALSE, na = "",
                  fileEncoding = "UTF-8", append = TRUE))
    }
  )

  # Riesgos y capacidad
  output$calor <- renderPlotly({
    comps <- c("Prevención", "Salud", "Protección", "Justicia", "Reparación")
    z <- t(sapply(MUN5, function(m) sapply(comps, function(c) {
      n <- matriz$nivel[matriz$municipio == m & matriz$componente == c]; c(Baja = 1, Media = 2, Alta = 3)[n]
    })))
    txt <- matrix(c("Baja", "Media", "Alta")[z], nrow = nrow(z))
    cfg(plot_ly(x = comps, y = MUN5, z = z, type = "heatmap", text = txt, texttemplate = "%{text}",
                hovertemplate = "%{y} · %{x}: %{text}<extra></extra>", showscale = FALSE, zmin = 1, zmax = 3,
                colorscale = list(c(0, ROJO), c(.5, NAR), c(1, VERDE)), xgap = 3, ygap = 3) |>
          layout(yaxis = list(autorange = "reversed", title = ""), xaxis = list(title = "", side = "top")))
  })

  output$rxc <- renderPlotly({
    d <- munis
    d$x <- c(Baja = 1, Media = 2, Alta = 3)[d$Capacidad]
    d$y <- c(Bajo = 1, Medio = 2, Alto = 3)[d$Riesgo]
    celda <- paste(d$x, d$y)
    for (k in unique(celda)) {           # separa los municipios que caen en la misma celda
      i <- which(celda == k); n <- length(i)
      if (n > 1) d$y[i] <- d$y[i] + seq(.25, -.25, length.out = n)
    }
    cfg(plot_ly(d, x = ~x, y = ~y, type = "scatter", mode = "markers+text", text = ~Municipio,
                textposition = "middle right", marker = list(size = 14, color = unname(col_nivel[d$Riesgo])),
                hovertemplate = "%{text}<extra></extra>") |>
          layout(xaxis = list(title = "Capacidad de respuesta", range = c(.5, 3.6), tickvals = 1:3, ticktext = c("Baja", "Media", "Alta")),
                 yaxis = list(title = "Nivel de riesgo", range = c(.5, 3.6), tickvals = 1:3, ticktext = c("Bajo", "Medio", "Alto")),
                 shapes = list(list(type = "rect", x0 = .5, x1 = 1.6, y0 = 2.5, y1 = 3.6, fillcolor = "rgba(198,40,40,.08)", line = list(width = 0))),
                 showlegend = FALSE))
  })

  output$tab_perfil   <- renderDT(tabla(munis[, 1:6], 5, colnames = COLS_MUN[1:6]))
  output$tab_riesgos  <- renderDT(tabla(riesgos, 11))
  output$tab_formas   <- renderDT(tabla(formas, 5))
  output$tab_barreras <- renderDT(tabla(barreras, 8))
  output$tab_alertas  <- renderDT(tabla(alertas, 10))

  # Tasas
  output$g_tasas <- renderPlotly({
    d <- tasas[order(tasas$tasa), ]
    d$Municipio <- factor(d$Municipio, levels = d$Municipio)
    cols <- ifelse(d$Municipio == DEPTO, "#9AA3BF", AZUL)
    cfg(plot_ly(d, x = ~tasa, y = ~Municipio, type = "bar", orientation = "h",
                marker = list(color = cols), text = ~fmt(tasa, 1), textposition = "outside",
                hovertemplate = "%{y}: %{x:.1f}<extra></extra>") |>
          layout(xaxis = list(title = "Casos por 100.000 habitantes"), yaxis = list(title = "")))
  })
  output$tab_tasas <- renderDT({
    d <- tasas
    tabla(d, 6, colnames = c("Municipio", "Casos promedio anual 2022\u20132025", "Poblaci\u00f3n 2026 (DANE)", "Tasa por 100.000 hab.")) |> formatRound(c(2, 4), digits = 1, mark = ".", dec.mark = ",") |>
      formatRound(3, digits = 0, mark = ".")
  })

  # Recomendaciones
  output$tab_recos <- renderDT({
    d <- recos
    if (input$prio != "Todas") d <- subset(d, Prioridad == input$prio)
    if (input$plazo != "Todos") d <- subset(d, Plazo == input$plazo)
    if (input$estado != "Todos") d <- subset(d, Estado == input$estado)
    tabla(d[, c("Código", "Recomendación", "Actor responsable", "Prioridad", "Plazo", "Estado")], 10)
  })

  output$tab_fuentes <- renderDT(tabla(fuentes, 10))
  output$tab_cob     <- renderDT(tabla(cobert, 25))
}

shinyApp(ui, server)
