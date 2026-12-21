# =============================================================================
# Conoce el Estado uruguayo · Trabajo final de Visualización de datos con Shiny
# Organización basada en los app.R de las clases 5, 6 y 7 del curso.
# https://github.com/nahura99/visualizacion_datos_shiny/blob/4a77babe697c71bf6b572d67dee76b4455cb4c69/clase7/app.R
# =============================================================================

library(shiny)
library(bslib)
library(here)
library(ggplot2)

################################################################################
## ZONA DE PRUEBAS

TITULO    <- "Conoce el Estado uruguayo"
SUBTITULO <- "Este mapa muestra a quiénes elegimos con el voto y cómo se vinculan las instituciones del Estado."

COLOR_PRINCIPAL  <- "#006D68"
COLOR_SECUNDARIO <- "#476374"
COLOR_FONDO      <- "#F3F6F8"
COLOR_TEXTO      <- "#16324A"
COLOR_NAVEGACION <- "#12334A"

LADO_BARRA   <- "left"
ALTO_GRAFICO <- "400px"
TEMA_GRAFICO <- theme_minimal(base_size = 13)
TABLA_RAYADA <- TRUE
INICIO       <- "centro"  # Identificador de Ciudadanía en nodos.csv

################################################################################
# ESTÉTICA

tema_curso <- bs_theme(
  version = 5, bg = COLOR_FONDO, fg = COLOR_TEXTO,
  primary = COLOR_PRINCIPAL, secondary = COLOR_SECUNDARIO,
  base_font = "system-ui", heading_font = "system-ui",
  "navbar-bg" = COLOR_NAVEGACION
)

################################################################################
# CÓDIGO ESTÁTICO

here::i_am("app.R")
nodos    <- read.csv(here("datos", "nodos.csv"), encoding = "UTF-8")
vinculos <- read.csv(here("datos", "vinculos.csv"), encoding = "UTF-8")

# Los dos extremos de cada vínculo deben estar en el catálogo.
stopifnot(!anyDuplicated(nodos$id), INICIO %in% nodos$id,
          all(vinculos$origen %in% nodos$id), all(vinculos$destino %in% nodos$id))

# El menú muestra nombres y devuelve códigos. Para la tabla se hace lo contrario.
orden <- order(nodos$nombre)
opciones <- c("Todo el mapa" = "todos",
              setNames(nodos$id[orden], nodos$nombre[orden]))
nombres <- setNames(nodos$nombre, nodos$id)
tipos <- sort(unique(vinculos$tipo))

# Este archivo calcula las posiciones y define la función rueda().
source(here("rueda.R"), local = TRUE, encoding = "UTF-8")

################################################################################
# INTERFAZ (UI)

# A. Filtros comunes a todas las pestañas.
barra <- sidebar(
  title = "Explorá el mapa", position = LADO_BARRA, width = 275, open = "desktop", gap = "16px",
  selectInput("foco", "Institución o ciudadanía",
              choices = opciones, selected = INICIO),
  conditionalPanel(
    condition = "input.foco != 'todos'",
    radioButtons("sentido", "Dirección del vínculo",
                 choices = c("Ambas direcciones" = "Ambas",
                             "Hacia la selección" = "Entrantes",
                             "Desde la selección" = "Salientes"))
  ),
  checkboxGroupInput("tipos", "Tipo de vínculo", choices = tipos, selected = tipos),
  actionButton("reiniciar", "Volver a ciudadanía", class = "btn-primary"),
  hr(),
  p(class = "fuente", "Los datos reúnen 190 vínculos. Las referencias a la Constitución, las leyes, los decretos y el organigrama de la ONSC figuran en Detalle.")
)

# B. Indicadores para la selección actual.
numeros <- layout_columns(
  col_widths = breakpoints(xs = c(6, 6)),
  value_box("Vínculos", textOutput("cantidad"), theme = "primary"),
  value_box("Participantes", textOutput("participantes"), theme = "secondary")
)

# C. Mapa y guía de lectura.
panel_mapa <- layout_columns(
  col_widths = breakpoints(xs = c(12, 12), lg = c(8, 4)),
  card(
    card_header("Mapa institucional"),
    div(class = "lienzo", uiOutput("mapa")),
    full_screen = TRUE
  ),
  div(
    numeros,
    card(
      card_header("Cómo leer el mapa"),
      p("Elegí un nombre en la rueda. El borde dorado marca tu selección y las líneas muestran con quién se relaciona."),
      p("Una línea puede reunir varios vínculos. En ", strong("Detalle"),
        " podés ver quién actúa sobre quién y qué norma lo establece."),
      p(strong("Los colores distinguen grupos."), " La posición no indica jerarquía."),
      div(class = "leyenda", lapply(seq_along(paleta), function(i) {
        div(class = paste0("sector", i), "● ", names(paleta)[i])
      }))
    )
  )
)

# D. Gráfico, tabla y ayuda.
panel_graficos <- card(
  card_header("Comparación por tipo de vínculo"),
  p("Leé las barras de izquierda a derecha. El número al final indica cuántas relaciones de ese tipo quedan después de aplicar los filtros."),
  plotOutput("grafico", height = ALTO_GRAFICO),
  p("Una barra en cero puede corresponder a un tipo desmarcado. Marcá los cinco tipos para compararlos todos.")
)

panel_tablas <- card(
  card_header("Detalle de los vínculos"),
  p("El origen realiza la acción y el destino la recibe. Los nombres de departamentos representan gobiernos departamentales."),
  div(downloadButton("descarga", "Descargar selección")),
  div(class = "tabla", tableOutput("tabla"))
)

panel_ayuda <- layout_columns(
  col_widths = 6,
  card(
    card_header("Del mapa al gráfico"),
    p("La ciudadanía ocupa el centro. Al empezar, sus líneas llegan a Presidencia, a las dos cámaras del Parlamento y a los 19 gobiernos departamentales."),
    p("El indicador Participantes cuenta una sola vez a cada integrante de la red visible, incluida la ciudadanía cuando interviene. La pestaña Comparación cuenta relaciones. Una misma institución puede cumplir más de una función."),
    p(strong("Ejemplo con ASSE. "), "Elegí ASSE y dejá todos los filtros activos. Vas a ver cuatro líneas y cinco vínculos porque Presidencia figura en Designación y en Control."),
    p("En Detalle, cada fila equivale a un vínculo. Sumá las cifras de las barras y vas a obtener el número de filas de la tabla.")
  ),
  card(
    card_header("Los cinco tipos de vínculo"),
    p(strong("Elección. "), "La ciudadanía vota a sus representantes y autoridades."),
    p(strong("Designación. "), "Una autoridad nombra a otra para un cargo."),
    p(strong("Venia. "), "El Senado da su acuerdo para una designación."),
    p(strong("Control. "), "Una institución supervisa determinadas decisiones de otra."),
    p(strong("Vinculación. "), "Un ministerio sirve de nexo con el Poder Ejecutivo.")
  ),
  card(
    card_header("Cómo usar los filtros"),
    p(strong("Hacia la selección"), " muestra a quienes actúan sobre la institución elegida. ",
      strong("Desde la selección"), " muestra las acciones que parten de ella."),
    p("El menú conserva los filtros. Al tocar un nombre en la rueda se muestran todos sus vínculos. Volver a ciudadanía restaura la vista inicial."),
    p("Para ver la red completa, elegí Todo el mapa en el menú. En el celular, ampliá el mapa con el botón de la esquina inferior derecha y deslizá la rueda hacia los lados.")
  ),
  card(
    card_header("Alcance de los datos"),
    p("El registro incluye a la ciudadanía y a 70 instituciones. Describe atribuciones y relaciones institucionales, sin medir cuántas veces se ejercieron."),
    p("Los datos corresponden al corte del 19 de diciembre de 2026. Una consulta vacía significa que el registro no contiene coincidencias con esos filtros.")
  )
)

# E. Reunimos las piezas en una página con navegación superior.
ui <- page_navbar(
  title = TITULO, theme = tema_curso, sidebar = barra,
  id = "vista", gap = "14px", fillable = FALSE, lang = "es",
  navbar_options = navbar_options(theme = "dark"),
  header = tagList(
    tags$head(tags$link(rel = "stylesheet", href = "estilo.css"),
              tags$script(src = "nodos.js")),
    div(class = "encabezado",
        p(SUBTITULO),
        div(class = "tema", "Modo claro / oscuro", input_dark_mode(id = "modo", mode = "light"))),
    div(class = "seleccion", role = "status",
        h2(textOutput("titulo", inline = TRUE)), textOutput("resumen"))
  ),
  nav_panel("Mapa", panel_mapa),
  nav_panel("Comparación", panel_graficos),
  nav_panel("Detalle", panel_tablas),
  nav_panel("Ayuda", panel_ayuda)
)

################################################################################
# SERVIDOR (SERVER)

server <- function(input, output, session) {

  # 1. Los filtros se aplican al cambiar un control.
  datos_filtrados <- reactive({
    foco <- req(input$foco)
    d <- vinculos[vinculos$tipo %in% input$tipos, ]
    if (foco == "todos") return(d)

    entra <- d$destino == foco
    sale <- d$origen == foco
    sentido <- req(input$sentido)
    if (sentido == "Entrantes") return(d[entra, ])
    if (sentido == "Salientes") return(d[sale, ])
    d[entra | sale, ]
  })

  # 2. Título, resumen e indicadores.
  mensaje <- "No hay vínculos con esos filtros. Probá ambas direcciones y marcá algún tipo."

  output$titulo <- renderText({
    if (req(input$foco) == "todos") return("Todo el mapa")
    nombres[[input$foco]]
  })

  output$resumen <- renderText({
    d <- datos_filtrados()
    if (nrow(d) == 0) return(mensaje)
    if (input$foco == "centro")
      return("El voto conecta a la ciudadanía con Presidencia, el Senado, la Cámara de Representantes y los 19 gobiernos departamentales.")
    if (input$foco == "todos") return(paste("Vínculos visibles", nrow(d), sep = " · "))
    otros <- setdiff(unique(c(d$origen, d$destino)), input$foco)
    if (length(otros) <= 5) return(paste("En relación con", paste(nombres[otros], collapse = ", ")))
    paste("Participantes relacionados", length(otros), sep = " · ")
  })

  output$cantidad <- renderText({
    nrow(datos_filtrados())
  })

  output$participantes <- renderText({
    d <- datos_filtrados()
    length(unique(c(d$origen, d$destino)))
  })

  # 3. Mapa interactivo y gráfico de barras.
  output$mapa <- renderUI({
    rueda(datos_filtrados(), input$foco)
  })

  output$grafico <- renderPlot({
    d <- datos_filtrados()
    validate(need(nrow(d) > 0, mensaje))
    # Mantener las cinco categorías, incluso las que tienen cero casos.
    cuenta <- as.data.frame(table(factor(d$tipo, levels = tipos)))
    names(cuenta) <- c("tipo", "cantidad")

    oscuro <- identical(input$modo, "dark")
    tinta <- if (oscuro) "#E6F1FC" else COLOR_TEXTO
    color <- if (oscuro) "#67DFCC" else COLOR_PRINCIPAL

    ggplot(cuenta, aes(x = cantidad, y = tipo)) +
      geom_col(fill = color, width = 0.6, orientation = "y") +
      geom_text(aes(label = cantidad), hjust = -0.35, color = tinta, size = 4) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.2)),
                         breaks = function(x) unique(round(pretty(x, 5)))) +
      labs(title = "Vínculos por tipo", x = "Cantidad de vínculos", y = NULL) +
      TEMA_GRAFICO +
      theme(text = element_text(color = tinta), axis.text = element_text(color = tinta),
            panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
            panel.grid.major.x = element_line(color = if (oscuro) "#415565" else "#DEEAEB"))
  }, bg = "transparent", res = 92)

  # 4. La tabla y la descarga usan las mismas filas con nombres legibles.
  datos_tabla <- reactive({
    d <- datos_filtrados()
    data.frame(Origen = unname(nombres[d$origen]), Relación = d$tipo,
               Destino = unname(nombres[d$destino]), Fuente = d$norma, Artículo = d$articulo)
  })

  output$tabla <- renderTable({
    validate(need(nrow(datos_tabla()) > 0, mensaje))
    datos_tabla()
  }, striped = TABLA_RAYADA, spacing = "s")

  output$descarga <- downloadHandler(
    filename = "vinculos.csv",
    content = function(file) {
      write.csv2(datos_tabla(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # 5. Un clic en el mapa o en el botón actualiza los controles de la interfaz.
  mostrar_vinculos <- function(id) {
    updateSelectInput(session, "foco", selected = id)
    updateRadioButtons(session, "sentido", selected = "Ambas")
    updateCheckboxGroupInput(session, "tipos", selected = tipos)
    nav_select("vista", "Mapa")
  }

  observeEvent(input$nodo, {
    req(input$nodo %in% nodos$id)
    mostrar_vinculos(input$nodo)
  })

  observeEvent(input$reiniciar, {
    mostrar_vinculos(INICIO)
  })
}

################################################################################
# EJECUTAR LA APP

shinyApp(ui, server)
