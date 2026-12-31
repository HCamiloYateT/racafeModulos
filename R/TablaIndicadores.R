# Tabla comparativa de indicadores ----
# Mes y acumulado del año y del anterior, con la variación debajo del valor. Los datos llegan preparados
.rti_periodos <- c("mes", "acum", "mes_ant", "acum_ant")
.rti_colores <- c(bien = "#1A7A5E", alerta = "#F39C12", mal = "#C0392B", neutro = "#6C757D")

.rti_formatear <- function(x, formato) if (is.finite(x)) racafeShiny::ObtenerFormato(formato)(x) else "\u2014"

.rti_dependencia <- function() htmltools::htmlDependency("racafe-tabla-indicadores", "1.0.0",
  src = c(file = system.file("tabla-indicadores", package = "racafeModulos")), stylesheet = "tabla-indicadores.css")

## Encabezados según el mes elegido
.rti_titulos <- function(periodo) {
  periodo <- as.Date(periodo)
  meses <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun", "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")
  anho <- as.integer(format(periodo, "%Y"))
  paste0(c(meses[as.integer(format(periodo, "%m"))], "Acum"), ". ", rep(c(anho, anho - 1L), each = 2))
}

## Una meta en el encabezado. Si no es la misma en los cuatro periodos, dice de qué año o periodo es cada una
.rti_meta <- function(meta, periodo, titulos) {
  x <- unname(meta$valores)
  if (length(unique(x)) == 1) return(paste0(meta$etiqueta, ": ", .rti_formatear(x[1], meta$formato)))
  if (identical(x[c(1, 3)], x[c(2, 4)])) {
    x <- x[c(1, 3)]
    titulos <- as.integer(format(as.Date(periodo), "%Y")) - 0:1
  }
  hay <- is.finite(x)
  paste(meta$etiqueta, paste0(titulos[hay], ": ", vapply(x[hay], .rti_formatear, "", meta$formato), collapse = ", "))
}

## Color de un valor frente a su meta y, si lo hay, a su límite aceptable
.rti_semaforo <- function(valor, tipo, meta, limite = meta) {
  if (!tipo %in% c("ascendente", "descendente") || !all(is.finite(c(valor, meta, limite)))) return(NULL)
  signo <- if (tipo == "ascendente") 1 else -1
  nivel <- if (signo * valor >= signo * meta) "bien" else if (signo * valor >= signo * limite) "alerta" else "mal"
  .rti_colores[[nivel]]
}

## Variación en segundo nivel. El signo y el color salen de lo que se muestra, para no escribir -0.0%
.rti_variacion <- function(valor, anterior, cambio, tipo, sentido, formato) {
  if (tipo == "ninguna" || !is.finite(valor)) return(NULL)
  # La variación ya calculada llega como proporción; si falta, sale de los dos valores
  if (is.finite(cambio)) anterior <- 1 else cambio <- valor - anterior
  if (tipo == "tasa") cambio <- if (is.finite(anterior) && anterior != 0) cambio / abs(anterior) else NA_real_
  texto <- "\u2014"
  if (is.finite(cambio)) {
    digitos <- c(tasa = 1, puntos = 2)
    if (tipo != "absoluta") cambio <- round(100 * cambio, digitos[[tipo]]) + 0
    texto <- if (tipo == "absoluta") .rti_formatear(cambio, formato) else paste0(
      formatC(cambio, format = "f", digits = digitos[[tipo]], big.mark = ","), if (tipo == "puntos") " pp" else "%")
    if (cambio > 0) texto <- paste0("+", texto)
  }
  favor <- if (is.finite(cambio)) sign(cambio) * sentido else 0
  color <- .rti_colores[[if (favor > 0) "bien" else if (favor < 0) "mal" else "neutro"]]
  shiny::tags$span(class = "rti-variacion", style = paste0("color:", color, ";"), texto)
}

#' racafeTablaIndicadores: tabla comparativa de cinco columnas con la variación interanual en segundo nivel
#' @export
racafeTablaIndicadores <- function(datos, periodo = NULL, titulo = NULL, icono = NULL, tooltip = NULL, metas = NULL,
                                   evento = NULL, nota = NULL, compacto = TRUE, rotulo = "Indicador",
                                   columnas = NULL) {
  # Las cuatro del periodo o, con `columnas`, solo las que se pidan y con su título
  if (is.null(columnas)) columnas <- stats::setNames(.rti_titulos(periodo), .rti_periodos)
  periodos <- names(columnas)
  if (!length(periodos) || !all(periodos %in% .rti_periodos)) {
    stop("columnas debe tener nombres entre ", paste(.rti_periodos, collapse = ", "), call. = FALSE)
  }
  faltan <- setdiff(c("indicador", periodos), names(datos))
  if (length(faltan)) stop("Faltan columnas en datos: ", paste(faltan, collapse = ", "), call. = FALSE)
  # Valor opcional de una fila, que puede ser distinto en cada periodo: color_mes, color_acum...
  opcion <- function(i, nombre, otro, p = NULL) {
    for (columna in c(if (!is.null(p)) paste0(nombre, "_", p), nombre)) {
      x <- datos[[columna]][i]
      if (length(x) && !is.na(x)) return(x)
    }
    otro
  }
  metas <- lapply(metas, function(x) {
    list(etiqueta = x$etiqueta, formato = if (is.null(x$formato)) "porcentaje" else x$formato,
         valores = stats::setNames(rep_len(as.numeric(unlist(x$valores)), 4), .rti_periodos))
  })
  celda <- function(i, p) {
    valor <- as.numeric(datos[[p]][i])
    formato <- opcion(i, "formato", "coma")
    vigente <- !endsWith(p, "_ant")
    de_meta <- lapply(metas, function(x) x$valores[[p]])
    color <- opcion(i, "color", NULL, p)
    if (is.null(color) && length(metas)) color <- .rti_semaforo(valor, opcion(i, "semaforo", "neutro"), de_meta[[1]],
                                                                de_meta[[min(2, length(metas))]])
    texto <- .rti_formatear(valor, formato)
    compara <- paste0(p, "_ant") %in% periodos
    contenido <- shiny::tagList(shiny::tags$span(class = "rti-valor", texto), if (compara) .rti_variacion(valor,
      as.numeric(datos[[paste0(p, "_ant")]][i]), as.numeric(opcion(i, paste0("var_", p), NA)),
      opcion(i, "variacion", if (formato == "porcentaje") "puntos" else "tasa"), opcion(i, "sentido", 0), formato))
    if (!is.null(evento) && opcion(i, "seleccionable", TRUE, p)) {
      seleccion <- list(id = opcion(i, "id", as.character(i)), col = p)
      contenido <- shiny::tags$button(type = "button", contenido,
        `aria-label` = paste(datos$indicador[i], columnas[[p]], texto),
        onclick = sprintf("Shiny.setInputValue(%s,%s,{priority:'event'});", jsonlite::toJSON(evento, auto_unbox = TRUE),
                          jsonlite::toJSON(seleccion, auto_unbox = TRUE)))
    }
    shiny::tags$td(class = if (vigente) "rti-vigente" else "rti-anterior", title = opcion(i, "ayuda", NULL, p),
      style = if (!is.null(color) && is.finite(valor)) paste0("color:", color, ";"), contenido)
  }
  filas <- lapply(seq_len(nrow(datos)), function(i) {
    # Las filas seguidas de un mismo grupo llevan encima su nombre
    grupo <- opcion(i, "grupo", NULL)
    shiny::tagList(
      if (!is.null(grupo) && (i == 1 || !identical(datos$grupo[i - 1], grupo))) shiny::tags$tr(class = "rti-grupo",
        shiny::tags$th(scope = "rowgroup", colspan = length(periodos) + 1, shiny::tags$span(grupo))),
      shiny::tags$tr(class = if (opcion(i, "destacar", FALSE)) "rti-destacada",
        shiny::tags$th(scope = "row", title = opcion(i, "ayuda", NULL), shiny::tags$span(datos$indicador[i])),
        lapply(periodos, function(p) celda(i, p))))
  })
  if (is.character(tooltip)) tooltip <- racafeForms::racafeMethodology(title = "Información", icon = "info",
    racafeForms::racafeNoticeList(tooltip, variant = "footnote"))

  htmltools::attachDependencies(shiny::tags$div(class = "racafe-tabla-indicadores",
    style = if (!compacto) "--rti-fila:6px;",
    if (!is.null(titulo) || length(metas)) shiny::tags$div(class = "rti-titulo",
      if (!is.null(titulo)) shiny::tagList(if (!is.null(icono)) shiny::icon(icono, class = "rti-icono"),
                                           shiny::tags$span(titulo), tooltip),
      if (length(metas)) shiny::tags$span(class = "rti-metas",
        paste(vapply(metas, .rti_meta, "", periodo = periodo, titulos = unname(columnas)), collapse = " \u00b7 "))),
    shiny::tags$div(class = "rti-marco", shiny::tags$table(
      shiny::tags$thead(shiny::tags$tr(lapply(c(rotulo, unname(columnas)), function(x) shiny::tags$th(scope = "col",
        shiny::tags$span(x))))),
      shiny::tags$tbody(filas))),
    .vancouver_nota(nota)), .rti_dependencia(), append = TRUE)
}
