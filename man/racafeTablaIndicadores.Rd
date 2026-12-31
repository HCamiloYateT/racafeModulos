\name{racafeTablaIndicadores}
\alias{racafeTablaIndicadores}
\title{Tabla comparativa de indicadores}
\description{Mes y acumulado del año y del anterior, con la variación interanual debajo de cada valor del año. Devuelve HTML para usar dentro de un renderUI: no consulta datos ni crea observadores.}
\usage{
racafeTablaIndicadores(datos, periodo = NULL, titulo = NULL, icono = NULL, tooltip = NULL, metas = NULL,
                       evento = NULL, nota = NULL, compacto = TRUE, rotulo = "Indicador",
                       columnas = NULL)
}
\arguments{
\item{datos}{Data frame con una fila por indicador y las columnas numéricas \code{mes}, \code{acum}, \code{mes_ant} y \code{acum_ant}, además de \code{indicador}. Ver Detalles para las opcionales.}
\item{periodo}{Fecha del mes elegido; genera los encabezados.}
\item{titulo, icono}{Título de la tabla y nombre de su icono.}
\item{tooltip}{Textos de la ayuda o un componente ya construido.}
\item{metas}{Lista de \code{list(etiqueta, valores, formato)}, con uno o cuatro valores en el orden de las columnas. Van siempre en el encabezado, a la derecha; si no son iguales en los cuatro periodos, con el año o el periodo de cada una. La primera es la meta del semáforo y la segunda, su límite aceptable.}
\item{evento}{ID completo del input que recibe \code{list(id, col)} al seleccionar un valor. NULL deja la tabla sin selección.}
\item{nota}{Notas al pie, una por línea.}
\item{compacto}{FALSE aumenta el espacio entre filas.}
\item{rotulo}{Encabezado de la primera columna.}
\item{columnas}{Para mostrar menos de cuatro columnas: vector con sus títulos, con nombres entre \code{mes}, \code{acum}, \code{mes_ant} y \code{acum_ant}. Con él no se necesita \code{periodo} y solo hay variación si está la columna del año anterior.}
}
\details{
Columnas opcionales de \code{datos}:
\itemize{
\item \code{grupo}: nombre del grupo de la fila. Las filas seguidas de un mismo grupo van bajo un encabezado con su nombre.
\item \code{formato}: nombre registrado en \code{racafeShiny::ObtenerFormato()}; "coma" si falta.
\item \code{variacion}: "tasa", "puntos", "absoluta" o "ninguna"; por defecto, puntos para los porcentajes y tasa para el resto. \code{var_mes} y \code{var_acum} traen la variación ya calculada, como proporción.
\item \code{sentido}: 1 si subir es favorable, -1 si no y 0 si no se califica.
\item \code{color} o \code{color_mes}, \code{color_acum}...: color del valor ya determinado; tiene prioridad sobre \code{semaforo}.
\item \code{semaforo}: "ascendente" o "descendente", frente a \code{metas}.
\item \code{id}, \code{seleccionable}, \code{ayuda} y \code{destacar}: identificador del evento, si la fila se puede seleccionar, su texto emergente y si es un total. \code{seleccionable} y \code{ayuda} admiten sufijo por periodo.
}
El consumidor debe validar en el servidor el \code{id} y la \code{col} que recibe.
}
\value{Un tag de Shiny.}
