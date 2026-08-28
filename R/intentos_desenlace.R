# Desenlace del intento y razón de no registro ---------------------------
#
# El acuerdo con campo (ver R/registro_contactos.R) guarda cada toque de
# puerta en INT_1..INT_15. Desde el 312 (Huehuetoca, ago-2026) el
# cuestionario agrega `razon_1..razon_15`: cuando el desenlace es "no
# hubo registro", campo dice POR QUÉ, en 19 opciones cerradas más una
# 20ª de texto libre ("Otro": `razon_1` trae `showOtherItem: TRUE` con
# `otherText: "Otro"`, y el texto que campo escribe aterriza en
# `otherText_razon_1..15`, verificado contra el cuestionario real).
#
# Las 19 opciones cerradas significan tres cosas operativas distintas, y
# confundirlas es exactamente el problema que el 309 no pudo resolver
# —tenía una sola opción ambigua usada con dos significados, así que una
# manzana trabajada y una nunca visitada se leían idénticas—:
#
#   no_vivienda                : la puerta NO era vivienda (iglesia,
#                                escuela, baldío...). No consumió
#                                presupuesto de puertas y no cuenta como
#                                fallo: la tasa de efectividad se mide
#                                sobre puertas de VIVIENDA.
#   sin_acceso                 : la manzana no se pudo trabajar (privada
#                                cerrada, población hostil, inseguridad,
#                                camino bloqueado). Hay que recorrer
#                                reserva.
#   recorrida_sin_entrevistas  : la manzana SÍ se recorrió y no dio
#                                entrevistas. Queda CERRADA: mandar a
#                                campo de vuelta es trabajo perdido.
#
# "Otro" es una CUARTA clase, otro_revisar, y a propósito NO se pliega a
# ninguna de las tres: su significado lo define el texto libre y la
# decisión sobre la manzana es humana, no automática. Los dos casos que
# campo ya registró lo muestran: "lesión de encuestador" no dice nada de
# la manzana (es una interrupción operativa; la manzana sigue pendiente),
# y "pared de la mz, la entrada es por la otra calle" es navegación (hay
# que volver por el otro lado). Plegar cualquiera de los dos a
# no_vivienda o a sin_acceso le daría a campo una instrucción equivocada.
# Sin esta clase, "Otro" caía en NA junto con lo realmente desconocido, y
# esos toques quedaban invisibles: no descontaban presupuesto, no
# disparaban sustitución y no cerraban la manzana —el mismo modo de
# falla que las otras tres clases existen para eliminar.

.RAZON_NO_REGISTRO <- list(
  no_vivienda = c(
    "Iglesia",
    "Plaza Municipal",
    "Jardín / Canchas deportivas",
    "Escuela, universidad o centro educativo",
    "Hospital, clínica o centro de salud",
    "Centro comercial",
    "Mercado público",
    "Fábrica, bodega o zona industrial",
    "Oficinas, negocios o gubernamental",
    "Cementerio o panteón",
    "Estacionamiento público o pensión de autos",
    "Terreno baldío",
    "Manzana en construcción u obra negra",
    "Manzana abandonada o inmuebles en ruinas"
  ),
  sin_acceso = c(
    "Privada o fraccionamiento cerrado (sin acceso)",
    "Población hostil (corrieron o amenazaron al equipo)",
    "Zona con problemas de inseguridad o delincuencia",
    "Camino o acceso bloqueado"
  ),
  recorrida_sin_entrevistas = c(
    "Se hizo el recorrido, pero no se obtuvieron entrevistas"
  ),
  otro_revisar = c(
    "Otro"
  )
)

# Cuatro desenlaces canónicos de INT_N. `sin_registro` lleva DOS
# redacciones porque el 312 tiene ambas en producción (verificado
# 2026-08-27: 1 registro con la corta y 4 con la larga). Colapsarlas no
# es cosmética: sin esto el conteo de acceso sale partido en dos y el
# candado de cobertura mide la mitad de lo que cree.
.RESULTADO_INTENTO <- list(
  efectiva     = "Abrieron la puerta y aceptaron la entrevista",
  rechazo      = "Abrieron la puerta y rechazaron la entrevista",
  no_abrio     = "No abrieron la puerta",
  sin_registro = c("No hay acceso a la vivienda",
                   "No hay acceso a la vivienda / No es una vivienda")
)

# Llave de comparación: sin acentos, minúsculas, sin puntuación ni
# espacios de sobra. Reusa .normalizar_resultado() de
# R/registro_contactos.R, que ya usa chartr y no iconv//TRANSLIT (en
# macOS TRANSLIT vuelve "ó" -> "'o" y la llave cambiaría por plataforma).
.llave_texto <- function(x) .normalizar_resultado(trimws(as.character(x)))

.mapear_canonico <- function(x, catalogo, que) {
  llaves <- unlist(lapply(names(catalogo), function(k) {
    stats::setNames(rep(k, length(catalogo[[k]])), .llave_texto(catalogo[[k]]))
  }))
  lx <- .llave_texto(x)
  # vacío / NA no es "desconocido": es "no contestó". No se avisa.
  vacio <- is.na(lx) | lx == ""
  res <- unname(llaves[lx])
  desconocido <- !vacio & is.na(res)
  if (any(desconocido)) {
    warning(que, " fuera del catálogo (quedan NA): ",
            paste(unique(trimws(as.character(x)[desconocido])), collapse = ", "),
            call. = FALSE)
  }
  res
}

#' Catálogo de razones de no registro
#'
#' Las 20 opciones de `razon_1..razon_15` del cuestionario 312: 19
#' cerradas más "Otro" (texto libre, ver `otro_revisar` en
#' [clasificar_razon_no_registro()]), con la clase operativa a la que
#' pertenece cada una.
#'
#' @return `tibble` con `razon` (el texto del cuestionario) y `clase`
#'   (`"no_vivienda"`, `"sin_acceso"`, `"recorrida_sin_entrevistas"` u
#'   `"otro_revisar"`).
#' @export
catalogo_razon_no_registro <- function() {
  tibble::tibble(
    razon = unlist(.RAZON_NO_REGISTRO, use.names = FALSE),
    clase = rep(names(.RAZON_NO_REGISTRO),
                lengths(.RAZON_NO_REGISTRO))
  )
}

#' Clasificar la razón de no registro en su clase operativa
#'
#' @param x Vector de razones tal como vienen del snapshot.
#' @return `character` de la misma longitud con la clase
#'   (`"no_vivienda"`, `"sin_acceso"`, `"recorrida_sin_entrevistas"` u
#'   `"otro_revisar"`), o `NA` para vacíos y para razones fuera del
#'   catálogo (estas últimas con aviso). `"Otro"` clasifica como
#'   `otro_revisar` SIN aviso —es una opción legítima del cuestionario,
#'   no un valor desconocido— y a propósito no se reparte entre las
#'   otras tres clases: su significado depende del texto libre que campo
#'   escribió en `otherText_razon_N` (mismo número de intento), y decidir
#'   qué hacer con la manzana requiere leerlo; plegarla a `no_vivienda` o
#'   `sin_acceso` sin leerlo le daría a campo una instrucción equivocada.
#' @export
clasificar_razon_no_registro <- function(x) {
  .mapear_canonico(x, .RAZON_NO_REGISTRO, "Razón de no registro")
}

#' Normalizar el desenlace del intento a cuatro valores canónicos
#'
#' @param x Vector de desenlaces tal como vienen de `INT_1..INT_15`.
#' @return `character` con `"efectiva"`, `"rechazo"`, `"no_abrio"` o
#'   `"sin_registro"`; `NA` para vacíos y para desenlaces fuera del
#'   catálogo (estos últimos con aviso).
#' @export
normalizar_resultado_intento <- function(x) {
  .mapear_canonico(x, .RESULTADO_INTENTO, "Desenlace de intento")
}
