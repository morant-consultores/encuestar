# Desenlace canónico del intento (cuestionario 312, Huehuetoca).
#
# `INT_N` trae CUATRO desenlaces, pero el 312 los escribió con DOS redacciones
# para el mismo caso ("No hay acceso a la vivienda" y ".../ No es una
# vivienda"). Sin normalizar, el conteo de acceso sale partido en dos.
#
# `razon_N` ("¿Cuál es la razón por la que no hubo registro?") solo se contesta
# cuando el desenlace es `sin_registro`. Sus 19 opciones cerradas significan
# TRES cosas operativas distintas: la puerta no era vivienda (se descuenta del
# presupuesto), la manzana no se pudo trabajar (se recorre reserva), o la
# manzana SÍ se recorrió y no dio entrevistas (queda cerrada). Hay una 20ª
# opción, "Otro" (texto libre en `otherText_razon_N`), que a propósito NO se
# reparte entre esas tres: es su propia cuarta clase, `otro_revisar`.

test_that("el catálogo trae las 20 razones del cuestionario en 4 clases", {
  cat_raz <- catalogo_razon_no_registro()
  expect_s3_class(cat_raz, "tbl_df")
  expect_equal(nrow(cat_raz), 20)
  expect_equal(sort(names(cat_raz)), c("clase", "razon"))
  expect_equal(
    as.integer(table(cat_raz$clase)[c("no_vivienda", "otro_revisar",
                                      "recorrida_sin_entrevistas",
                                      "sin_acceso")]),
    c(14L, 1L, 1L, 4L)
  )
})

test_that("clasificar_razon_no_registro manda cada razón a su clase", {
  expect_equal(clasificar_razon_no_registro("Iglesia"), "no_vivienda")
  expect_equal(clasificar_razon_no_registro("Terreno baldío"), "no_vivienda")
  expect_equal(clasificar_razon_no_registro("Manzana abandonada o inmuebles en ruinas"),
               "no_vivienda")
  expect_equal(clasificar_razon_no_registro("Camino o acceso bloqueado"), "sin_acceso")
  expect_equal(clasificar_razon_no_registro("Privada o fraccionamiento cerrado (sin acceso)"),
               "sin_acceso")
  expect_equal(
    clasificar_razon_no_registro("Se hizo el recorrido, pero no se obtuvieron entrevistas"),
    "recorrida_sin_entrevistas"
  )
})

test_that("clasificar_razon_no_registro tolera acentos, mayúsculas y espacios", {
  # el cuestionario 312 guarda las opciones CON espacio final; y un export
  # crudo puede perder los acentos
  expect_equal(clasificar_razon_no_registro("  IGLESIA  "), "no_vivienda")
  expect_equal(clasificar_razon_no_registro("Terreno baldio"), "no_vivienda")
  expect_equal(clasificar_razon_no_registro("Cementerio o panteon"), "no_vivienda")
})

test_that("clasificar_razon_no_registro devuelve NA y avisa lo que no reconoce", {
  expect_warning(res <- clasificar_razon_no_registro(c("Iglesia", "Marciano")),
                 "Marciano")
  expect_equal(res, c("no_vivienda", NA_character_))
  # vacío y NA no son desconocidos: son "no contestó la razón"
  expect_silent(res2 <- clasificar_razon_no_registro(c(NA, "", "   ")))
  expect_true(all(is.na(res2)))
})

test_that("clasificar_razon_no_registro reconoce \"Otro\" como su propia clase, sin aviso", {
  # "Otro" es una opción LEGÍTIMA del cuestionario (razon_1 trae
  # showOtherItem: TRUE, otherText: "Otro"), no un valor desconocido: avisar
  # igual que con un desconocido apagaría la señal de alerta real (una razón
  # que sí está fuera del catálogo). El contraste es el punto del test.
  expect_silent(res <- clasificar_razon_no_registro("Otro"))
  expect_equal(res, "otro_revisar")
  expect_warning(res2 <- clasificar_razon_no_registro("Marciano"), "Marciano")
  expect_true(is.na(res2))
})

test_that("normalizar_resultado_intento colapsa las DOS redacciones de sin_registro", {
  # esto es el bug que se está previniendo: el 312 tiene ambas en producción
  expect_equal(
    normalizar_resultado_intento(c("No hay acceso a la vivienda",
                                   "No hay acceso a la vivienda / No es una vivienda")),
    c("sin_registro", "sin_registro")
  )
})

test_that("normalizar_resultado_intento cubre los cuatro desenlaces", {
  expect_equal(
    normalizar_resultado_intento(c(
      "Abrieron la puerta y aceptaron la entrevista ",
      "Abrieron la puerta y rechazaron la entrevista ",
      "No abrieron la puerta ",
      "No hay acceso a la vivienda / No es una vivienda ")),
    c("efectiva", "rechazo", "no_abrio", "sin_registro")
  )
})

test_that("normalizar_resultado_intento avisa lo desconocido y no lo inventa", {
  expect_warning(res <- normalizar_resultado_intento(c("No abrieron la puerta", "Otra cosa")),
                 "Otra cosa")
  expect_equal(res, c("no_abrio", NA_character_))
})
