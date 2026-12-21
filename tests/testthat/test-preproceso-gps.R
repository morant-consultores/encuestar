# Evita el constructor (exige cuestionario/muestra); sólo prueba preparar_respuestas().
PreprocesoGps <- R6::R6Class(
  inherit = encuestar::Preproceso,
  public = list(initialize = function(bd_respuestas) self$bd_respuestas <- bd_respuestas)
)

test_that("preparar_respuestas usa el gps_N del último intento, no gps_extra", {
  bd <- tibble::tibble(
    Id = c(1L, 2L),
    INT1 = c("No abrieron la puerta", "Abrieron la puerta y aceptaron la entrevista"),
    finalizar = c("Finalizar", "Finalizar"),
    cluster = c("10", "20"),
    gps_1 = c("19.1, -99.1", "19.5, -99.5"),
    gps_2 = c("19.2, -99.2", NA),
    gps_10 = c("", NA),
    gps_extra_1 = c("19.3, -99.3", "19.6, -99.6"),
    gps_extra_2 = c("19.4, -99.4", "19.7, -99.7")
  )
  p <- PreprocesoGps$new(bd)
  p$preparar_respuestas()
  out <- p$bd_respuestas_preparadas
  expect_equal(out$gps[out$Id == 1L], "19.2, -99.2")
  expect_equal(out$gps[out$Id == 2L], "19.5, -99.5")
})

test_that("el N se compara como número (gps_10 gana a gps_2)", {
  bd <- tibble::tibble(
    Id = 1L, INT1 = "x", finalizar = "Finalizar", cluster = "1",
    gps_10 = "19.9, -99.9", gps_2 = "19.2, -99.2"
  )
  p <- PreprocesoGps$new(bd)
  p$preparar_respuestas()
  expect_equal(p$bd_respuestas_preparadas$gps, "19.9, -99.9")
})

test_that("se salta gps_N sin coordenadas", {
  bd <- tibble::tibble(
    Id = 1L, INT1 = "x", finalizar = "Finalizar", cluster = "1",
    gps_1 = "19.1, -99.1", gps_2 = "No fue posible obtener la ubicación"
  )
  p <- PreprocesoGps$new(bd)
  p$preparar_respuestas()
  expect_equal(p$bd_respuestas_preparadas$gps, "19.1, -99.1")
})
