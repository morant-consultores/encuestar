# Registro de contactos por intento -------------------------------------
#
# Acuerdo metodológico con campo: cada renglón del snapshot acumula TODOS
# sus intentos de entrevista (tocó y no abrió, rechazo, efectiva, ...)
# hasta un máximo de 15, en columnas INT_1..INT_15 (según la ola, el
# esquema puede venir sin guión: INT1..INT15). El audio solo se graba
# mientras se contesta el cuestionario (el renglón), así que auditoría
# usa este registro para verificar que el encuestador siguió la
# metodología entre grabación y grabación.
#
# Estado en Chihuahua (verificado 2026-07): feb-2026 trae el esquema
# INT1..INT15 pero VACÍO (la app aún no registraba el detalle);
# sep-2025 ni siquiera trae el esquema. Ambas olas sí traen `INT` (el
# número del intento en que se logró la entrevista, topado en 15), que
# sirve de respaldo para contar contactos mientras el detalle empieza a
# fluir en la próxima ola.

.detectar_columnas_intentos <- function(bd, prefijo = NULL,
                                        max_intentos = 15) {
  candidatos <- if (is.null(prefijo)) c("INT_", "INT") else prefijo
  for (p in candidatos) {
    cols <- paste0(p, seq_len(max_intentos))
    cols <- cols[cols %in% names(bd)]
    if (length(cols) > 0) {
      return(list(cols = cols, prefijo = p))
    }
  }
  list(cols = character(0), prefijo = NA_character_)
}

.normalizar_resultado <- function(x) {
  # chartr y no iconv//TRANSLIT: en macOS TRANSLIT vuelve "ó" -> "'o" y el
  # nombre de columna cambiaría por plataforma
  x <- chartr("áéíóúÁÉÍÓÚñÑüÜ",
              "aeiouaeiounnuu", x)
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}

#' Pivotear los intentos de entrevista de ancho a largo
#'
#' Convierte las columnas de intentos del snapshot (`INT_1..INT_15` o
#' `INT1..INT15`, una por toque de puerta hasta el máximo acordado de 15)
#' a formato largo: una fila por intento con su número y su resultado
#' (tocó y no abrió, rechazo, efectiva, ...). Es el insumo de auditoría
#' (verificar la metodología del encuestador contra la grabación, que
#' solo existe para el cuestionario) y de [derivar_registro_contactos()].
#'
#' @param bd Snapshot de entrevistas (una fila por renglón levantado).
#' @param id Columna que identifica el renglón (default `"SbjNum"`).
#' @param seccion Columna de la sección (default `"SECCION"`).
#' @param prefijo Prefijo de las columnas de intentos. `NULL` (default)
#'   autodetecta: primero `INT_`, luego `INT`.
#' @param max_intentos Máximo de intentos registrables (default 15, el
#'   acuerdo con campo).
#' @param codigos Catálogo opcional para recodificar resultados: vector
#'   nombrado `c("1" = "Efectiva", "2" = "No abrió", ...)`. Los códigos
#'   fuera del catálogo se conservan crudos y se avisa (no se pierde
#'   información).
#' @param extras Vector **nombrado** de prefijos de familias paralelas a
#'   cargar junto al resultado: `c(manzana_num = "mza_", razon = "razon_",
#'   gps = "gps_")`. El nombre es la columna de salida; el valor, el
#'   prefijo COMPLETO en el snapshot, separador incluido (igual que
#'   `prefijo`/`INT_`: hay olas sin guión bajo y la función no puede
#'   asumir uno). Al valor se le pega el número del intento, igual que a
#'   `INT_N`. Las familias que la ola no traiga se omiten con aviso, no
#'   con error: cada ola tiene las suyas y el 309 no tenía `razon_N`. Un
#'   extra queda anclado a los intentos que sí sobreviven al pivote base
#'   (los que tienen `resultado`): si un intento trae valor en la
#'   familia pero `INT_N` no existe o viene vacío para ese número, ese
#'   valor se descarta sin aviso — es consecuencia de indexar por
#'   intento, no un error de captura.
#'
#'   Estas familias se esperan tal como las entrega el ETL del
#'   Opinómetro en las tablas `snapshot_id_*`, pero un snapshot armado
#'   por `clase_preprocesamiento` hoy las trata de tres formas
#'   distintas: `INT_*` se re-adjunta completa (lista para esta
#'   función); `gps_N` se colapsa en una sola columna `gps` (última
#'   lectura válida por Id), así que la familia no está disponible Y el
#'   nombre `gps` ya está ocupado por otra cosa; `mza_`/`razon_` no se
#'   mencionan en esa clase (ni se descartan ni se re-adjuntan: si el
#'   crudo que recibe ya las trae, sobreviven tal cual; si no, no
#'   están). Un estudio que necesite estas familias por intento tiene
#'   que revisar o extender esa clase primero.
#'
#'   Si `id` se repite en el snapshot, un `extras` no vacío falla
#'   explícitamente: el join por intento fabricaría combinaciones de
#'   `resultado` y extras que nunca coexistieron en el renglón original.
#'   El camino sin `extras` no une nada y no tiene esta restricción.
#'   `NULL` (default) devuelve exactamente el resultado histórico.
#'
#' @return `tibble` con una fila por intento registrado: las columnas
#'   `id` y `seccion`, `intento` (1..`max_intentos`) y `resultado`.
#'   Si las columnas existen pero vienen vacías (caso Chihuahua
#'   feb-2026), devuelve 0 filas con un aviso.
#' @export
pivotar_intentos <- function(bd, id = "SbjNum", seccion = "SECCION",
                             prefijo = NULL, max_intentos = 15,
                             codigos = NULL, extras = NULL) {
  for (col in c(id, seccion)) {
    if (!col %in% names(bd)) {
      stop("No existe la columna `", col, "` en el snapshot.", call. = FALSE)
    }
  }
  det <- .detectar_columnas_intentos(bd, prefijo, max_intentos)
  cols <- det$cols
  if (length(cols) == 0) {
    stop(
      "No hay columnas de intentos en el snapshot (se buscaron INT_1..INT_",
      max_intentos, " e INT1..INT", max_intentos, "). Este es el registro ",
      "acordado con campo; si la ola es previa al acuerdo, usa ",
      "derivar_registro_contactos(), que cae a la columna `INT`.",
      call. = FALSE
    )
  }

  largo <- bd |>
    dplyr::select(dplyr::all_of(c(id, seccion, cols))) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(cols), as.character)) |>
    tidyr::pivot_longer(
      dplyr::all_of(cols),
      names_to = "intento", values_to = "resultado"
    ) |>
    dplyr::mutate(
      # el número de intento sale del prefijo DETECTADO (no de un regex
      # fijo: con un prefijo personalizado daría NA); substring y no sub()
      # para no interpretar el prefijo como regex
      intento = as.integer(substring(intento, nchar(det$prefijo) + 1L)),
      resultado = trimws(resultado)
    ) |>
    dplyr::filter(!is.na(resultado), resultado != "") |>
    dplyr::arrange(.data[[id]], intento)

  # ---- familias paralelas indexadas por el MISMO intento ----
  # Se pivotea cada una por separado y se une por (id, intento) en vez de
  # pivotear todo junto: `pivot_longer` con names_pattern exige que todas
  # las familias tengan el mismo juego de sufijos, y en el snapshot no lo
  # tienen (un renglón puede traer mza_1..mza_9 y razon_1 nada más).
  if (length(extras) > 0) {
    if (is.null(names(extras)) || any(!nzchar(names(extras)))) {
      stop("`extras` tiene que venir nombrado: c(salida = \"prefijo\").",
           call. = FALSE)
    }

    # guarda de unicidad: el camino SIN extras no llega aquí (no hace
    # join, no tiene este riesgo, y el contrato de no-regresión exige
    # que tolere `id` repetido igual que siempre). El esquema tampoco lo
    # garantiza (el índice de SbjNum en snapshot_id_312 es NO único y no
    # hay primary key), así que aunque hoy no se repita en producción,
    # un `id` repetido con `extras` uniría cada familia por separado y
    # el `left_join` multiplicaría filas en cascada (2 duplicados => 2x
    # por familia unida), fabricando combinaciones de `resultado` y
    # extras que nunca coexistieron en el renglón original.
    dup <- bd[[id]][duplicated(bd[[id]])]
    if (length(dup) > 0) {
      dup <- unique(dup)
      stop(
        "`", id, "` tiene ", length(dup), " valor(es) repetido(s) en el ",
        "snapshot (", paste(utils::head(dup, 5), collapse = ", "),
        if (length(dup) > 5) ", ..." else "", "): con `extras` cada ",
        "familia se une por (`", id, "`, intento), y un `", id, "` ",
        "repetido multiplicaría las filas y podría emparejar `resultado` ",
        "con valores de otro renglón que nunca coexistieron en el ",
        "original.",
        call. = FALSE
      )
    }

    for (salida in names(extras)) {
      # el valor de `extras` trae su separador incluido (igual que
      # `prefijo`/`INT_`): no se le pega un "_" aquí porque hay olas que
      # NO usan guión bajo y la función no puede adivinar cuál aplica
      pre <- extras[[salida]]
      cols_e <- paste0(pre, seq_len(max_intentos))
      cols_e <- cols_e[cols_e %in% names(bd)]
      if (length(cols_e) == 0) {
        warning("La familia `", pre, "1..", max_intentos, "` no existe en ",
                "este snapshot: la columna `", salida, "` se omite.",
                call. = FALSE)
        next
      }
      ancho <- bd |>
        dplyr::select(dplyr::all_of(c(id, cols_e))) |>
        dplyr::mutate(dplyr::across(dplyr::all_of(cols_e), as.character)) |>
        tidyr::pivot_longer(dplyr::all_of(cols_e),
                           names_to = "intento", values_to = salida) |>
        dplyr::mutate(
          # substring y no sub(): el prefijo no se interpreta como regex
          intento = as.integer(substring(intento, nchar(pre) + 1L)),
          !!salida := dplyr::if_else(
            trimws(dplyr::coalesce(.data[[salida]], "")) == "",
            NA_character_, trimws(.data[[salida]]))
        )
      largo <- dplyr::left_join(largo, ancho, by = c(id, "intento"))
    }
  }

  if (nrow(largo) == 0) {
    warning(
      "Las columnas de intentos (", cols[1], "...) existen pero vienen ",
      "vacías: la app aún no registra el detalle por intento en esta ola.",
      call. = FALSE
    )
    return(largo)
  }

  if (!is.null(codigos)) {
    conocidos <- largo$resultado %in% names(codigos)
    if (any(!conocidos)) {
      warning(
        "Código(s) de intento fuera del catálogo (quedan crudos): ",
        paste(unique(largo$resultado[!conocidos]), collapse = ", "),
        call. = FALSE
      )
    }
    largo$resultado[conocidos] <- unname(codigos[largo$resultado[conocidos]])
  }

  largo
}

#' Derivar el registro de contactos por sección (insumo de la sobremuestra)
#'
#' Agrega los intentos de entrevista a la tabla por sección que consume
#' `muestreaR::planear_siguiente_ola()`: `seccion`, `contactos` (todos
#' los toques de puerta registrados), `efectivas` (renglones levantados)
#' y el desglose por resultado (`intentos_no_abrio`, `intentos_rechazo`,
#' ...). Con ella la sobremuestra de la ola siguiente se dimensiona por
#' la tasa de respuesta REAL de cada sección.
#'
#' Dos fuentes, en orden de preferencia:
#' \describe{
#'   \item{detalle por intento}{columnas `INT_1..INT_15` / `INT1..INT15`
#'     (vía [pivotar_intentos()]): contactos y desglose completos.}
#'   \item{respaldo `INT`}{cuando el detalle no existe o viene vacío
#'     (olas previas al acuerdo, p. ej. Chihuahua sep-2025 y feb-2026):
#'     `INT` es el número del intento en que se logró la entrevista, así
#'     que `contactos = sum(INT)` con `INT` faltante contado como 1. Se
#'     avisa la limitación: sin tipos de fallo y sin las viviendas donde
#'     nunca se logró entrevista.}
#' }
#'
#' @inheritParams pivotar_intentos
#' @param col_intento_efectivo Columna de respaldo con el número del
#'   intento efectivo (default `"INT"`).
#'
#' @return `tibble` con una fila por sección: `seccion` (caracter),
#'   `contactos`, `efectivas` y, con detalle, una columna
#'   `intentos_<resultado>` por cada resultado observado (solo intentos
#'   registrados; puede sumar menos que `contactos`). Atributo
#'   `"fuente"`: `"detalle_intentos"` o `"intento_efectivo"`.
#'
#'   Garantías del contrato: `contactos >= efectivas` siempre (cada
#'   renglón levantado cuenta al menos su propio contacto, aunque el
#'   encuestador no haya registrado intentos), ninguna sección del
#'   snapshot desaparece, y los renglones sin sección se excluyen con
#'   aviso.
#' @export
derivar_registro_contactos <- function(bd, id = "SbjNum",
                                       seccion = "SECCION",
                                       prefijo = NULL, max_intentos = 15,
                                       codigos = NULL,
                                       col_intento_efectivo = "INT") {
  if (!seccion %in% names(bd)) {
    stop("No existe la columna `", seccion, "` en el snapshot.",
         call. = FALSE)
  }

  # renglones sin sección: fila fantasma que nunca empata con el plan y
  # que planear_siguiente_ola no valida — fuera, con aviso
  sin_seccion <- is.na(bd[[seccion]])
  if (any(sin_seccion)) {
    warning(sum(sin_seccion), " renglón(es) sin sección quedan fuera del ",
            "registro de contactos.", call. = FALSE)
    bd <- bd[!sin_seccion, , drop = FALSE]
  }

  cols <- .detectar_columnas_intentos(bd, prefijo, max_intentos)$cols
  largo <- NULL
  if (length(cols) > 0) {
    # se silencia SOLO el aviso de "columnas vacías" (aquí hay respaldo);
    # los demás (códigos fuera de catálogo) deben llegar al usuario
    largo <- withCallingHandlers(
      pivotar_intentos(bd, id = id, seccion = seccion, prefijo = prefijo,
                       max_intentos = max_intentos, codigos = codigos),
      warning = function(w) {
        if (grepl("vac", conditionMessage(w))) {
          invokeRestart("muffleWarning")
        }
      }
    )
  }

  if (!is.null(largo) && nrow(largo) > 0) {
    # ---- fuente completa: el detalle por intento ----
    # contactos POR RENGLÓN con piso 1: un renglón levantado implica al
    # menos su propio contacto aunque el encuestador no haya registrado
    # intentos (adopción gradual). Así el invariante del contrato con
    # planear_siguiente_ola (contactos >= efectivas) se cumple siempre y
    # ninguna sección desaparece por venir sin detalle.
    conteo_renglon <- largo |>
      dplyr::count(dplyr::across(dplyr::all_of(id)), name = ".n_int")
    registro <- bd |>
      dplyr::select(dplyr::all_of(c(id, seccion))) |>
      dplyr::left_join(conteo_renglon, by = id) |>
      dplyr::mutate(
        seccion = as.character(.data[[seccion]]),
        .n_int = pmax(dplyr::coalesce(.n_int, 0L), 1L)
      ) |>
      dplyr::group_by(seccion) |>
      dplyr::summarise(
        contactos = sum(.n_int),
        efectivas = dplyr::n(),
        .groups = "drop"
      )

    # desglose por resultado (solo intentos registrados): normalizar ANTES
    # de contar, para que etiquetas equivalentes ("No abrió" / "no abrio")
    # sumen en una sola columna en vez de duplicar llaves en pivot_wider
    desglose <- largo |>
      dplyr::mutate(
        seccion = as.character(.data[[seccion]]),
        resultado = paste0("intentos_", .normalizar_resultado(resultado))
      ) |>
      dplyr::count(seccion, resultado) |>
      tidyr::pivot_wider(names_from = resultado, values_from = n,
                         values_fill = 0L)

    registro <- registro |>
      dplyr::left_join(desglose, by = "seccion") |>
      dplyr::mutate(dplyr::across(dplyr::starts_with("intentos_"),
                                  ~dplyr::coalesce(.x, 0L)))
    attr(registro, "fuente") <- "detalle_intentos"
    return(registro)
  }

  # ---- respaldo: la columna INT (número del intento efectivo) ----
  if (!col_intento_efectivo %in% names(bd)) {
    stop(
      "Sin detalle de intentos (INT_1..INT_", max_intentos, ") ni columna ",
      "de respaldo `", col_intento_efectivo, "`: no se puede derivar el ",
      "registro de contactos.",
      call. = FALSE
    )
  }
  warning(
    "Sin detalle por intento en esta ola: contactos derivados de `",
    col_intento_efectivo, "` (número del intento efectivo). Limitación: ",
    "no distingue tipos de fallo (no abrió / rechazo) ni cuenta las ",
    "viviendas donde nunca se logró entrevista.",
    call. = FALSE
  )
  registro <- bd |>
    dplyr::mutate(
      seccion = as.character(.data[[seccion]]),
      # tolera INT como texto (exports crudos); lo no numérico o faltante
      # cuenta como 1: la entrevista existió, hubo al menos un intento
      .int = suppressWarnings(
        as.integer(as.character(.data[[col_intento_efectivo]]))
      ),
      .int = pmax(dplyr::coalesce(.int, 1L), 1L)
    ) |>
    dplyr::group_by(seccion) |>
    dplyr::summarise(
      contactos = sum(.int),
      efectivas = dplyr::n(),
      .groups = "drop"
    )
  attr(registro, "fuente") <- "intento_efectivo"
  registro
}
