# Funciones de carga, limpieza y codificación del catastro de asociatividad FACSO.
# Las usa informe.qmd; todas las cifras del informe salen de aquí.

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
})

# ---------------------------------------------------------------------------
# Utilidades
# ---------------------------------------------------------------------------

# Normaliza un nombre de iniciativa para poder cruzar encuesta y registro:
# minúsculas, sin tildes, sin puntuación y sin prefijos ("Núcleo", "Programa de"...).
normalizar_nombre <- function(x) {
  x |>
    str_to_lower() |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_replace_all("[^a-z0-9+ ]", " ") |>
    str_squish() |>
    str_remove("^(nucleo|programa)( de)? ") |>
    str_remove("^i\\+d ") |>
    str_sub(1, 30)
}

# Extrae el primer número de un texto libre ("50 aprox", "Tres por año", "ninguno").
a_numero <- function(x) {
  palabras <- c(ninguno = 0, ninguna = 0, cero = 0, uno = 1, una = 1, dos = 2,
                tres = 3, cuatro = 4, cinco = 5, seis = 6, siete = 7, ocho = 8,
                nueve = 9, diez = 10)
  x_min <- str_to_lower(x)
  num <- suppressWarnings(as.numeric(str_extract(x_min, "\\d+(\\.\\d+)?")))
  pal <- str_extract(x_min, paste0("\\b(", paste(names(palabras), collapse = "|"), ")\\b"))
  ifelse(is.na(num), unname(palabras[pal]), num)
}

# Año: algunos vienen como "20222024" (dos años pegados); se toma el primero.
a_anio <- function(x) {
  n <- suppressWarnings(as.numeric(x))
  n <- ifelse(!is.na(n) & n > 2100, as.numeric(str_sub(format(n, scientific = FALSE), 1, 4)), n)
  ifelse(!is.na(n) & n >= 1950 & n <= 2100, n, NA_real_)
}

# Texto entre corchetes del encabezado de Google Forms: "Pregunta [Opción]" -> "Opción".
opcion_encabezado <- function(x) str_match(x, "\\[(.*)\\]$")[, 2]

escala_importancia <- c("Nada importante", "Poco importante", "Moderadamente importante",
                        "Importante", "Muy importante")

# ---------------------------------------------------------------------------
# Carga
# ---------------------------------------------------------------------------

# Lee la hoja de respuestas. Las columnas se ubican por posición (orden del
# formulario) y los datos de contacto se descartan al cargar.
leer_respuestas <- function(ruta) {
  crudo <- read_excel(ruta, sheet = 1, col_types = "text")
  encabezados <- names(crudo)

  idx_actividades <- 8:21   # H..U
  idx_apoyos      <- 41:49  # AO..AW

  base <- crudo |>
    transmute(
      fecha          = as.Date(suppressWarnings(as.numeric(.data[[encabezados[1]]])),
                               origin = "1899-12-30"),  # fecha serial de Excel
      nombre_lista   = .data[[encabezados[2]]],
      nombre_otro    = .data[[encabezados[3]]],
      depto          = .data[[encabezados[4]]],
      anio_creacion  = a_anio(.data[[encabezados[5]]]),
      activa         = .data[[encabezados[7]]],
      recursos       = .data[[encabezados[22]]],
      coord_desde    = a_anio(.data[[encabezados[25]]]),
      n_academicos   = a_numero(.data[[encabezados[26]]]),
      deptos_integr  = .data[[encabezados[27]]],
      otras_fac      = .data[[encabezados[28]]],
      univ_nac       = .data[[encabezados[29]]],
      univ_ext       = .data[[encabezados[30]]],
      pregrado       = .data[[encabezados[31]]],
      n_pregrado     = a_numero(.data[[encabezados[32]]]),
      postgrado      = .data[[encabezados[33]]],
      n_postgrado    = a_numero(.data[[encabezados[34]]]),
      integracion    = .data[[encabezados[35]]],
      actores_ext    = .data[[encabezados[36]]],
      otro_apoyo     = .data[[encabezados[50]]]
    ) |>
    bind_cols(
      crudo[, idx_actividades] |> setNames(paste0("act_", seq_along(idx_actividades))),
      crudo[, idx_apoyos]     |> setNames(paste0("apo_", seq_along(idx_apoyos)))
    ) |>
    filter(!is.na(nombre_lista) | !is.na(nombre_otro)) |>
    mutate(
      nombre = if_else(is.na(nombre_lista) | str_detect(nombre_lista, "^Otra"),
                       str_squish(nombre_otro), str_squish(nombre_lista)),
      id = row_number(),
      .before = 1
    ) |>
    select(-nombre_lista, -nombre_otro)

  # Diccionarios de actividades y apoyos, tomados de los encabezados.
  dic_act <- tibble(
    var = paste0("act_", seq_along(idx_actividades)),
    actividad = opcion_encabezado(encabezados[idx_actividades]),
    ambito = case_when(
      str_detect(encabezados[idx_actividades], "investigación durante") ~ "Investigación",
      str_detect(encabezados[idx_actividades], "docencia") ~ "Docencia",
      TRUE ~ "Extensión"
    )
  )
  dic_apo <- tibble(
    var = paste0("apo_", seq_along(idx_apoyos)),
    apoyo = opcion_encabezado(encabezados[idx_apoyos]) |>
      str_replace("particiapción", "participación")
  )

  list(base = base, dic_act = dic_act, dic_apo = dic_apo)
}

# Lee la hoja de seguimiento (registro de iniciativas).
leer_registro <- function(ruta) {
  read_excel(ruta, sheet = 2, col_types = "text") |>
    rename(unidad = 1, nombre = 2, participo_reunion = 5, contesto_segun_hoja = 6) |>
    filter(!is.na(nombre)) |>
    transmute(unidad, nombre = str_squish(nombre),
              participo_reunion = toupper(participo_reunion) %in% c("1", "TRUE"),
              contesto_segun_hoja = toupper(contesto_segun_hoja) %in% c("1", "TRUE"))
}

# ---------------------------------------------------------------------------
# Tablas derivadas
# ---------------------------------------------------------------------------

# Cruza registro y respuestas por nombre normalizado.
cruzar_registro <- function(registro, base) {
  claves <- base |> transmute(id, depto_encuesta = depto, clave = normalizar_nombre(nombre))
  registro |>
    mutate(clave = normalizar_nombre(nombre)) |>
    left_join(claves, by = "clave") |>
    mutate(respondio = !is.na(id))
}

# Actividades en formato largo (una fila por iniciativa y actividad).
actividades_largo <- function(base, dic_act) {
  base |>
    select(id, nombre, depto, starts_with("act_")) |>
    pivot_longer(starts_with("act_"), names_to = "var", values_to = "resp") |>
    left_join(dic_act, by = "var") |>
    mutate(si = resp == "Sí")
}

# Apoyos en formato largo, solo respuestas válidas.
apoyos_largo <- function(base, dic_apo) {
  base |>
    select(id, starts_with("apo_")) |>
    pivot_longer(starts_with("apo_"), names_to = "var", values_to = "nivel") |>
    filter(!is.na(nivel)) |>
    left_join(dic_apo, by = "var") |>
    mutate(puntaje = match(nivel, escala_importancia),
           nivel = factor(nivel, levels = escala_importancia))
}

# Red de departamentos: cuántas iniciativas comparten cada par de departamentos FACSO.
# Devuelve nodos (iniciativas con integrantes de cada depto.) y aristas (todos los pares,
# incluidos los que no comparten ninguna iniciativa, con n = 0).
red_departamentos <- function(base) {
  integr <- separar_lista(base, "deptos_integr") |> distinct(id, valor)
  nodos <- integr |> count(depto = valor, name = "iniciativas") |>
    left_join(integr |> group_by(id) |> filter(n() == 1) |> ungroup() |>
                count(depto = valor, name = "solo_depto"), by = "depto") |>
    mutate(solo_depto = coalesce(solo_depto, 0L)) |>
    arrange(desc(iniciativas), depto)
  pares <- integr |> group_by(id) |> filter(n() > 1) |>
    summarise(par = list(as.data.frame(t(combn(sort(valor), 2)))), .groups = "drop") |>
    unnest(par) |> count(desde = V1, hasta = V2, name = "n")
  todos <- as.data.frame(t(combn(sort(nodos$depto), 2))) |>
    rename(desde = V1, hasta = V2) |>
    left_join(pares, by = c("desde", "hasta")) |>
    mutate(n = coalesce(n, 0L))
  list(nodos = nodos, aristas = todos)
}

# Etiquetas cortas para gráficos (si el formulario cambia, se usa el texto original).
etiqueta_actividad <- function(x) {
  case_when(
    str_detect(x, "^Investigación financiada por fondos externos") ~ "Investigación con fondos externos",
    str_detect(x, "^Investigación financiada por fondos de la Facultad") ~ "Investigación con fondos de la Facultad",
    str_detect(x, "^Investigación no financiada") ~ "Investigación sin financiamiento",
    str_detect(x, "^Investigación encargada") ~ "Investigación encargada",
    str_detect(x, "^Postulación a fondos de investigación externos") ~ "Postulación a fondos externos",
    str_detect(x, "^Postulación a fondos de investigación de la Facultad") ~ "Postulación a fondos de la Facultad",
    str_detect(x, "^Publicaciones conjuntas") ~ "Publicaciones conjuntas",
    str_detect(x, "^Cursos de diplomado") ~ "Diplomados o educación continua",
    str_detect(x, "^Inclusión de Estudiantes ITEP") ~ "Inclusión de estudiantes ITEP",
    str_detect(x, "^Organización de Congresos") ~ "Congresos, seminarios, coloquios",
    str_detect(x, "^Trabajo con organizaciones") ~ "Trabajo con org. territoriales o sociales",
    str_detect(x, "instituciones privadas") ~ "Convenios con instituciones privadas",
    str_detect(x, "instituciones públicas") ~ "Convenios con instituciones públicas",
    TRUE ~ x
  )
}

etiqueta_apoyo <- function(x) {
  case_when(
    str_detect(x, "horas de participación") ~ "Horas reconocidas en la carga académica",
    str_detect(x, "integrantes de otros") ~ "Reconocer integrantes de otras unidades",
    str_detect(x, "formulación de proyectos") ~ "Apoyo para formular proyectos",
    str_detect(x, "vincularse con socios") ~ "Vinculación con socios externos",
    str_detect(x, "presupuesto interdepartamental") ~ "Gestión de presupuesto interdepartamental",
    str_detect(x, "^Sitio web en el ecosistema") ~ "Sitio web en el ecosistema FACSO",
    str_detect(x, "^Rediseño de logo") ~ "Rediseño de logo y sitio web",
    str_detect(x, "^Cobertura") ~ "Cobertura y apoyo comunicacional",
    str_detect(x, "^Talleres") ~ "Talleres de formación y actualización",
    TRUE ~ x
  )
}

# Lista separada por comas -> formato largo.
separar_lista <- function(base, col) {
  base |>
    select(id, valor = all_of(col)) |>
    filter(!is.na(valor)) |>
    separate_longer_delim(valor, delim = regex(",\\s*")) |>
    mutate(valor = str_squish(valor)) |>
    filter(valor != "")
}

# ---------------------------------------------------------------------------
# Codificación de respuestas abiertas ("¿Qué otro apoyo necesita?")
# Diccionario editable: una respuesta puede caer en más de un tema.
# ---------------------------------------------------------------------------

temas_abiertas <- tribble(
  ~tema,                                          ~patron,
  "Fondo basal u operativo",                      "financ|finanac|fondo|recursos|presupuesto",
  "Reglas claras y estandarización",              "estandariz|claridad|planificaci|informe anual|administrativ|pol[ií]tica",
  "Apoyo a revistas y publicaciones",             "revista|libro",
  "Postulación a licitaciones y proyectos",       "licitaci|postulaci",
  "Reconocimiento de modelos diversos de núcleo", "modelo de nucleo|diverso",
  "Colaboradores externos y sitio web",           "regiones|fuera del pa[ií]s|sitio web",
  "Herramientas (software, IA)",                  "software|licencia|\\bIA\\b"
)

codificar_abiertas <- function(base, temas = temas_abiertas) {
  resp <- base |> filter(!is.na(otro_apoyo), str_length(str_squish(otro_apoyo)) > 3) |>
    select(id, otro_apoyo)
  temas |>
    mutate(ids = map(patron, \(p) resp$id[str_detect(str_to_lower(resp$otro_apoyo), regex(p, ignore_case = TRUE))]),
           n = lengths(ids)) |>
    select(tema, n, ids)
}
