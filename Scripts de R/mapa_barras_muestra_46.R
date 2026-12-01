# Página interactiva (HTML) de la muestra de 46 municipios de Master.do (sección 13):
#   37 ciudades intermedias de la muestra original (sección 4.1) + 9 capitales departamentales continentales
#   fuera de ella (Quibdó, Arauca, Yopal, Mocoa, Leticia, Inírida, San José del Guaviare, Mitú y Puerto Carreño).
# Combinación simplificada del mapa "Comparativo de muestras" (mapa_interactivo_categorias.R) y de los gráficos
# de barras (grafico_barras_d2_d3.R y grafico_barras_poblacion.R): un menú flotante alterna entre "Mapa"
# (por defecto) y "Barras/Tabla" (población 2013 de los 46, con punto de corte en 150.000 habitantes).
# Capas: muestra de 46 (siempre visible), capitales departamentales (las 31 continentales, todas en la muestra)
# y las 2 intermedias excluidas por ser PNIS alta probabilidad (Tumaco y Uribia; solo en el mapa).
# Colombia continental: sin el Archipiélago de San Andrés, Providencia y Santa Catalina (como Master.do, 13).
# Genera un solo archivo HTML autocontenido a partir de plantilla_muestra_46.html.
library(sf)
library(haven)
library(readxl)
library(jsonlite)
library(geojsonsf)

raiz      <- "/Users/samuelquevedo/Mi unidad (samuelalgo16@hotmail.com)/Andes/Investigación/CESED/Luces_Nocturnas_Coca_y_Cannabis"
fuentes   <- file.path(raiz, "Análisis geográfico y mapas/Shapefiles y fuentes")
scripts   <- file.path(raiz, "Análisis geográfico y mapas/Scripts de R")
salida    <- file.path(raiz, "Análisis geográfico y mapas/objetos html/mapa_barras_muestra_46.html")

shp_mpios <- file.path(fuentes, "MGN_2021_COLOMBIA/ADMINISTRATIVO/MGN_MPIO_POLITICO.shp")
shp_dptos <- file.path(fuentes, "MGN_2021_COLOMBIA/ADMINISTRATIVO/MGN_DPTO_POLITICO.shp")
dta_46    <- file.path(raiz, "STATA/data/auxiliary/mpios_muestra_capitales.dta")
dta_eucl  <- file.path(raiz, "STATA/data/auxiliary/tratados_distancia_euclidiana.dta")
xlsx_eucl <- file.path(raiz, "STATA/data/raw/distancias_euclidianas_ciudades_intermedias.xlsx")
dta_cede  <- file.path(raiz, "STATA/data/raw/panel_cede.dta")
plantilla <- file.path(scripts, "plantilla_muestra_46.html")
leaflet   <- system.file("htmlwidgets/lib/leaflet", package = "leaflet")

# Tolerancia de simplificación de fronteras (metros, EPSG:9377): municipios y departamentos
tolerancia      <- 100
tolerancia_dpto <- 300

cod5 <- function(x) sprintf("%05d", as.integer(x))

# ---- 0. Insumos ----

mpios <- st_transform(st_read(shp_mpios, quiet = TRUE), 9377)
dptos <- st_transform(st_read(shp_dptos, quiet = TRUE), 9377)
stopifnot(nrow(mpios) == 1121, !anyDuplicated(mpios$MPIO_CDPMP))

# Colombia continental: sin el Archipiélago de San Andrés, Providencia y Santa Catalina (dpto. 88)
stopifnot(setequal(mpios$MPIO_CDPMP[mpios$DPTO_CCDGO == "88"], c("88001", "88564")))
mpios <- mpios[mpios$DPTO_CCDGO != "88", ]
dptos <- dptos[dptos$DPTO_CCDGO != "88", ]
stopifnot(nrow(mpios) == 1119, nrow(dptos) == 32)

# Muestra de 46 (Master.do, sección 13)
m46 <- read_dta(dta_46)
m46$cod <- cod5(m46$mpio_cdpmp)
stopifnot(nrow(m46) == 46, !anyDuplicated(m46$cod), all(m46$cod %in% mpios$MPIO_CDPMP),
          !anyNA(m46$pobl_tot_2013))

# Muestra original (37) y universo de 39 intermedias: las 2 restantes son las excluidas en 4.1
muestra_37 <- cod5(read_dta(dta_eucl)$mpio_cdpmp)
universo   <- cod5(read_excel(xlsx_eucl)$codmpio)
excluidas  <- setdiff(universo, muestra_37)
stopifnot(length(muestra_37) == 37, all(muestra_37 %in% m46$cod),
          setequal(excluidas, c("44847", "52835")), !any(excluidas %in% m46$cod))

# Capitales departamentales continentales: código xx001, excepto Agua de Dios (25001), pues la capital de
# Cundinamarca es Bogotá (11001); como en Master.do, secciones 12.1 y 13. Las 31 están en la muestra de 46.
capitales <- mpios$MPIO_CDPMP[substr(mpios$MPIO_CDPMP, 3, 5) == "001" & mpios$MPIO_CDPMP != "25001"]
stopifnot(length(capitales) == 31, all(capitales %in% m46$cod),
          setequal(m46$cod, union(muestra_37, capitales)))

# Población 2013 (panel CEDE): la de los 46 debe coincidir con la de Master.do; se usa también para las excluidas
cede <- read_dta(dta_cede, col_select = c("codmpio", "ano", "pobl_tot"))
cede <- cede[cede$ano == 2013, ]
pobl_2013 <- setNames(as.integer(cede$pobl_tot), cod5(cede$codmpio))
stopifnot(identical(unname(pobl_2013[m46$cod]), as.integer(m46$pobl_tot_2013)),
          !anyNA(pobl_2013[excluidas]))

# ---- 1. Simplificación topológica de fronteras (como en mapa_interactivo_categorias.R) ----

bordes <- st_line_merge(st_union(st_boundary(st_geometry(mpios))))
bordes <- st_simplify(bordes, preserveTopology = TRUE, dTolerance = tolerancia)

caras <- st_sf(geometry = st_cast(st_collection_extract(st_polygonize(bordes), "POLYGON"), "POLYGON"))
caras$MPIO_CDPMP <- mpios$MPIO_CDPMP[st_nearest_feature(st_point_on_surface(caras), mpios)]

# Municipios coloreados (46 + 2 excluidas): polígono reconstruido a partir de las caras simplificadas
cods <- sort(c(m46$cod, excluidas))
stopifnot(all(cods %in% caras$MPIO_CDPMP))
geom <- do.call(c, lapply(split(st_geometry(caras), caras$MPIO_CDPMP)[cods], st_union))
p <- st_sf(MPIO_CDPMP = cods, geometry = geom)

# El área simplificada debe ser casi igual a la original (holgura absoluta para municipios pequeños)
i <- match(cods, mpios$MPIO_CDPMP)
original <- as.numeric(st_area(mpios[i, ]))
dif <- abs(as.numeric(st_area(p)) - original)
stopifnot(all(dif / original < 0.03 | dif < 2e6))

# Fronteras departamentales (solo trazo, sin interacción)
bordes_dpto <- st_simplify(st_line_merge(st_union(st_boundary(st_geometry(dptos)))),
                           preserveTopology = TRUE, dTolerance = tolerancia_dpto)

# ---- 2. Atributos de cada municipio ----

p$cod  <- p$MPIO_CDPMP
p$mpio <- mpios$MPIO_CNMBR[i]
p$dpto <- mpios$DPTO_CNMBR[i]
p$pob  <- unname(pobl_2013[cods])
# Categorías como 0/1: muestra original (37), capital departamental e intermedia excluida
p$m37  <- as.integer(cods %in% muestra_37)
p$cap  <- as.integer(cods %in% capitales)
p$exc  <- as.integer(cods %in% excluidas)

conteos <- c(m46 = sum(p$exc == 0), m37 = sum(p$m37), cap = sum(p$cap), exc = sum(p$exc),
             m37_cap = sum(p$m37 & p$cap), mayor_150k = sum(p$exc == 0 & p$pob > 150000))
stopifnot(identical(unname(conteos[1:5]), c(46L, 37L, 31L, 2L, 22L)))

message("Municipios: ", nrow(p), " | ", paste(names(conteos), conteos, sep = " = ", collapse = ", "),
        " | Vértices de fronteras: ", nrow(st_coordinates(bordes)))

a_geojson <- function(x) sf_geojson(st_transform(x[, setdiff(names(x), "MPIO_CDPMP")], 4326), digits = 4)

datos <- paste0(
  '{"fondo":',  a_geojson(st_sf(geometry = bordes)),
  ',"dptos":',  a_geojson(st_sf(geometry = bordes_dpto)),
  ',"mpios":',  a_geojson(p),
  '}'
)

# ---- 3. HTML autocontenido ----

leer <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")

# Reemplazo literal (sin expresiones regulares: el código de Leaflet contiene barras invertidas)
insertar <- function(txt, marca, contenido) {
  i <- regexpr(marca, txt, fixed = TRUE)
  stopifnot(i > 0)
  paste0(substr(txt, 1, i - 1), contenido, substr(txt, i + nchar(marca), nchar(txt)))
}

html <- leer(plantilla)
html <- insertar(html, "/*__LEAFLET_CSS__*/", leer(file.path(leaflet, "leaflet.css")))
html <- insertar(html, "/*__LEAFLET_JS__*/",  leer(file.path(leaflet, "leaflet.js")))
html <- insertar(html, "/*__TOLERANCIA__*/",  tolerancia)
html <- insertar(html, "/*__DATOS__*/",       datos)

dir.create(dirname(salida), showWarnings = FALSE)
writeLines(enc2utf8(html), salida, useBytes = TRUE)
message(basename(salida), ": ", round(file.size(salida) / 1e6, 1), " MB")
