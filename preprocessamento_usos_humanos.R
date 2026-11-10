# ==============================================================================
# PIPELINE DE PREPARAÇÃO DE DADOS ESPACIAIS PARA MCDA (BACIA DE PELOTAS)
# ==============================================================================

library(DBI)
library(RPostgres)
library(sf)
library(dplyr)
library(terra)
library(rpostgis)

# ------------------------------------------------------------------------------
# CONFIGURAÇÕES INICIAIS E DIRETÓRIOS
# ------------------------------------------------------------------------------
pasta_input  <- "input_data"
pasta_output <- "output_data"
if (!dir.exists(pasta_input))  dir.create(pasta_input)
if (!dir.exists(pasta_output)) dir.create(pasta_output)

# CRS Albers Equal Area Conic (Métrico, preserva área para cálculos precisos)
crs_albers <- "+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +x_0=500000 +y_0=10000000 +ellps=GRS80 +units=m +no_defs"

con <- dbConnect(
  RPostgres::Postgres(),
  dbname = "pem", host = "200.132.11.22", port = 1305,
  user = "pem_user", password = "Pem_2026"
)

# Funções Auxiliares de Normalização (Min-Max)
rescale_raster <- function(r) {
  r_min <- global(r, "min", na.rm = TRUE)[1, 1]
  r_max <- global(r, "max", na.rm = TRUE)[1, 1]
  if (is.na(r_min) || is.na(r_max) || r_min == r_max) return(r * 0)
  return((r - r_min) / (r_max - r_min))
}

rescale_distance_aptitude <- function(r) {
  r_norm <- rescale_raster(r)
  return(1 - r_norm) # Inverte: 1 = Perto/Alta Aptidão, 0 = Longe
}

# ------------------------------------------------------------------------------
# MÁSCARA MODELO DA ÁREA DE ESTUDO
# ------------------------------------------------------------------------------
bacias <- st_read(con, query = "SELECT * FROM public.bacias_sedimentares;", quiet = TRUE)
area_estudo <- bacias %>% filter(name == 'Pelotas') %>% st_transform(crs_albers) %>% st_buffer(10000)

mask_base <- rast(crs = crs_albers, ext = ext(area_estudo), res = c(1000, 1000))
mask <- mask(rasterize(x = area_estudo, y = mask_base, field = 1), area_estudo)
writeRaster(mask, file.path(pasta_input, "Mask_Bacia_Pelotas_1km.tif"), overwrite = TRUE)

# ==============================================================================
# PROCESSAMENTO DOS CRITÉRIOS (REGRAS BOOLEANAS E CONTÍNUAS)
# ==============================================================================

# --- A. VARIÁVEIS BOOLEANAS (0 = Ausência, 1 = Existência/Restrição) ---
cat("\nProcessando Booleanos...\n")
pet <- st_read(con, query = "SELECT * FROM usos_humanos.petroleo_blocos_concessao;", quiet = TRUE) %>% st_transform(crs_albers)
pet_bool <- mask(rasterize(x = pet, y = mask, field = 1, background = 0), area_estudo)

tur_infra <- st_read(con, query = "SELECT * FROM usos_humanos.turismo_infra_sul;", quiet = TRUE) %>% st_transform(crs_albers)
tur_infra_bool <- mask(rasterize(x = tur_infra, y = mask, field = 1, background = 0), area_estudo)

tur_esp <- st_read(con, query = "SELECT * FROM usos_humanos.turismo_esportes_nauticos;", quiet = TRUE) %>% st_transform(crs_albers)
tur_esp_bool <- mask(rasterize(x = tur_esp, y = mask, field = 1, background = 0), area_estudo)

# NOVA VARIÁVEL: UCs
ucs <- st_read(con, query = "SELECT * FROM conservacao.conservacao_ucs;", quiet = TRUE) %>% st_transform(crs_albers) # <- AJUSTE O NOME DA TABELA AQUI
ucs_bool <- mask(rasterize(x = ucs, y = mask, field = 1, background = 0), area_estudo)

# --- B. VARIÁVEIS DE DISTÂNCIA (Invertidas: 1 = Perto, 0 = Longe) ---
cat("\nProcessando Distâncias...\n")
port <- st_read(con, query = "SELECT * FROM usos_humanos.portos;", quiet = TRUE) %>% st_transform(crs_albers)
port_dist <- mask(distance(rasterize(x = port, y = rast(mask), field = 1)), area_estudo)
port_aptitude <- rescale_distance_aptitude(port_dist)

lc <- st_read(con, query = "SELECT * FROM public.linha_costa_sul;", quiet = TRUE) %>% st_transform(crs_albers)
lc_dist <- mask(distance(rasterize(x = lc, y = rast(mask), field = 1)), area_estudo)
lc_aptitude <- rescale_distance_aptitude(lc_dist)

# --- C. VARIÁVEIS CONTÍNUAS (Raster PostGIS -> 0 a 1) ---
cat("\nProcessando Rasters (Intensidade/Físico)...\n")

# Função auxiliar para automatizar a extração e correção de rasters do PostGIS
process_pg_raster <- function(schema, table_name, mask_molde, poli_corte, db_con) {
  r_pg <- rast(pgGetRast(conn = db_con, name = c(schema, table_name)))
  srid_query <- dbGetQuery(db_con, sprintf("SELECT srid FROM raster_columns WHERE r_table_schema = '%s' AND r_table_name = '%s';", schema, table_name))
  crs(r_pg) <- ifelse(nrow(srid_query) > 0 && !is.na(srid_query$srid[1]) && srid_query$srid[1] != 0, paste0("EPSG:", srid_query$srid[1]), "EPSG:4674")
  
  r_proj <- project(x = r_pg, y = mask_molde, method = "bilinear")
  if (!hasValues(r_proj) || all(is.na(minmax(r_proj)))) {
    r_proj <- rast(mask_molde); r_proj[] <- 0
  } else {
    r_proj[is.na(r_proj)] <- 0
  }
  return(rescale_raster(mask(r_proj, poli_corte)))
}

naveg_int <- process_pg_raster("usos_humanos", "navegacao_densidade", mask, area_estudo, con)
pesca_int <- process_pg_raster("usos_humanos", "pesca_all", mask, area_estudo, con)
# ==============================================================================
# EXPORTAÇÃO E VISUALIZAÇÃO COM PALETA VIRIDIS
# ==============================================================================
cat("\n--- Agrupando, Plotando e Salvando Rasters Finais ---\n")

stack_completo <- c(
  pet_bool, tur_infra_bool, tur_esp_bool, ucs_bool, # Booleanos
  port_aptitude, lc_aptitude,                       # Distâncias
  naveg_int, pesca_int, densidade_usos_int,         # Usos
  vento_10m_int, tipo_fundo_int, metas_aps_int      # Físico/Conservação
)

names(stack_completo) <- c(
  "Restricao_Petroleo", "Restricao_Turismo_Infra", "Restricao_Esportes_Nauticos", "Restricao_UCs",
  "Distancia_Portos", "Distancia_Costa",
  "Intensidade_Navegacao", "Intensidade_Pesca", "Densidade_Usos",
  "Vento_10m", "Tipo_Fundo", "Metas_APs"
)

# Paleta exata da sua imagem (Roxo ao Amarelo)
paleta_viridis <- hcl.colors(100, palette = "viridis")

for (nome in names(stack_completo)) {
  plot(stack_completo[[nome]], main = nome, col = paleta_viridis, axes = TRUE, legend = TRUE, mar = c(3, 3, 2, 5))
  Sys.sleep(0.5) 
}

writeRaster(stack_completo, file.path(pasta_output, "Todas_Variaveis_Empilhadas_MCDA_1km.tif"), overwrite = TRUE)

for (nome in names(stack_completo)) {
  writeRaster(stack_completo[[nome]], file.path(pasta_output, paste0(nome, "_1km.tif")), overwrite = TRUE)
}

dbDisconnect(con)
cat("\n✅ Pipeline MCDA executado com sucesso! Arquivos salvos em output_data/.\n")
