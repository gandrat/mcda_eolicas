# ==============================================================================
# GERAÇÃO E EXPORTAÇÃO DA FIGURA FINAL COM MÁXIMA NITIDEZ (MCDA)
# ==============================================================================

# 1. CARREGAMENTO E CONFIGURAÇÕES INICIAIS
# ------------------------------------------------------------------------------
cat("\n--- A verificar pacotes necessários ---\n")
pacotes <- c("sf", "terra", "dplyr", "DBI", "RPostgres", "rpostgis", "rnaturalearth", "rnaturalearthdata")
pacotes_faltando <- pacotes[!(pacotes %in% installed.packages()[,"Package"])]
if(length(pacotes_faltando) > 0) install.packages(pacotes_faltando, dependencies = TRUE)
invisible(lapply(pacotes, library, character.only = TRUE))

pasta_output <- "output_data"
if (!dir.exists(pasta_output)) dir.create(pasta_output)

con <- dbConnect(
  RPostgres::Postgres(),
  dbname = "pem", host = "200.132.11.22", port = 1305,
  user = "pem_user", password = "Pem_2026"
)

crs_albers <- "+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +x_0=500000 +y_0=10000000 +ellps=GRS80 +units=m +no_defs"

# Função de reescalonamento robusta
rescale_raster <- function(r) {
  if (!hasValues(r)) { r_vazio <- rast(r); r_vazio[] <- 0; return(r_vazio) }
  mm <- minmax(r, compute = TRUE)
  if (all(is.na(mm))) { r_vazio <- rast(r); r_vazio[] <- 0; return(r_vazio) }
  r_min <- mm[1, 1]; r_max <- mm[2, 1]
  if (is.na(r_min) || r_min == r_max) { r_vazio <- rast(r); r_vazio[] <- 0; return(r_vazio) }
  return((r - r_min) / (r_max - r_min))
}

# 2. MÁSCARA E CONTINENTE
# ------------------------------------------------------------------------------
cat("\nA preparar área de estudo e continente...\n")
bacias <- st_read(con, query = "SELECT * FROM public.bacias_sedimentares;", quiet = TRUE)
zeesb <- bacias %>% filter(name == 'Pelotas') %>% st_transform(crs_albers) %>% st_buffer(10000) 
raster_referencia <- rast(ext(zeesb), resolution = 1000, crs = crs_albers)
z <- rasterize(zeesb, raster_referencia, field = 1)

continente_sf <- ne_countries(continent = "South America", returnclass = "sf") %>% st_transform(crs_albers)
continente_vect <- vect(continente_sf) 


# 3. PROCESSAMENTO DOS USOS HUMANOS
# ------------------------------------------------------------------------------
cat("A processar Navegação...\n")
nav <- rast(pgGetRast(conn = con, name = c("usos_humanos", "navegacao_densidade")))
crs(nav) <- "EPSG:4674" 
nav <- project(nav, z, method = "bilinear")
if (!hasValues(nav) || all(is.na(minmax(nav, compute=TRUE)))) { nav <- rast(z); nav[] <- 0
} else { nav[is.na(nav)] <- 0; nav <- mask(nav, z); nav <- log10(nav + 1) }
nav <- rescale_raster(nav) 

cat("A processar Pesca...\n")
pes <- rast(pgGetRast(conn = con, name = c("usos_humanos", "pesca_all")))
crs(pes) <- "EPSG:4674"
pes <- project(pes, z, method = "bilinear")
if (!hasValues(pes) || all(is.na(minmax(pes, compute=TRUE)))) { pes <- rast(z); pes[] <- 0
} else { pes[is.na(pes)] <- 0; pes <- mask(pes, z); pes <- log10(pes + 1) }
pes <- rescale_raster(pes)

cat("A processar Petróleo...\n")
petro_sf <- st_read(con, query = "SELECT * FROM usos_humanos.petroleo_blocos_concessao;", quiet = TRUE) %>% st_transform(crs_albers)
if(nrow(petro_sf) == 0) { petro_rast <- rast(z); petro_rast[] <- 0
} else { petro_rast <- mask(rasterize(petro_sf, raster_referencia, field = 1, background = 0), z) }
petro_rast <- rescale_raster(petro_rast) 

cat("A processar Infraestrutura de Turismo...\n")
tur_infra <- st_read(con, query = "SELECT * FROM usos_humanos.turismo_infra_sul;", quiet = TRUE) %>% st_transform(crs_albers)
if(nrow(tur_infra) == 0) { tur_infra_rast <- rast(z); tur_infra_rast[] <- 0
} else {
  tur_pontos <- rasterize(tur_infra, raster_referencia, field = 1)
  if (!hasValues(tur_pontos) || all(is.na(minmax(tur_pontos, compute=TRUE)))) { tur_infra_rast <- rast(z); tur_infra_rast[] <- 0
  } else {
    tur_calor <- 1 / (distance(tur_pontos) + 15000) 
    tur_infra_rast <- rescale_raster(mask(tur_calor, z))
  }
}

cat("A processar Esportes Náuticos...\n")
esp_sf <- st_read(con, query = "SELECT * FROM usos_humanos.turismo_esportes_nauticos;", quiet = TRUE) %>% st_transform(crs_albers)
if(nrow(esp_sf) == 0) { esp_rast <- rast(z); esp_rast[] <- 0
} else { esp_rast <- mask(rasterize(esp_sf, raster_referencia, field = 1, background = 0), z) }
esp_rast <- rescale_raster(esp_rast)

cat("A processar Portos...\n")
por_sf <- st_read(con, query = "SELECT * FROM usos_humanos.portos;", quiet = TRUE) %>% st_transform(crs_albers)
if(nrow(por_sf) == 0) { por_aptidao <- rast(z); por_aptidao[] <- 0
} else {
  por_rast <- rasterize(por_sf, raster_referencia, field = 1)
  if (!hasValues(por_rast) || all(is.na(minmax(por_rast, compute=TRUE)))) { por_aptidao <- rast(z); por_aptidao[] <- 0
  } else { por_aptidao <- 1 - rescale_raster(mask(distance(por_rast), z)) }
}


# 4. EXPORTAÇÃO DOS RASTERS E GERAÇÃO DA IMAGEM EM ALTA NITIDEZ
# ------------------------------------------------------------------------------
stack_usos <- c(petro_rast, pes, tur_infra_rast, esp_rast, por_aptidao, nav)
names(stack_usos) <- c("Petroleo", "Pesca", "Turismo_Infra", "Esportes_Nauticos", "Portos", "Navegacao")

for (i in 1:nlyr(stack_usos)) {
  writeRaster(stack_usos[[i]], file.path(pasta_output, paste0("MCDA_Uso_", names(stack_usos)[i], "_1km.tif")), overwrite = TRUE)
}

titulos_por_extenso <- c(
  "Restrição: Blocos de Concessão de Petróleo",
  "Intensidade do Esforço de Pesca",
  "Gradiente de Influência: Turismo",
  "Restrição: Esportes Náuticos",
  "Aptidão Logística: Proximidade a Portos",
  "Intensidade do Tráfego de Navegação"
)

caminho_figura <- file.path(pasta_output, "Painel_Usos_Humanos_Alta_Nitidez.png")
paleta_viridis <- hcl.colors(100, palette = "viridis")

cat("\nA gerar a figura final com máxima nitidez...\n")
# Largura e altura aumentadas para garantir proporção perfeita e alta definição a 300 DPI
png(filename = caminho_figura, width = 5400, height = 3600, res = 300)

# Margens ajustadas perfeitamente para evitar qualquer sobreposição
par(mfrow = c(2, 3), mar = c(4, 4, 5, 8), cex.main = 2.0)

for (i in 1:nlyr(stack_usos)) {
  plot(
    stack_usos[[i]], 
    col = paleta_viridis,
    range = c(0, 1),             
    axes = TRUE,                 
    main = titulos_por_extenso[i],
    pax = list(cex.axis = 1.3),  # Eixos nítidos e legíveis
    plg = list(cex = 1.5)        # Legenda limpa e proporcional
  )
  
  # Adiciona o continente em cinza elegante
  plot(continente_vect, col = "gray85", border = "gray50", add = TRUE)
}

dev.off()
par(mfrow = c(1, 1))
dbDisconnect(con)

cat(sprintf("\n✅ Figura salva com sucesso e excelente nitidez em: %s\n", caminho_figura))
