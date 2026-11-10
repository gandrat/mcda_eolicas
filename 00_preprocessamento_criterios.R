# ==============================================================================
# PIPELINE DE PREPARAÇÃO DE DADOS ESPACIAIS PARA MCDA (BACIA DE PELOTAS)
# ==============================================================================

packages<-c('terra','DBI','sf','dplyr','rpostgis')

package.check <- lapply(packages, FUN = function(x) {
  if (!require(x, character.only = TRUE)) {
    install.packages(x, dependencies = TRUE)
    library(x, character.only = TRUE)
  }
})


# CONFIGURAÇÕES INICIAIS E DIRETÓRIOS --------


# CRS Albers Equal Area Conic (Métrico, preserva área para cálculos precisos)
crs_albers <- "+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +x_0=500000 +y_0=10000000 +ellps=GRS80 +units=m +no_defs"

##Conexão ao DB---------
# Estes parãmetros não podem ir para o github
con <- dbConnect(
  RPostgres::Postgres(),
  dbname = "pem", host = "200.132.11.22", port = 1305,
  user = "pem_user", password = "Pem_2026"
)

## Funções Auxiliares de Normalização (Min-Max)---------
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


#1. MÁSCARA MODELO DA ÁREA DE ESTUDO--------

bacias <- st_read(con, query = "SELECT * FROM public.bacias_sedimentares;", quiet = TRUE)
area_estudo <- bacias %>% filter(name == 'Pelotas') %>% st_transform(crs_albers)

mask_base <- rast(crs = crs_albers, ext = ext(area_estudo), res = c(1000, 1000))
mask <- mask(rasterize(x = area_estudo, y = mask_base, field = 1), area_estudo)
plot(mask)
writeRaster(mask, 'output_data/01_mask.tif', overwrite = TRUE)

mask_extended <- extend(mask, 50, fill=1)
plot(mask_extended)
#2. ELABORAÇÃO DE CRITÉRIOS-----

##2.1 CRITÉRIOS BOOLEANOS---------

###Petroleo------
pet <- st_read(con, query = "SELECT * FROM usos_humanos.petroleo_blocos_concessao;", quiet = TRUE) %>% st_transform(crs_albers)
plot(pet)
pet <- mask(rasterize(x = pet, y = mask, field = 0.1, background = 1), mask)
plot(pet)

writeRaster(pet,  "output_data/02_pet.tif", overwrite = TRUE)


###UCs-------
ucs <- st_read(con, query = "SELECT * FROM conservacao.conservacao_ucs;", quiet = TRUE) %>% st_transform(crs_albers) # <- AJUSTE O NOME DA TABELA AQUI
ucs <- mask(rasterize(x = ucs, y = mask, field = 0, background = 1), area_estudo)

plot(ucs)
writeRaster(ucs, "output_data/01_ucs.tif", overwrite = TRUE)

##2.2. VARIÁVEIS DE DISTÂNCIA----
###Portos--------
port <- st_read(con, query = "SELECT * FROM usos_humanos.portos;", quiet = TRUE) %>% st_transform(crs_albers)
port_dist <- mask(distance(rasterize(x = port, y = rast(mask), field = 1)), area_estudo)
port <- rescale_distance_aptitude(port_dist)
plot(port)
writeRaster(port, "output_data/03_portos.tif", overwrite = TRUE)

###Linha de costa-----------
lc <- st_read(con, query = "SELECT * FROM public.linha_costa_sul;", quiet = TRUE) %>% st_transform(crs_albers)
lc_dist <- mask(distance(rasterize(x = lc, y = rast(mask), field = 1)), area_estudo)
lc <- rescale_distance_aptitude(lc_dist)
plot(lc)
writeRaster(lc, "output_data/03_lc.tif", overwrite = TRUE)

##2.3.VARIÁVEIS CONTÍNUAS---------
###Pesca------------
pesca<-rast('input_data/public-vms-bra-fishing-effort-v5.0.tif')
plot(pesca)
res(pesca)
pesca<-project(pesca,mask, method='max')
pesca<-subst(pesca, NA, 0)
pesca<-mask(pesca,mask)
pesca<-rescale_raster(-pesca)
plot(pesca)
writeRaster(pesca, file.path(pasta_output, "03_pesca.tif"), overwrite = TRUE)

###Navegação------------
nav<-rast('input_data/navegacao.tif')
plot(nav)
res(nav)
nav<-project(nav,mask, method='bilinear')
hist(nav)
nav<-subst(nav, NA, 0)
nav<-mask(nav,mask)
nav<-rescale_raster(-nav)
plot(nav)
writeRaster(nav, file.path(pasta_output, "03_nav.tif"), overwrite = TRUE)

###Turismo-------------
tur_infra <- st_read(con, query = "SELECT * FROM usos_humanos.turismo_infra_sul;", quiet = TRUE) %>% st_transform(crs_albers)
plot(tur_infra)
tur_infra<-st_transform(tur_infra, crs = crs_albers)

#Rasterize points on the EXTENDED grid
# Using fun = "length" in terra counts the number of points per cell
tur_rast <- rasterize(x = tur_infra, y = mask_extended, fun = "length", background = 0)
plot(tur_rast)

#Define the search radius
# Conversion factor: 1 Nautical Mile = 1852 meters
search_radius_nm <- 12
search_radius_m <- search_radius_nm * 1852 # Result: 22224 meters

#Create a Gaussian focal weight matrix
focal_weights <- focalMat(mask_extended, d = search_radius_m, type = "Gauss")

#Apply the KDE (focal function) on the extended raster
# The density influence will naturally spill over from the coast into the ocean
tourist_kde_ext <- focal(tur_rast, w = focal_weights, fun = sum, na.rm = TRUE)

#Crop and mask the KDE result back strictly to the marine study area
tourist_kde <- crop(tourist_kde_ext, mask)
tourist_kde <- mask(tourist_kde, mask)
plot(tourist_kde)

# Normalize the KDE 
plot(tourist_kde_norm, main = "Normalized Tourist KDE (Ocean Only)")
tur<-rescale_raster(-tourist_kde)

writeRaster(tur, "output_data/03_tur.tif", overwrite = TRUE)

###Vento------------
wind<-rast('input_data/BRA_power-density_100m.tif')
plot(wind)
wind<-project(wind,mask, method='bilinear')
wind<-mask(wind,mask)
wind<-rescale_raster(wind)
writeRaster(wind, "output_data/03_wind.tif", overwrite = TRUE)



#3. Emplihando os rasters
criterios<-c(ucs,lc,port,wind, pet, tur, nav, pesca)

plot(criterios)

names(criterios)<-c('Unidades de Conservação',
                    'Proximidade à Costa',
                    'Proximidade à Portos',
                    'Densidade de Potência Eólica'
                    'Blocos de Petróleo',
                    'Densidade de Turismo',
                    'Intensidade de Navegação',
                    'Intensidade de Pesca Industrial')

writeRaster(criterios,'output_data/00_criterios.tif',overwrite=TRUE)

#Fechando a conexão ao BD
dbDisconnect(con)

