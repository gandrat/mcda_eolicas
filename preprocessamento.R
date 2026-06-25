# ==============================================================================
# SCRIPT PARA CONEXÃO POSTGRESQL/POSTGIS E LEITURA DE DADOS ESPACIAIS (SHAPES)
# ==============================================================================

# 1. Instalação dos pacotes necessários (execute apenas se não tiver instalado)
# install.packages(c("sf", "DBI", "RPostgres"))

# install.packages('rpostgis')

# 2. Carregar as bibliotecas obrigatórias
library(DBI)
library(RPostgres)
library(sf)
library(dplyr)
library(terra)
library(rpostgis)

#criando 
crs_albers <- "+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +x_0=500000 +y_0=10000000 +ellps=GRS80 +units=m +no_defs"

# 1. Conectar ao banco de dados--------
con <- dbConnect(
  RPostgres::Postgres(),
  dbname = "pem",
  host = "200.132.11.22", 
  port = 1305,
  user = "pem_user",
  password = "Pem_2026"
)


# 2. Consultar apenas as tabelas geográficas (vetoriais) registradas no PostGIS
query_vetores <- "
  SELECT 
    f_table_name AS tabela, 
    type AS tipo_geometria, 
    srid AS sistema_projeção 
  FROM geometry_columns;
"

#Criando função de reescalamento---------
rescale_raster <- function(r) {
  r_min <- global(r, "min", na.rm=TRUE)[1,1]
  r_max <- global(r, "max", na.rm=TRUE)[1,1]
  (r - r_min) / (r_max - r_min)
}

# Criando a máscara------------
sul<-st_read(con, query = "SELECT * FROM public.amazonia_azul_regioes;")
bacias<-st_read(con, query = "SELECT * FROM public.bacias_sedimentares;")
plot(sul)
plot(bacias)

area_estudo<-bacias%>%filter(name=='Pelotas')
plot(area_estudo)
crs(area_estudo)

area_estudo <- st_transform(area_estudo, crs = crs_albers)
area_estudo<-st_buffer(area_estudo,10000)
plot(area_estudo)

mask <- rast(
  crs = crs_albers,
  ext = ext(area_estudo),
  res = c(1000, 1000) # Resolução rigorosa de 1km x 1km preservando área
)


mask<-rasterize(x = area_estudo, y = mask, field = 1)
plot(mask)

#Convertendo Booleanos----------------


## Blocos de petróleo-----------

pet<-st_read(con, query = "SELECT * FROM usos_humanos.petroleo_blocos_concessao;")
plot(pet)
pet <- st_transform(pet, crs = crs_albers)
pet<-rasterize(x = pet, y = mask, field = 1)
plot(pet)

#Convertendo baseados na distância---------
## Portos (distância de portos) ------------------
port<-st_read(con, query = "SELECT * FROM usos_humanos.portos")
plot(port)
port <- st_transform(port, crs = crs_albers)
port<-rasterize(x = port, y = mask, field = 1)
plot(port)

port <- distance(port)
port<-mask(port,mask)

## Linha de costa------------------

#Baseados na intensidade--------------
## Navegação-----------

naveg <- pgGetRast(
  conn = con, 
  name = c("usos_humanos", "navegacao_densidade")
)
plot(naveg)

naveg <- project(x = naveg, y = mask, method = "bilinear")
naveg<- mask(naveg, area_estudo)
naveg<-rescale_raster(naveg)
plot(naveg)
res(naveg)

usos_todos<-c(naveg,port, pet)
names(usos_todos)<-c('nav', 'port','petro')
plot(usos_todos)
