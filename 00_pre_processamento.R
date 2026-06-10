## pre-processamento de dados

library(sf)
library(terra)
library(ggplot2)
library(dplyr)

#Definindo a área de estudo-----------

zeesb<-read_sf('input_data/zeesb.shp')
plot(zeesb)

raster_referencia <- rast(ext(zeesb), resolution = 0.005, crs = crs(zeesb))
raster_referencia<-rasterize(zeesb,raster_referencia)
plot(raster_referencia)
##Transformando vetor em raster----
z<-rasterize(zeesb,raster_referencia)

plot(z)

#Criando função de reescalamento---------
rescale_raster <- function(r) {
  r_min <- global(r, "min", na.rm=TRUE)[1,1]
  r_max <- global(r, "max", na.rm=TRUE)[1,1]
  (r - r_min) / (r_max - r_min)
}


#Usos humanos-------------------
##Navegação--------

nav<-rast('input_data/navegacao.tif')
plot(nav)

nav<-project(nav,z)
plot(nav)
nav<-mask(nav,z)
nav<-rescale_raster(nav)

##Pesca---------

pes<-rast('input_data/pesca.tif')
plot(pes)

pes<-project(pes,z)
plot(pes)
pes<-mask(pes,z)
pes<-rescale_raster(pes)

##Mineração---------

#Rasterizando
min_sf<-read_sf('input_data/mineracao.shp')
print(min_sf)

min_rast<-rasterize(min_sf, raster_referencia)
plot(min_rast)

#Normalizando

min_rast<-project(min_rast,z)
plot(min_rast)
min_rast<-mask(min_rast,z)
min_rast<-rescale_raster(min_rast)

##Petróleo----------

#Rasterizando
petro_sf<-read_sf('input_data/campos_de_petroleo.shp')
print (petro_sf)

petro_rast<-rasterize(petro_sf, raster_referencia, field = "area")
plot(petro_rast)

#Normalizando

petro_rast<-project(petro_rast,z)
plot(petro_rast)
petro_rast<-mask(petro_rast,z)
petro_rast<-rescale_raster(petro_rast)

#Não está plotando devidamente, falta a reescala.

##Aquicultura----------

#Rasterizando
aqua_sf<-read_sf('input_data/aquicultura.shp')
print(aqua_sf)

aqua_rast<-rasterize(aqua_sf, raster_referencia, field = "tp_prcs")
plot(aqua_rast)

#Normalizando

aqua_rast<-project(aqua_rast,z)
plot(aqua_rast)
aqua_rast<-mask(aqua_rast,z)
aqua_rast<-rescale_raster(aqua_rast)

#Não está plotando devidamente, falta a reescala.

##Portos-------

#Rasterizando
por_sf<-read_sf('input_data/portos.shp')
plot(por_sf)
print(por_sf)

por_rast<-rasterize(por_sf, raster_referencia, field = "anexo")
plot(por_rast)

#Normalizando

por_rast<-project(por_rast,z)
plot(por_rast)
por_rast<-mask(por_rast,z)
por_rast<-rescale_raster(por_rast)

#Não está plotando devidamente, falta a reescala.

##Turismo---------

#Rasterizando
tur_sf<-read_sf('input_data/turismo_sport.shp')
plot(tur_sf)
print(tur_sf)

tur_rast<-rasterize(tur_sf, raster_referencia)
plot(tur_rast)
res(raster_referencia)
library(spatialEco)
plot(raster_referencia)
tur_infra<-read_sf('input_data/turismo_infra_sul.shp')
tur_infra_rast<-sf.kde(x=tur_infra, bw=0.5, res=res(raster_referencia))
plot(tur_infra_rast)
tur_infra_rast<-project(tur_infra_rast,raster_referencia)
tur_infra_rast<-subst(tur_infra_rast,NA,0)
tur_infra_rast<-mask(tur_infra_rast,raster_referencia)
plot(tur_infra_rast)
#Normalizando

tur_rast<-project(tur_rast,z)
plot(tur_rast)
tur_rast<-mask(tur_rast,z)
tur_rast<-rescale_raster(tur_rast)

#De novo, não está plotando. Deve ser algo que estou fazendo muito errado.
