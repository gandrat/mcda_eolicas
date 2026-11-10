# ==============================================================================
# MULTICRITERIA MAP VISUALIZATION USING GGPLOT2 AND TIDYTERRA
# ==============================================================================

# 1. Install required packages (uncomment if you haven't installed them)
# install.packages(c("ggplot2", "tidyterra", "rnaturalearth", "rnaturalearthdata"))

# 2. Load required libraries
library(ggplot2)
library(tidyterra)
library(rnaturalearth)
library(sf)

packages<-c('terra','sf','tidyterra','ggplot2','rnaturalearth','rnaturalearthhires')
package.check <- lapply(packages, FUN = function(x) {
  if (!require(x, character.only = TRUE)) {
    install.packages(x, dependencies = TRUE)
    library(x, character.only = TRUE)
  }
})


criterios<-rast('output_data/00_criterios.tif')
plot(criterios)

# 3. Set custom layer names for the criteria stack
names(criterios) <- c(
  'Unidades de Conservação',
  'Proximidade à Costa',
  'Proximidade à Portos',
  'Densidade de Potência Eólica',
  'Blocos de Petróleo',
  'Densidade de Turismo',
  'Intensidade de Navegação',
  'Intensidade de Pesca Industrial'
)

criterios<-project(criterios,'epsg:4326')

# 4. Acquire basemap (South America continent) and transform to Albers CRS
# This will serve as the background landmass
states_bra <- ne_states(country = "Brazil", returnclass = "sf")
countries<-ne_countries(continent = "South America", returnclass = "sf", scale='large')

# 5. Extract bounding box from the raster stack to limit the map view
map_extent <- ext(criterios)

# 6. Build the multicriteria plot using ggplot2 + tidyterra
mcda_plot <- ggplot() +
  
  # A) Add basemap (landmass)
  geom_sf(data = countries, fill = "gray40", color = "gray20", linewidth = 0.3)+
  geom_sf(data = states_bra, fill = "gray85", color = "gray60", linewidth = 0.3) +
  
  
  # B) Add the raster layers (geom_spatraster natively handles terra objects)
  geom_spatraster(data = criterios) +
  
  # C) Split into multiple panels based on layer names (3 columns)
  facet_wrap(~lyr, ncol = 3) +
  
  # D) Configure a single unified color scale for values [0, 1]
  scale_fill_viridis_c(
    name = "Aptidão",
    option = "viridis",      # Alternatives: "magma", "plasma", "turbo"
    limits = c(0, 1),
    na.value = "transparent" # Keeps ocean areas outside the mask invisible
  ) +
  
  # NEW: Increase grid intervals by reducing the number of axis breaks
  scale_x_continuous(n.breaks = 4) +
  scale_y_continuous(n.breaks = 4) +
  
  # E) Force map extent to exactly match the study area (avoids drawing all of South America)
  coord_sf(
    xlim = c(map_extent[1], map_extent[2]),
    ylim = c(map_extent[3], map_extent[4]),
    expand = FALSE
  ) +
  
  theme_bw(base_family = "Arial") +
  
  # G) Customize text, legend size, and spacing
  theme(
    legend.position = "right",
    
    # Decrease facet title font size (strip)
    strip.text = element_text(size = 7),
    
    # Decrease coordinate axes font size
    axis.text = element_text(size = 6),
    
    # REMOVE GRID LINES HERE
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )
  
# 7. Display the final plot
print(mcda_plot)

# 8. Save the plot in high resolution for the dissertation (Optional)
ggsave("figures/mapa_criterios_mcda.png", plot = mcda_plot, width = 17, height = 15, units='cm',dpi = 300, bg = "white")
