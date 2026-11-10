rescale_raster_quantile <- function(r,
                                    q_low = 0.02,
                                    q_high = 0.98,
                                    direction = c("benefit", "cost")) {
  
  # Validação do argumento de direção
  
  direction <- match.arg(direction)
  
  # 1. Obter os quantis amostrais ignorando valores ausentes (NA)
  
  q_vals <- terra::global(
    r,
    probs = c(q_low, q_high),
    na.rm = TRUE
  )
  
  q_min <- q_vals[1, 1]
  q_max <- q_vals[1, 2]
  
  # 2. Tratamento defensivo para rasters invariantes, nulos ou com quantis coincidentes
  

  
  # 3. Clamping / Truncamento para conter a distorção causada por outliers (ex.: ancoradouros)
  
  r_clamped <- terra::clamp(r, lower = q_min, upper = q_max)
  
  # 4. Normalização Linear dependente da direção de preferência MCDA
  
  if (direction == "benefit") {
    # Maior valor = Mais favorável (ex.: acessibilidade e atratividade operacional)
    r_norm <- (r_clamped - q_min) / (q_max - q_min)
  } else {
    # Custo / Minimização de conflito: Maior valor original = Menor aptidão (ex.: esforço de pesca)
    r_norm <- (q_max - r_clamped) / (q_max - q_min)
  }
  
  return(r_norm)
}
