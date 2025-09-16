library(tidyverse) 
library(sbgcop) 

copula_df = arrow::read_parquet("copula_df.parquet") 
ff = copula_df %>% filter(pitch_type == 'FF') 
ch = copula_df %>% filter(pitch_type == 'CH') 
sl = copula_df %>% filter(pitch_type == 'SL')

# let's use edwin diaz's slider as an example 
diaz = sl %>% filter(pitcher == 621242)
diaz_angle = mean(diaz$arm_angle)
diaz_ext = mean(diaz$release_extension)

diaz_copula = cond_copula(sl, arm_angle=diaz_angle, extension=diaz_ext, num_samples=100)
diaz_gaussian = gaussian_method(sl, arm_angle=diaz_angle, extension=diaz_ext, num_samples=10000)

compare_methods = function(actual, copula, gaussian) {
  actual = actual[, c("pfx_x","pfx_z")]
  copula = copula %>% rename(pfx_x = pfx_x_cond, pfx_z = pfx_z_cond)
  gaussian = gaussian %>% rename(pfx_x = pfx_x_cond, pfx_z = pfx_z_cond)

  actual$label = "Actual"  
  copula$label = "GDDZ"
  gaussian$label = "DDZ" 

  data = bind_rows(actual, copula, gaussian) 

  ggplot(data, aes(x=pfx_x, y=pfx_z)) + 
    geom_density_2d(aes(color = label), adjust=2) + 
    scale_x_continuous(breaks = seq(-25, 5, by = 5)) + 
    scale_y_continuous(breaks = seq(-10, 15, by = 5)) + 
    coord_fixed(xlim=c(-25, 5), ylim=c(-10, 15)) + 
    geom_vline(xintercept = 0, linetype = "dashed") + 
    geom_hline(yintercept = 0, linetype="dashed") + 
    theme_bw() + 
    labs(
      x = "Horizontal Movement (in.)", 
      y = "Vertical Movement (in.)", 
      color = 'Type', 
      title = 'Generalized Dynamic Dead Zone Example', 
      subtitle = 'Edwin Diaz, 2024 Sliders'
    ) + 
    theme(plot.title = element_text(face = 'bold'))
} 

compare_methods(diaz, diaz_copula, diaz_gaussian)
