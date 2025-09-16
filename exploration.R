library(tidyverse)

# statcast data from 2024 
data = arrow::read_parquet("/Users/justinchoi/BaseballData/statcast_24.parquet") 

# data cleanup, normalizing horizontal movement 
copula_df = data %>% 
  dplyr::select(
    player_name, pitcher, p_throws, pitch_type, release_speed, arm_angle, 
    release_extension, pfx_x, pfx_z
  ) %>% 
  drop_na() %>% 
  mutate(
    pfx_x = if_else(p_throws == 'R', -pfx_x, pfx_x), 
    pfx_x = 12 * pfx_x, 
    pfx_z = 12 * pfx_z 
  ) 

arrow::write_parquet(copula_df, "copula_df.parquet") 

# four-seam fastballs vs. changeups 
ff = copula_df %>% filter(pitch_type == 'FF') 
ch = copula_df %>% filter(pitch_type == 'CH') 

hist(ff$pfx_x) # symmetric - gaussian ok 
hist(ch$pfx_x) # right-skewed - gaussian brings potential issues
