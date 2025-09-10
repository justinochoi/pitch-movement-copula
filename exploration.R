library(tidyverse)
library(copula)

# statcast data from 2024 
data = arrow::read_parquet("/Users/justinchoi/BaseballData/statcast_24.parquet") 

# changeups only (for demonstration)
data = data %>% 
  filter(pitch_type == 'CH') %>% 
  drop_na(p_throws, release_speed, release_pos_x, release_pos_z, pfx_x, pfx_z) %>% 
  select(p_throws, release_speed, release_pos_x, release_pos_z, pfx_x, pfx_z) 

# normalize x-vars by handedness 
data = data %>% 
  mutate(
    release_pos_x = if_else(p_throws == 'L', -release_pos_x, release_pos_x), 
    pfx_x = if_else(p_throws == 'L', -pfx_x, pfx_x)
  )

# compute pseudo-observations of the marginals 
ch_pobs = pobs(data %>% select(-p_throws)) 

# compute empirical copula 
ch_cop = empCopula(ch_pobs) 
