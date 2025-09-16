
gaussian_method = function(data, arm_angle, extension, num_samples) {

  data = data[, c("pfx_x","pfx_z","arm_angle","release_extension")] 
  mean_pfx_x = mean(data$pfx_x) 
  mean_pfx_z = mean(data$pfx_z)
  mean_angle = mean(data$arm_angle)
  mean_ext = mean(data$release_extension)
  rel_vector = c(arm_angle, extension) 
  mov_mean = c(mean_pfx_x, mean_pfx_z) 
  rel_mean = c(mean_angle, mean_ext)

  cov = cov(data)
  mov_cov = cov[c("pfx_x","pfx_z"),c("pfx_x","pfx_z")] 
  rel_cov = cov[c("arm_angle","release_extension"),c("arm_angle","release_extension")] 
  cross_cov = cov[c("pfx_x","pfx_z"),c("arm_angle","release_extension")] 

  cond_mean = mov_mean + cross_cov %*% solve(rel_cov) %*% (rel_vector - rel_mean) 
  cond_cov = mov_cov - cross_cov %*% solve(rel_cov) %*% t(cross_cov)
  cond_samples = MASS::mvrnorm(n = num_samples, mu = cond_mean, Sigma = cond_cov) 

  result = tibble(pfx_x_cond = cond_samples[,1], pfx_z_cond = cond_samples[,2])

  return(result)
}
