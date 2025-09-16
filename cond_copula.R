library(tidyverse) 
library(sbgcop) 

### approach 
# 1. draw posterior samples of C 
# 2. convert release characteristics to latent scale 
# 3. calculate dist. of z_mov_latent given z_rel_latent 
# 4. sample z_mov_latent given z_rel_latent 
# 5. convert into marginal using CDFs of z_mov components 

cond_copula = function(data, arm_angle, extension, num_samples) {

  data = data[, c("pfx_x","pfx_z","arm_angle","release_extension")]
  arm_angle_cdf = ecdf(data$arm_angle) 
  extension_cdf = ecdf(data$release_extension)

  aa_latent = qnorm(arm_angle_cdf(arm_angle)) 
  ext_latent = qnorm(extension_cdf(extension)) 
  rel_vector = c(aa_latent, ext_latent)
  pos_covs = sbgcop.mcmc(Y = data, nsamp = num_samples) 
  mov_latent = matrix(NA, nrow = num_samples, ncol = 2)

  for (i in 1:num_samples) {
    pos_cov = pos_covs$C.psamp[,,i]  
    mov_cov = pos_cov[c("pfx_x","pfx_z"),c("pfx_x","pfx_z")]
    rel_cov = pos_cov[c("arm_angle","release_extension"),c("arm_angle","release_extension")]
    cross_cov = pos_cov[c("pfx_x","pfx_z"),c("arm_angle","release_extension")]

    cond_mean = cross_cov %*% solve(rel_cov) %*% rel_vector 
    cond_cov = mov_cov - cross_cov %*% solve(rel_cov) %*% t(cross_cov)
    cond_samples = MASS::mvrnorm(n = num_samples, mu = cond_mean, Sigma = cond_cov)
    
    mov_latent = rbind(mov_latent, cond_samples)
  }
  # convert latent back to original scale 
  pfx_x_cond = quantile(data$pfx_x, probs = pnorm(mov_latent[,1]))
  pfx_z_cond = quantile(data$pfx_z, probs = pnorm(mov_latent[,2]))

  result = tibble(pfx_x_cond = pfx_x_cond, pfx_z_cond = pfx_z_cond) %>% drop_na() 

  return(result)
}
