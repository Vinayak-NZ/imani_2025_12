## ---- load-functions

mahal_dist <- function(x, 
                       y, 
                       inv_cov) {
  
  diff <- x - y
  sqrt(t(diff) %*% inv_cov %*% diff)
  
}

