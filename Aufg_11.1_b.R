# Erweiterter Euklidischer Algorithmus
# Copyright 2026 Rye

erweiterterEuklid <- function(a,b){
  r <- array();
  r[1] <- a;
  r[2] <- b;
  n <- 2;
  x <- array();
  y <- array();
  x[1] <- 1;
  x[2] <- 0;
  y[1] <- 0;
  y[2] <- 1
  while (r[n] != 0) {
    r[n+1] <- r[n-1] %% r[n]
    q <- floor(r[n-1]/r[n])
    x[n+1] <- x[n-1] - q*x[n]
    y[n+1] <- y[n-1] - q*y[n]
    n <- n+1
  }
  print(sprintf("r = %d, x = %d, y = %d", r[n-1], x[n-1], y[n-1]))
}

erweiterterEuklid(313131,3131)

erweiterterEuklid(899,203)
