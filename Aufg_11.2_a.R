# Primfaktorzerlegung
# Copyright 2026 Rye

istPrimzahl <- function(x){
  c <- 2
  if(x == 2)
    return(TRUE)
  if(x == 1)
    return(FALSE)
  abbruchkriterium <- ceiling(sqrt(x))
  while(c <= abbruchkriterium){
    if(x %% c == 0){
      return(FALSE);
    }
    c <- c+1
  }
  return(TRUE);
}

# meh bin nicht happy mit, war doch sehr trial and error
multiplikativität <- function(pf, x){
  print(pf)
  pfl <- length(pf);
  pfcu <- x
  co <- pfl
  mkt <- array()
  mktc <- 1
  multiplikatimerker <- 1 
  while(co > 0){
    pfn <- pfcu/pf[co]
    if(!(pfn %% pf[co] ==0)){
      cat(sprintf("%d hat multiplikativität %d\n", pf[co], multiplikatimerker))
      cat(sprintf("%d / %d = %d\n", pfcu, pf[co], pfn))
      mkt[mktc] <- pfn
      mktc <- mktc+1
      multiplikatimerker <- 1
      co <- co-1
    } else {
      multiplikatimerker <- multiplikatimerker +1 
    }
    pfcu <- pfn
  }
}

primfaktorzerlegung <- function(x){
  # beginnen mit der kleinsten Primzahl
  co <- 2; 
  if(x < 0){
    return(primfaktorzerlegung(x*-1))
  }
  abbruchkriterium <- ceiling(x/2)
  pf <- array()
  pfm <- array()
  pfc <- 1
  while(co <= abbruchkriterium){
    if(x %% co == 0){
      if(istPrimzahl(co)){
        pf[pfc] <- co
        pfc <- pfc+1
      }
    }
    co<- co+1
  }
  print(pf)
  return(multiplikativität(pf,x))
}

primfaktorzerlegung(321412)
