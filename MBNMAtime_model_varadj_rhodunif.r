model = function(){ 			# Begin Model Code
  d.3[1] <- 0
  d.2[1] <- 0
  d.1[1] <- 0
  rho2 <- rho*rho
  for(i in 1:NS){ # Run through all NS trials
    w.3[i,1] <- 0
    delta.3[i,1] <- 0
    mu.3[i] ~ dnorm(0,0.0001)
    w.2[i,1] <- 0
    delta.2[i,1] <- 0
    mu.2[i] ~ dnorm(0,0.0001)
    w.1[i,1] <- 0
    delta.1[i,1] <- 0
    mu.1[i] ~ dnorm(0,0.0001)
    alpha[i] ~ dnorm(0,0.0001)
    for (k in 1:narm[i]){ # Run through all arms within a study
      beta.3[i,k] <- mu.3[i] + delta.3[i,k]
      beta.2[i,k] <- mu.2[i] + delta.2[i,k]
      beta.1[i,k] <- mu.1[i] + delta.1[i,k]
      for (m in 1:fups[i]) {	# Run through all observations within a study
        theta[i,k,m] <- alpha[i] + beta.1[i,k] * spline[i,m,1] + beta.2[i,k] * spline[i,m,2] + beta.3[i,k] * spline[i,m,3]
        y[i,k,m] ~ dnorm(theta[i,k,m], prec[i,k,m])
        prec[i,k,m] <- pow(se[i,k,m], -2)*(1-rho2)
        resdev[i,k,m] <- pow((y[i,k,m] - theta[i,k,m]),2) * prec[i,k,m] # residual deviance for normal likelihood
        dev[i,k,m] <- -2* (log(pow((prec[i,k,m]/(2*3.14159)),0.5) * exp(-0.5*(pow((y[i,k,m]-theta[i,k,m]),2)*prec[i,k,m])))) # deviance for normal likelihood
      }
      
      resarmdev[i,k] <- sum(resdev[i,k,1:fups[i]])
      armdev[i,k] <- sum(dev[i,k,1:fups[i]])
    }
    
    resstudydev[i] <- sum(resarmdev[i, 1:narm[i]])
    studydev[i] <- sum(armdev[i, 1:narm[i]])
    
    for(k in 2:narm[i]){ # Treatment effects
      delta.3[i,k] ~ dnorm(md.3[i,k], taud.3[i,k])
      md.3[i,k] <- d.3[treat[i,k]] - d.3[treat[i,1]] + sw.3[i,k]
      taud.3[i,k] <- tau.3 * 2*(k-1)/k
      w.3[i,k] <- (delta.3[i,k] - d.3[treat[i,k]] + d.3[treat[i,1]])
      sw.3[i,k] <- sum(w.3[i,1:(k-1)])/(k-1)
      delta.2[i,k] ~ dnorm(md.2[i,k], taud.2[i,k])
      md.2[i,k] <- d.2[treat[i,k]] - d.2[treat[i,1]] + sw.2[i,k]
      taud.2[i,k] <- tau.2 * 2*(k-1)/k
      w.2[i,k] <- (delta.2[i,k] - d.2[treat[i,k]] + d.2[treat[i,1]])
      sw.2[i,k] <- sum(w.2[i,1:(k-1)])/(k-1)
      delta.1[i,k] ~ dnorm(md.1[i,k], taud.1[i,k])
      md.1[i,k] <- d.1[treat[i,k]] - d.1[treat[i,1]] + sw.1[i,k]
      taud.1[i,k] <- tau.1 * 2*(k-1)/k
      w.1[i,k] <- (delta.1[i,k] - d.1[treat[i,k]] + d.1[treat[i,1]])
      sw.1[i,k] <- sum(w.1[i,1:(k-1)])/(k-1)
    }
  }
  
  for (k in 2:NT){ # Priors on relative treatment effects
    d.3[k] ~ dnorm(0,0.001)
    d.2[k] ~ dnorm(0,0.001)
    d.1[k] ~ dnorm(0,0.001)
  }
  
  
  
  totresdev <- sum(resstudydev[])
  totdev <- sum(studydev[])
  
  sd.beta.3 ~ dnorm(0,0.05)%_%T(0,)
  tau.3 <- pow(sd.beta.3, -2)
  sd.beta.2 ~ dnorm(0,0.05)%_%T(0,)
  tau.2 <- pow(sd.beta.2, -2)
  sd.beta.1 ~ dnorm(0,0.05)%_%T(0,)
  tau.1 <- pow(sd.beta.1, -2)
  rho ~ dunif(0,1)
  # Model ends
}