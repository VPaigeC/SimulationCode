#1B generate 100 copies of X
set.seed(11)
X = rep(0,100)
for(i in 1:100){
  U1 = runif(1)
  U2 = runif(1)
  y = -log(U1)
  X[i] = U2^(1/y)
}
X

#1C
set.seed(22)
X = rep(0,50)
for(i in 1:50){
  U = runif(1, 0 , 1.5)
  if (U < 0.5){
    X[i] = (-1 + sqrt(1 + 16*U))/2
  } else {
    X[i] = 2*U - 1
  }
}
PX = mean(X > 1.5)
PX

#2C
set.seed(33)
X = rep(0,100)
for(i in 1:100){
  U = runif(1)
  y = -(3/2)*log(U)
  V = runif(1)
  if( V < (3/2.902)*(1 + y)*exp(-y/3) ){
    X[i] = y
  }
}
X 

#3A
set.seed(44)
X = rep(0,100)
for(i in 1:100){
 U = runif(1)
 X[i] = 1 - exp(U/4)
}

#estimated sin(x)
Einv = mean(sin(X))


#3B
set.seed(55)
X = rep(0,100)
for(i in 1:100){
  U = runif(1)
  if (U < 1/2){
    X[i] = floor(log(U)/log(1/4)) + 1
  } else {
    X[i] = floor(log(U)/log(3/4)) + 1
  }
}
#estimated sin(x)
Ecomp = mean(sin(X))

#4B
set.seed(66)
X = rep(0,100)
Y = rep(0,100)
t = rep(0,100)
for(i in 1:100){
  U1 = runif(1)
  U2 = runif(1)
  X[i] = exp(U1)/U1
  Y[i] = exp(U2)/U2
}
#100 copies of S and T
S = X
t = X + Y

#E[|X-Y|]
Est = mean(abs(2*S - t))
Est

#5
set.seed(77)
Tmax = 60 #max time
lambda = 6 #thinning rate
pt1 = 5/6
pt2 = 1/2
S = rep(0,1000) #last arrival times
times = numeric(0)


for(n in 1:1000){
  t = 0 #current time
  done = FALSE
  while (!done){
    t = t + rexp(1, lambda)
    if (t > Tmax){
      done = TRUE
    } else {
      if (t >= 2*n & t < 2*n+1){
        if(runif(1) <= pt1){
          times <- c(times, t)
        } 
      } else if (t >= 2*n+1 & t < 2*n+2){
        if (runif(1) <= pt2) {
          times <- c(times, t)
      }
      }
    } 
  } 
  S[n]= times[length(times)]
} 

#E[S]
ES = mean(S)
ES


#6
#Starting state
X0 = 3

#transition matrix 
tmat <- matrix(c(1, 2/3, 0, 0, 0, 0, 0, 0, 1/2, 0, 0, 0, 0, 1/3, 0, 1/3, 0, 0, 0, 0, 1/2, 0, 1/6, 0, 0, 0, 0, 2/3, 0, 0,
                0, 0, 0, 0, 5/6, 1), nrow=6, ncol=6)


#function to sim Markov Chain
MCSim <- function(X0, tmat, n) {
  XN <- numeric(n)
  XN[1] <- X0
  for(i in 2:n)
    XN[i] <- sample(1:6, 1, prob = tmat[XN[i - 1], ])
  XN
}
#one simulation of the chain
set.seed(88)
MCSim(X0, tmat, 10)

#1000 simulations
sims <- replicate(MCSim(X0, tmat, 10), n = 1000)

#P{N1 < inf | X0 = 3}
P1 = mean(sims[10,] == 1)
P1

#P{N6 < inf | X0 = 3}
P6 = mean(sims[10,] == 6)
P6
