#1A
set.seed(11)

na = nd = n = 0 #number of arrivals, number of departures, queue initialized to 0
A = 0 #vector of arrival times
D = 0 #vector of departure times
ta = rpois(1,10) # generate first arrival
t = ta
td = 2*t #setting departure time as infinity
tw = 2*t #setting leaving queue as infinity

#run single server simulation
while(length(D) < 2) {
  if (ta <= td & ta <= tw){
    t = ta
    na = na + 1
    n=n+1
    if (n==1){
      td = t + rexp(1, 5)
    } else if (n > 1){
      td = t + rexp(1, 5)
      tw = t + rexp(1, 2)
    }
    ta = t + rpois(1,10)
    A[na] = t
  } else if (td < ta & td < tw){
    t = td
    n = n - 1
    nd = nd + 1
    if (n==0) {
      td = 2*t
      tw = 2*t
    } else if (n==1) { 
      td = t + rexp(1, 5)
      tw = 2*t
    } else if (n > 1){
      td = t + rexp(1, 5)
      tw = t + rexp(1, 2)
      }
    D[nd] = t
  } else if ( tw < ta & tw < td){
    t = tw
    n = n - 1
    nd = nd + 1
    if (n==0) {
      td = 2*t
      tw = 2*t
    } else if (n==1) { 
      td = t + rexp(1, 5)
      tw = 2*t
    } else if (n > 1){
      td = t + rexp(1, 5)
      tw = t + rexp(1, 2)
    }
    D[nd] = t
  } 
}

print (A)
print (D)

#1B
set.seed(22)

L = rep(0, 500) #lost customers from each simulation
T = 100 # max time


#run single server simulation 500 times
for (i in 1:500){
  #number of arrivals, number of departures, queue initialized to 0
  na = nd = nl = n = 0 
  A = 0 #vector of arrival times
  D = 0 #vector of departure times
  ta = rpois(1,5) # generate first arrival
  t = ta
  td = 2*T #setting departure time as infinity
  tw = 2*T #setting leaving queue as infinity
  while(t < T) {
    if (ta <= td & ta <= tw){
      t = ta
      na = na + 1
      n=n+1
      if (n==1){
        td = t + rexp(1, 4)
      } else if (n > 1){
        td = t + rexp(1, 4)
        tw = t + runif(1, 0, 5)
      }
      ta = t + rpois(1, 5)
      A[na] = t
      if (ta > T) break
    } else if (td < ta & td < tw){
      t = td
      n = n - 1
      nd = nd + 1
      if (n==0) {
        td = 2*T
        tw = 2*T
      } else if (n==1) { 
        td = t + rexp(1, 4)
        tw = 2*T
      } else if (n > 1){
        td = t + rexp(1, 4)
        tw = t + runif(1, 0, 5)
      }
      D[nd] = t
    } else if (tw < ta & tw < td){
      t = tw
      n = n - 1
      nl = nl + 1
      if (n==0) {
        td = 2*T
        tw = 2*T
      } else if (n==1) { 
        td = t + rexp(1, 4)
        tw = 2*T
      } else if (n > 1){
        td = t + rexp(1, 4)
        tw = t + runif(1, 0, 5)
      }
    }
  }
  L[i] = nl
}
#expected number of customers lost
ExpL = mean(L)
print(ExpL)

#2A
set.seed(33)
N = rep(0,1000)
#run simulations of N
for(i in 1:1000){
  sum = 0
  count = 0
  while(sum <= 1){
    sum = sum + runif(1)
    count = count + 1
  }
  N[i] = count
}
#Estimate e
print(mean(N))

#2B
#estimate the variance of part a
print(var(N))

#95% confidence interval for e
Xbar = mean(N)
sd = sd(N)
CI <- c(Xbar - 1.96*(sd/sqrt(1000)), Xbar + 1.96*(sd/sqrt(1000)))
print(CI)

#4A
set.seed(44)
Z <- rep(0, 100)
#generate 100 samples
for(i in 1:100){
  X = rexp(1, 1)
  Y = rexp(1, 1/2)
  if (X + Y > 4){
    Z[i] = 1
  } else {
    Z[i] = 0
  }
}

#estimates of Exp(Z) and Var(z)
EZ = mean(Z)
VZ = var(Z)

cat("The estimated expected value of Z is", EZ, "and the estimated variance of Z is", VZ)


#5
set.seed(55)

#function for intensity function of NHPP
lambda <-function(t){
  if (t %% 10 <= 4){
    3*(t %% 10) + 4
  } else {
    19 - abs(3*(5 - (t %% 10)))
  }
}
B = rep(0, 1000) #store all the break times for each simulation 
Tmax = 100 #max time


#Run simulation
for(i in 1:1000){
  t = n = Break = 0 #time, number of jobs in the system, total break time
  ta = rpois(1, lambda(t)) #generate arrival of first job
  td = 2*Tmax #initial departure time sent to infinity
  while (ta <= Tmax) {
    if (ta <= td){
      t = ta
      n = n + 1
      if (n >= 1){
        td = t + rexp(1, 25)
      } 
      ta = t + rpois(1, lambda(t))
    } else if (td < ta){
      t = td
      n = n - 1
      if (n >= 1){
        td = t + rexp(1, 25)
      }
      while (n == 0 & t < ta){
        td = 2*Tmax
        U = runif(1, 0, 0.3)
        Break = Break + U
        t = t + U
      }
    } 
  }
  B[i] = Break
}
EXB = mean(B)
cat("The estimated expected total break time for the server is", EXB)


