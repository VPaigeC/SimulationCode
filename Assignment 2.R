#Cikanek Assignment 2 MAST 729

#1A
set.seed(33)
x = runif(100)
y = runif(100)
Ihat<-mean((exp(-(x+y))[y<=x]))
Ihat

#1B
set.seed(44)
U = runif(100, 2, 6)
V = rnorm(100, -1, 2)
#calculate estimated covariance
covhat = mean((sqrt(U) + V^2) * (sqrt(U) - V^2)) - mean(sqrt(U) + V^2) * mean(sqrt(U) - V^2)
covhat

#1C
set.seed(55)
#function to calculate area of triangle
tri_area <- function(a1, a2, b1, b2, c1, c2){
  abs((a1 * (b2 - c2) + b1 * (c2 - a2) + c1 * (a2 - b2)) / 2)
} 

#function to calculate if point is inside a triangle
isInside <- function(a1, a2, b1, b2, c1, c2, U, V){
  A = tri_area(a1, a2, b1, b2, c1, c2)
  A1 = tri_area(U, V, b1, b2, c1, c2)
  A2 = tri_area(a1, a2, U, V, c1, c2)
  A3 = tri_area(a1, a2, b1, b2, U, V)
  if (A == A1 + A2 + A3){
    TRUE
  } else {
    FALSE
  }
}

#run simulation of whether points are inside T
z=rep(0,1000)
for(i in 1:1000){
  (U=runif(1, 0, 5))
  (V=runif(1, 0, 6))
  if (isInside(0, 2, 2, 6, 5, 0, U, V)){
    (z[i]=1)
  }else {
    (z[i]=0)
  }
}

#find the average to get ratio of area of triangle to rectangle
mean(z)
#use the area of the rectangle (30) to calculate area of triangle
30*mean(z)

#2A
set.seed(66)
N = rep(0,100)
#run simulations of N
for(i in 1:100){
    prod = 1
    count = 0
    while(prod >= exp(-3)){
      (prod = prod * runif(1))
      (count = count + 1)
    }
    N[i] = count - 1
}
N

#2B
#calculate E[N] and Var[N]
mean(N) 
var(N)

#2C
set.seed(66)
N2 = rep(0, 100)
#run 100 simulations of Poi(3)
N2 = rpois(100,3)
N2

#create boxplot of the simulated samples of both N and N2
C <- list(N, N2)

names(C) <- c(paste("Simulated N", sep=""), paste("Simulated rpois(3)", sep=""))

boxplot(C)


#3
set.seed(88)
N=rep(0, 100)
#create functions to count coupons for two full sets of n types
count_coupons <- function(n){
  collectedi=rep(FALSE, n)
  collectedj=rep(FALSE, n)
  count = 0
  while (all(collectedj) == FALSE){
    (coupon = runif(1, 1, n+1))
    if(collectedi[coupon] == FALSE){
      (collectedi[coupon] = TRUE)
    } else if (collectedj[coupon] == FALSE){
      (collectedj[coupon] = TRUE)
    }
    (count = count + 1)
  }
  count
}

#generate 100 simulations of collecting 2 sets of 12 coupon types
for (i in 1:100){
  N[i] = count_coupons(12)
}
N

#probability N > 65
mean(N)/65


#4
set.seed(99)
X=rep(0, 100)
Y=rep(0, 100)
for (i in 1:100){
  U<-runif(3, 0, 1)
  V<-rep(0,3)
  if(U[1] <= 1/3){
    V[1] <- U[1]
  } else if(U[1] > 1/3){
    V[1] <- 2
  } 
  if(U[2] <= 2/3){
    V[2] <- U[2]
  } else if(U[2] > 2/3){
    V[2] <- 2
  } 
  V[3] <- U[3]
  x <- which.min(U) 
  X[i] <- x
  YgX <- rbinom(1, x, (1/3))
  Y[i] <- ((YgX * (1/3)) / (1/3))
}

#100 of (x,Y)
X
Y

#E[XY]
mean(X*Y)
#V[XY]
var(X*Y)


#6
set.seed(111)
U1=rep(0,10000)
U2=rep(0,10000)
h1=rep(0,10000)
h2=rep(0,10000)

#running 10000 of player 1 going first
for (i in 1:10000){
  count <- 0
  hits1 <- 0
  last2 <- c(0,0)
  done <- FALSE
  
  while (!done){
    shot1 <- runif(1)
    count = count + 1
    last2[1] <- last2[2]
    if (shot1<= 0.4){
      hits1 <- hits1 + 1
      last2[2] <- 1
    } else if (shot1 > 0.4){
      last2[2] <- 0
    }
    shot2 <- runif(1)
    count = count + 1
    if (shot2<= 0.8){
      hits1 <- hits1 + 1
      last2[2] <- 1
    } else if (shot2 > 0.8){
      last2[2] <- 0
    }
    if (all(last2 == c(1,1))){
      done <- TRUE
    }
  }
  U1[i] <- count
  h1[i] <-hits1
}

#running 10000 games if player 2 shoots first
for (i in 1:10000){
  count <- 0
  hits2 <- 0
  last2 <- c(0,0)
  done <- FALSE
  
  while (!done){
    shot2 <- runif(1)
    count = count + 1
    last2[1] <- last2[2]
    if (shot2<= 0.8){
      hits2 <- hits2 + 1
      last2[2] <- 1
    } else if (shot2 > 0.8){
      last2[2] <- 0
    }
    shot1 <- runif(1)
    count = count + 1
    if (shot1 <= 0.4){
      hits1 <- hits1 + 1
      last2[2] <- 1
    } else if (shot1 > 0.4){
      last2[2] <- 0
    }
    if (all(last2 == c(1,1))){
      done <- TRUE
    }
  }
  U2[i] <- count
  h2[i] <-hits2
}

#average number of shots if player 1 shoots first
mean(U1)
#average number of hits if player 1 shoots first
mean(h1)

#average number of shots if player 2 shoots first
mean(U2)
#average number of hits if player 2 shoots first
mean(h2)
