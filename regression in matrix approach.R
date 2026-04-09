#### Regression in Matrix approach
y <- matrix(c(6,11,4,3,5,9,10),7,1)
y
# Calculates 95% confidence interval
t.test(y)$conf.int
X <- matrix(c(1,1,1,1,1,1,1,4,7,2,1,3,7,8,5,2,6,9,4,3,2,4,3,4,6,5,4,5),7,4)
X

# Calculate b^=(X'X)^-1X'y
X.prime <- t(X)
X.prime

# Multiply X' by X
X.prime.X <- X.prime %*% X
X.prime.X

# Next, we find the inverse of  X′X;  X′X^-1
X.prime.X.inv<-solve(X.prime.X)
X.prime.X.inv

## Then, we multiply  X′X^-1by  X′.
X.prime.X.inv.X.prime<-X.prime.X.inv %*% X.prime
X.prime.X.inv.X.prime

# Finally, to obtain the  b vector we multiply  X′X^-1X′ by y.

b<-X.prime.X.inv.X.prime %*% y
b

# We can use the lm function in R to check and see whether our “by hand” matrix approach gets the same result as does the “canned” multiple regression routine:
model=lm(y~X)
model
# Calculate y^hat=Xb
y.hat <- X %*% b 
y.hat

# Calculate error or residual
e <- y-y.hat
e
plot(e)
summary(model)
plot(X1,e)