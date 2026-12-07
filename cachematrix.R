## new version 
## to calculate the inverse of a matrix
## and check the result

## first function

makeCacheMatrix <- function(x = matrix()) {
  m <- NULL
  set <- function(y) {
    x <<- y
    m <<- NULL
  }
  get <- function() x
  setsolve <- function(solve) m <<- solve
  getsolve <- function() m
  list(set = set, get = get,
       setsolve = setsolve,
       getsolve = getsolve)
}

matr <- rbind(c(1, -1/4), c(-1/4, 1)) 
  
matr1 <-  makeCacheMatrix(matr)

## second function

cacheSolve <- function(x, ...) {
  ## Return a matrix that is the inverse of 'x'
  m <- x$getsolve()
  if(!is.null(m)) {
    message("getting cached data")
    return(m)
  }
  data <- x$get()
  m <- solve(data, ...)
  x$setsolve(m)
  m
}

## check the results

solve(matr)
einhmatr <- matr %*% solve(matr)

cacheSolve(matr1)