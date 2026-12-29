
## Programming Assignment 2: Caching the Inverse of a Matrix
##
## These functions create a special matrix object and cache its inverse.
## The cached inverse is reused when the matrix has not changed, avoiding
## unnecessary repeated matrix inversion calculations.


## makeCacheMatrix creates a special matrix object that stores the matrix
## and its inverse. It provides four functions to set and retrieve these
## values. Whenever a new matrix is supplied, the cached inverse is cleared.

makeCacheMatrix <- function(x = matrix()) {
  
  inverse <- NULL
  
  set <- function(y) {
    x <<- y
    inverse <<- NULL
  }
  
  get <- function() {
    x
  }
  
  setinverse <- function(solve) {
    inverse <<- solve
  }
  
  getinverse <- function() {
    inverse
  }
  
  list(set = set,
       get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}


## cacheSolve calculates the inverse of the special matrix object.
## It first checks whether the inverse has already been calculated.
## If available, it returns the cached inverse. Otherwise, it retrieves
## the matrix, calculates its inverse using solve(), stores the result
## in the cache and returns the inverse.

cacheSolve <- function(x, ...) {
  
  inverse <- x$getinverse()
  
  if (!is.null(inverse)) {
    message("getting cached data")
    return(inverse)
  }
  
  data <- x$get()
  
  inverse <- solve(data, ...)
  
  x$setinverse(inverse)
  
  inverse
}
