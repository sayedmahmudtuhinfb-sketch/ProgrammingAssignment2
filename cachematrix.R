## Put comments here that give an overall description of what your
## functions do
## These functions create a special matrix object that can cache its inverse.
## This avoids repeated costly matrix inversion by storing the result once
## and returning the cached inverse when available.

## Write a short comment describing this function
## This function creates a special matrix object that can cache its inverse
makeCacheMatrix <- function(x = matrix()) {
 inv <- NULL  # stores the cached inverse
    
    set <- function(y) {
        x <<- y
        inv <<- NULL  # reset inverse when matrix changes
    }
    
    get <- function() x
    
    setInverse <- function(inverse) {
        inv <<- inverse
    }
    
    getInverse <- function() inv
    
    list(
        set = set,
        get = get,
        setInverse = setInverse,
        getInverse = getInverse
    )
}


## Write a short comment describing this function
## This function returns the inverse of the matrix stored in the special object.
## If the inverse has already been computed, it retrieves it from the cache.
cacheSolve <- function(x, ...) {
         inv <- x$getInverse()
    
    if (!is.null(inv)) {
        message("Getting cached inverse")
        return(inv)
    }
    
    mat <- x$get()
    inv <- solve(mat, ...)
    x$setInverse(inv)
    inv
}
