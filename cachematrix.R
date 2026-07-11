## These functions create a special matrix object that stores a matrix and caches its inverse to avoid costly, repeated computations.


## This function creates a special "matrix" object that can cache its inverse.

makeCacheMatrix <- function(x = matrix()) { 
        inv <- NULL
        
        set <- function(y) {
                x <<- y
        inv <<- NULL
}

get <- function() x

setInverse <- function(inverse) inv <<- inverse

getInverse <- function() inv

list(set = set, get = get,
     setInverse = setInverse,
     getInverse = getInverse)

}


## This function computes the inverse of the special "matrix" returned by makeCacheMatrix.
## If the inverse has already been calculated (and the matrix hasn't changed), 
## then cacheSolve retrieves the inverse directly from the cache.

cacheSolve <- function(x, ...) { 
        ## Return a matrix that is the inverse of 'x' 
        inv <- x$getInverse() 
        
        if(!is.null(inv)) { 
                message("getting cached data")
                return(inv)
        }
        data <- x$get()
        inv <- solve(data, ...)
        x$setInverse(inv)
        
        inv
}


my_matrix <- makeCacheMatrix(matrix(1:4, 2, 2))

cacheSolve(my_matrix)

cacheSolve(my_matrix)

