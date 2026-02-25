#makeCasheMatrix
makeCacheMatrix <- function(x = matrix()) {
    # Initialize the inverse property
    inv <- NULL
    
    # Method to set the matrix
    set <- function(y) {
        x <<- y
        inv <<- NULL  # Reset inverse when matrix changes
    }
    
    # Method to get the matrix
    get <- function() {
        x
    }
    
    # Method to set the inverse
    setInverse <- function(inverse) {
        inv <<- inverse
    }
    
    # Method to get the inverse
    getInverse <- function() {
        inv
    }
    
    # Return a list of all methods
    list(set = set,
         get = get,
         setInverse = setInverse,
         getInverse = getInverse)
}


#cacheSolve
cacheSolve <- function(x, ...) {
    ## Return a matrix that is the inverse of 'x'
    
    # Try to get the cached inverse
    inv <- x$getInverse()
    
    # If inverse is already calculated, return it
    if(!is.null(inv)) {
        message("getting cached data")
        return(inv)
    }
    
    # Otherwise, get the matrix
    data <- x$get()
    
    # Calculate the inverse using solve()
    inv <- solve(data, ...)
    
    # Cache the inverse
    x$setInverse(inv)
    
    # Return the inverse
    inv
}

#How to Use the Functions
# Create a square invertible matrix
my_matrix <- matrix(c(4, 3, 3, 2), nrow = 2)

# Create the special matrix object
cached_matrix <- makeCacheMatrix(my_matrix)

# Calculate the inverse (first time - computes)
cacheSolve(cached_matrix)

# Get the inverse again (second time - retrieves from cache)
cacheSolve(cached_matrix)