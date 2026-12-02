#####################################################################
## Program Overview #################################################
##  Program defines two functions that work together to cache the 
##  inverse of a matrix and recall that cached inverse in instances 
##  where the matrix has not changed so as to minimize compute time. 
#####################################################################

#####################################################################
## FUNCTION 1: makeCacheMatrix ######################################
##  makeCacheMatrix creates an object that stores a matrix
##  and the inverse of that matrix.
#####################################################################

makeCacheMatrix <- function(x = matrix()) {
  cachedInverse <- NULL
  set <- function(y) {
    x <<- y
    cachedInverse <<- NULL
  }
  
  get <- function() x
  setInverse <- function(inverse) cachedInverse <<- inverse
  getInverse <- function() cachedInverse
  list(set = set, get = get,
       setInverse = setInverse,
       getInverse = getInverse)
}


#####################################################################
## FUNCTION 2: cacheSolve ###########################################
##  cacheSolve computes the inverse of the special "matrix" returned
##  by makeCacheMatrix above. If the inverse has already been 
##  calculated and the matrix has not changed, then function 
##  retrieves the inverse from the cache.
#####################################################################

cacheSolve <- function(x) {
        ## Return a matrix that is the inverse of 'x'
  
  cachedInverse <- x$getInverse()
  
  nullFL <- NULL
  
  if (is.null(cachedInverse)){
    nullFL=1
    mat.data=x$get()
    cachedInverse=solve(mat.data)
    }
  
  if (is.null(nullFL)){
    return(cachedInverse)
    }
  
  x$setInverse(cachedInverse)
  return(cachedInverse)
}
