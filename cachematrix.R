## Put comments here that give an overall description of what your functions do
#As I am new to R, I try to understand the functions step by step, so each code line has its own step by step description

#Matrix inversion is usually a costly computation and there may be some benefit to caching the inverse of a matrix rather than compute it repeatedly. 
#Here is a pair of functions that cache the inverse of a matrix:

## Write a short comment describing this function:
#creates a special matrix object that stores a matrix and its inverse.
#provides functions to set and retrieve the matrix, as well as to  store and retrieve its inverse
#if the matrix is changed, then cached inverse is cleared.

makeCacheMatrix <- function(x = matrix()) { #"makeCacheMatrix" = name of function, "function()" = create function, "x" = matrix that we give to function
  m <- NULL #create variable "m" to store the inverse of our matrix
  
  set <- function(y) { #create a function called "set" that accepts a new matrix called "y"
    x <<- y #replaces the original "x" matrix with the new matrix "y"
    m <<- NULL #clear the cache
  }
  
  get <- function() x #returns the current matrix
  
  setsolve <- function(solve) m <<- solve #function stores the calculated inverse of our matrix in "m" created above
  
  getsolve <- function() m #function retrieves the inverse from the cache; If we haven't calculated the inverse yet, it returns "NULL".
  
  list(set = set, #replaces the original matrix
       get = get, #retrieves the matrix
       setsolve = setsolve, #stores the inverse
       getsolve = getsolve) #retrieves the inverse from cache
}


## Write a short comment describing this function:
#calculates the inverse of the special matrix created by "makeCacheMatrix()"
#checks whether the inverse is already cached: if YES > return cached result ; if NOT > calculate inverse, store in cache and return result.

cacheSolve <- function(x, ...) { #"cacheSolve" = name of function, "function()" = create function, "x" = matrix created by "makeCacheMatrix()"
        ## Return a matrix that is the inverse of 'x'
  m <- x$getsolve() #retrieve the inverse if it has already been calculated > if inverse has not been calculated before "m = NULL", if inverse was calculated "m = cashed result"
  
  if (!is.null(m)) { #check whether the inverse exists > "!is.null(m) = Is the cache NOT empty?"
    #option 1
    message("getting cached data") #IF the cache is not empty display message "getting cached data"
    return(m) #returns the cached inverse and stops the function
  }
  #option 2
  data <- x$get() #IF the cache is empty > calculate the inverse
  
  m <- solve(data, ...) #calculates the inverse of matrix 
  
  x$setsolve(m) #stores the calculated inverse in the cache
  
  m  #returns the calculated inverse
}

# How to use?
# 1. Create a matrix (e.g. "myMatrix <- matrix(c(1, 2, 3, 4), nrow = 2)")
# 2. Define makeCacheMatrix() by running code lines 12-30
# 3. Define cacheSolve() by running code lines 37-54
# 4. Create the special matrix object by using "makeCacheMatrix()" (e.g. "specialMatrix <- makeCacheMatrix(myMatrix)")
# 5. Optional - Check whether the cache is empty (e.g. "specialMatrix$getsolve()" - it should return "Null" as we still did not calculate inverse)
# 6. Calculate the inverse for the first time by using "cacheSolve()" (e.g. "cacheSolve(specialMatrix)")
# 7. optional - Calculate the inverse for the second time by using "cacheSolve()" to retrieve cashed solution (e.g. "cacheSolve(specialMatrix)" which outputs "getting cached data" followed by the result) :D
