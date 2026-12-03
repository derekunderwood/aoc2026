data <- readLines("day/3/input.txt")

# Coordinates of all #
m <- do.call(rbind, strsplit(data, ""))
p <- which(m == "#", arr.ind = TRUE)

# Count squares with sides parallel to the grid
sum(sapply(seq_len(nrow(p) - 1), function(i) {
  sum(sapply((i + 1):nrow(p), function(j) {
    d <- p[j, ] - p[i, ]
    d[1] > 0 && d[1] == d[2] &&
      m[p[i, 1], p[j, 2]] == "#" &&
      m[p[j, 1], p[i, 2]] == "#"
  }))
}))

# Part 2

count_squares <- function(x) {
  
  m <- do.call(rbind, strsplit(x, ""))
  m <- m == "#"
  
  nr <- nrow(m)
  nc <- ncol(m)
  
  p <- which(m, arr.ind = TRUE)
  n <- nrow(p)
  
  if (n < 4L) return(0L)
  
  count <- 0L
  
  for (i in seq_len(n)) {
    
    # All other points as potential adjacent corners
    dr <- p[, 1] - p[i, 1]
    dc <- p[, 2] - p[i, 2]
    
    # Rotate side vector 90 degrees
    r1 <- p[i, 1] - dc
    c1 <- p[i, 2] + dr
    
    r2 <- p[, 1] - dc
    c2 <- p[, 2] + dr
    
    # Check bounds
    valid <- (dr != 0 | dc != 0) &
      r1 >= 1 & r1 <= nr &
      c1 >= 1 & c1 <= nc &
      r2 >= 1 & r2 <= nr &
      c2 >= 1 & c2 <= nc
    
    idx <- which(valid)
    
    if (length(idx)) {
      
      # Direct matrix indexing
      found <- m[cbind(r1[idx], c1[idx])] &
        m[cbind(r2[idx], c2[idx])]
      
      count <- count + sum(found)
    }
  }
  
  count / 4
}

count_squares(data)
