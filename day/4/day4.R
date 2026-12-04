input <- readLines("day/4/input.txt")

min_instructions <- function(barcode) {
  x <- strsplit(barcode, "")[[1]]
  
  for (k in seq_along(x)) {
    groups <- (seq_along(x) - 1) %% k
    
    valid <- sapply(split(x, groups), function(z) {
      length(unique(z[z != "?"])) <= 1
    })
    
    if (all(valid)) return(k)
  }
}

sum(sapply(input[1:length(input)], min_instructions))

# Part 2

input2 <- paste(input, collapse = "")

min_instructions(input2)
