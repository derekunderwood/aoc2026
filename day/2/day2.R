set <- c("r" = 0,
         "o" = 1,
         "y" = 2,
         "g" = 3,
         "b" = 4,
         "v" = 5)

program <- readLines("day/2/input.txt")
program <- unlist(strsplit(program, ''))

first_move <- which(names(set) == program[1])-1

collect <- c(first_move)

for (i in 1:(length(program) - 1)) {
  c_pos <- program[i]
  n_pos <- program[i + 1]
  
  # current set check
  c_set <- which(names(set) == c_pos)
  same_seq <- n_pos %in% names(set)[c_set:6]
  
  out <- ifelse(same_seq == F,
                which(names(set) == n_pos) - which(names(set) == c_pos) + 6,
                which(names(set) == n_pos) - which(names(set) == c_pos)
  )
  
  # adjustment for same color to color move
  out <- ifelse(out == 0, 6, out)
  
  collect <- c(collect, out)
}

sum(collect)

# Part 2

prog2 <- program
prog2 <- unlist(strsplit(prog2, ''))

custom_order <- c("r", "v", "b", "g", "y", "o")
idx <- order(match(prog2, custom_order))
# reorder
prog2 <-prog2[idx]

collect <- c(6) # first move

for (i in 1:(length(prog2) - 1)) {
  c_pos <- prog2[i]
  n_pos <- prog2[i + 1]
  
  # current set check
  c_set <- which(names(set) == c_pos)
  same_seq <- n_pos %in% names(set)[c_set:6]
  
  out <- ifelse(same_seq == F,
                which(names(set) == n_pos) - which(names(set) == c_pos) + 6,
                which(names(set) == n_pos) - which(names(set) == c_pos)
  )
  
  # adjustment for same color to color move
  out <- ifelse(out == 0, 6, out)
  
  collect <- c(collect, out)
}

sum(collect)
