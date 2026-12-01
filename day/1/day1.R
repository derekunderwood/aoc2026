data <- read.table("day/1/input.txt")
top3 <- head(sort(table(data$V1), decreasing = T), 3)

prod(as.numeric(names(top3)))

# Part 2
bot3 <- head(sort(table(data$V1), decreasing = F), 3)
prod(as.numeric(names(bot3)))
