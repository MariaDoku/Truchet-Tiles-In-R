
# Truchet Tiles in R
# Exploring geometric patterns

# Install ggplot2 if needed
# install.packages("ggplot2")

library(ggplot2)

# Set grid size
n <- 10

# Create tile positions
tiles <- expand.grid(
  x = 1:n,
  y = 1:n
)

# Randomly assign tile orientations
set.seed(42)

tiles$orientation <- sample(
  c(0, 1),
  nrow(tiles),
  replace = TRUE
)

# Create the plot
ggplot(tiles, aes(x = x, y = y)) +
  geom_tile(
    fill = "white",
    color = "gray80"
  ) +
  coord_equal() +
  theme_void() +
  labs(
    title = "Truchet Tiles"
  )
