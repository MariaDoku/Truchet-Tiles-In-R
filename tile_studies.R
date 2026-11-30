
# Truchet Tiles in R
# First experiment: creating a tile grid

# Load library
library(ggplot2)

# Grid dimensions
n <- 10

# Create grid
tiles <- expand.grid(
  x = 1:n,
  y = 1:n
)

# Random tile orientations
set.seed(42)

tiles$orientation <- sample(
  c(0, 1),
  nrow(tiles),
  replace = TRUE
)

# Display grid
ggplot(tiles, aes(x = x, y = y)) +
  geom_tile(
    fill = "white",
    color = "black",
    linewidth = 0.5
  ) +
  coord_equal() +
  theme_void() +
  labs(title = "Truchet Tiles")
