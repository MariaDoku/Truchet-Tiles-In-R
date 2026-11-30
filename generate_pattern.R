
# Generate a simple Truchet tile pattern

library(ggplot2)

# Set grid dimensions
n <- 10

# Create grid positions
tiles <- expand.grid(
  x = 1:n,
  y = 1:n
)

# Assign random orientations
set.seed(42)

tiles$orientation <- sample(
  c(0, 1),
  nrow(tiles),
  replace = TRUE
)

# Define tile curves
make_tile <- function(x, y, orientation) {

  t <- seq(0, pi / 2, length.out = 40)

  if (orientation == 0) {
    data.frame(
      x = c(x + 0.5 * cos(t),
            x + 1 - 0.5 * cos(t)),
      y = c(y + 0.5 * sin(t),
            y + 1 - 0.5 * sin(t))
    )
  } else {
    data.frame(
      x = c(x + 0.5 * cos(t),
            x + 1 - 0.5 * cos(t)),
      y = c(y + 1 - 0.5 * sin(t),
            y + 0.5 * sin(t))
    )
  }
}

# Draw tile patterns
curves <- do.call(
  rbind,
  lapply(seq_len(nrow(tiles)), function(i) {
    make_tile(
      tiles$x[i],
      tiles$y[i],
      tiles$orientation[i]
    )
  })
)

# Add curve identifiers
curves$group <- rep(
  seq_len(nrow(tiles)),
  each = 80
)

# Create artwork
artwork <- ggplot() +
  geom_path(
    data = curves,
    aes(x = x, y = y, group = group),
    color = "black",
    linewidth = 0.7
  ) +
  coord_equal() +
  theme_void() +
  theme(
    plot.background = element_rect(
      fill = "white",
      color = NA
    )
  )

print(artwork)
