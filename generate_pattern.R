
# Truchet Tiles: Black and White Pattern Study
# A generative geometry experiment using R and ggplot2

library(ggplot2)

# 1. Set the grid size
n <- 12

# 2. Create a square grid of tiles
tiles <- expand.grid(
  x = 0:(n - 1),
  y = 0:(n - 1)
)

# 3. Create a deliberate, symmetrical tile arrangement
center <- (n - 1) / 2

dx <- abs(tiles$x - center)
dy <- abs(tiles$y - center)

ring <- floor(pmax(dx, dy))

tiles$orientation <- (ring + floor((tiles$x + tiles$y) / 3)) %% 2

# 4. Generate the curved lines for each tile
make_tile <- function(x, y, orientation, id) {

  t <- seq(0, pi / 2, length.out = 40)

  if (orientation == 0) {
    centers <- list(
      c(x, y),
      c(x + 1, y + 1)
    )

    starts <- c(0, pi)

  } else {
    centers <- list(
      c(x + 1, y),
      c(x, y + 1)
    )

    starts <- c(pi / 2, 3 * pi / 2)
  }

  arcs <- lapply(1:2, function(j) {

    theta <- starts[j] + t

    data.frame(
      x = centers[[j]][1] + 0.5 * cos(theta),
      y = centers[[j]][2] + 0.5 * sin(theta),
      group = paste(id, j, sep = "_")
    )
  })

  do.call(rbind, arcs)
}

# 5. Build all the curves
curve_list <- lapply(
  seq_len(nrow(tiles)),
  function(i) {
    make_tile(
      tiles$x[i],
      tiles$y[i],
      tiles$orientation[i],
      i
    )
  }
)

curves <- do.call(rbind, curve_list)

# 6. Draw the black-and-white composition
p <- ggplot() +
  geom_path(
    data = curves,
    aes(x = x, y = y, group = group),
    color = "black",
    linewidth = 0.85,
    lineend = "round"
  ) +
  coord_equal(
    xlim = c(0, n),
    ylim = c(0, n),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    panel.background = element_rect(
      fill = "white",
      color = NA
    ),
    plot.margin = margin(15, 15, 15, 15)
  )

# 7. Display the pattern
print(p)

# 8. Save the generated image
ggsave(
  "truchet_pattern.png",
  plot = p,
  width = 8,
  height = 8,
  dpi = 300,
  bg = "white"
)
