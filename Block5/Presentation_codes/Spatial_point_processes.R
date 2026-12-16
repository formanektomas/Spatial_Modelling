library(spatstat)

#-------------------------------------------------------------------------------

data(swedishpines)
X <- swedishpines
plot(X) 
axis(1) 
axis(2)
summary(X)

# density() calls density.ppp() if the argument is a ppp object
den <- density(x = X, sigma = 10)
summary(den)
plot(den, main = "Intensity")
contour(den, add = TRUE) # contour plot

#-------------------------------------------------------------------------------

clmfires

#-------------------------------------------------------------------------------

plot(longleaf)
axis(1)
axis(2)

library(ggplot2)
library(patchwork)

trees <- data.frame(
  x = longleaf$x,
  y = longleaf$y,
  dbh = spatstat.geom::marks(longleaf)
)

win <- spatstat.geom::Window(longleaf)

ggplot(trees, aes(x, y, colour = dbh, size = dbh)) +
  geom_point() +
  scale_colour_viridis_c(name = "Diameter (cm)", end = 0.9) +
  scale_size_area(name = "Diameter (cm)", max_size = 5) +
  coord_fixed(xlim = win$xrange, ylim = win$yrange, expand = FALSE) +
  labs(title = "Longleaf pine diameters", x = "Easting (m)", y = "Northing (m)") +
  theme_bw()

rm(list=ls())
#-------------------------------------------------------------------------------

data("swedishpines", package = "spatstat.data")

# Rescale the original coordinates from decimetres to metres
X <- rescale(swedishpines)

X

# Kernel intensity estimates using three bandwidths
den1 <- density(X, sigma = 0.5, edge = TRUE, kernel = "quartic")
den2 <- density(X, sigma = 1,   edge = TRUE, kernel = "quartic")
den3 <- density(X, sigma = 2,   edge = TRUE, kernel = "quartic")

# Convert spatstat pixel images to data frames
df1 <- as.data.frame(den1)
df2 <- as.data.frame(den2)
df3 <- as.data.frame(den3)

df1$Bandwidth <- "sigma = 0.5"
df2$Bandwidth <- "sigma = 1"
df3$Bandwidth <- "sigma = 2"

den_all <- rbind(df1, df2, df3)

den_all$Bandwidth <- factor(
  den_all$Bandwidth,
  levels = c("sigma = 0.5", "sigma = 1", "sigma = 2")
)

points_df <- data.frame(x = X$x, y = X$y)

# Compare intensity surfaces using a common colour scale
p_bandwidth <- ggplot(den_all, aes(x, y)) +
  geom_raster(aes(fill = value)) +
  geom_point(
    data = points_df,
    aes(x, y),
    colour = "white",
    size = 0.9
  ) +
  facet_wrap(~ Bandwidth, nrow = 1) +
  scale_fill_viridis_c(name = "Trees per m²") +
  coord_fixed(expand = FALSE) +
  labs(
    title = "Kernel intensity estimates: Different bandwidths",
    x = "x (m)",
    y = "y (m)"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "bottom")

p_bandwidth


# Two cross-validation approaches
tau_D <- bw.diggle(X, kernel = "quartic") # uses cross validation
tau_P <- bw.ppl(X, kernel = "quartic") # uses likelihood cross validation

tau_D
tau_P

sigma <- c(0.5, 1, 2)
sqrt(8) * sigma

#-------------------------------------------------------------------------------

rm(list = ls())
tau <- 1

# Observation window: [0, 4] x [0, 4]
grid <- expand.grid(
  x = seq(-1, 5, length.out = 250),
  y = seq(-1, 5, length.out = 250)
)

# Two kernel centres: interior and boundary
interior <- grid
boundary <- grid

interior$d2 <- (interior$x - 2)^2 + (interior$y - 2)^2
boundary$d2 <- (boundary$x - 0)^2 + (boundary$y - 2)^2

# Quartic kernel weights
interior$weight <- 3 / (pi * tau^2) *
  pmax(1 - interior$d2 / tau^2, 0)^2

boundary$weight <- 3 / (pi * tau^2) *
  pmax(1 - boundary$d2 / tau^2, 0)^2

interior$Location <- "Interior location"
boundary$Location <- "Boundary location"

kernel_df <- rbind(interior, boundary)

centres <- data.frame(
  x = c(2, 0),
  y = c(2, 2),
  Location = c("Interior location", "Boundary location")
)

p_edge <- ggplot(kernel_df, aes(x, y)) +
  geom_raster(aes(fill = weight)) +
  annotate(
    "rect",
    xmin = 0, xmax = 4,
    ymin = 0, ymax = 4,
    fill = NA,
    colour = "white",
    linewidth = 1
  ) +
  geom_point(
    data = centres,
    aes(x, y),
    colour = "red",
    size = 3
  ) +
  facet_wrap(~ Location) +
  scale_fill_viridis_c(name = "Kernel weight") +
  coord_fixed(expand = FALSE) +
  labs(
    title = "Kernel mass and the observation window",
    x = "x",
    y = "y"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "bottom")

p_edge


#-------------------------------------------------------------------------------

data("swedishpines", package = "spatstat.data")

# Rescale the original coordinates from decimetres to metres
X <- rescale(swedishpines)

points_df <- data.frame(x = X$x, y = X$y)

# Use the same data and bandwidth in both estimates
den_uncorrected <- density(X, sigma = 1, edge = FALSE)
den_corrected   <- density(X, sigma = 1, edge = TRUE)

df_uncorrected <- as.data.frame(den_uncorrected)
df_corrected   <- as.data.frame(den_corrected)

df_uncorrected$Method <- "Without edge correction"
df_corrected$Method   <- "With edge correction"

edge_df <- rbind(df_uncorrected, df_corrected)

edge_df$Method <- factor(
  edge_df$Method,
  levels = c("Without edge correction", "With edge correction")
)

p_edge_empirical <- ggplot(edge_df, aes(x, y)) +
  geom_raster(aes(fill = value)) +
  geom_point(
    data = points_df,
    aes(x, y),
    colour = "white",
    size = 0.9
  ) +
  facet_wrap(~ Method) +
  scale_fill_viridis_c(name = "Trees per m²") +
  coord_fixed(expand = FALSE) +
  labs(
    title = "Swedish pines: Effect of edge correction",
    x = "x (m)",
    y = "y (m)"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "bottom")

p_edge_empirical

#-------------------------------------------------------------------------------

rm(list = ls())
data("chorley", package = "spatstat.data")
chorley

# Inspect event types: larynx = cases; lung = controls
type_labels <- factor(
  marks(chorley),
  levels = c("larynx", "lung"),
  labels = c("Cases", "Controls")
)
table(type_labels)

# Separate the two point patterns
patterns <- split(chorley)
cases <- patterns[["larynx"]]
controls <- patterns[["lung"]]
n1 <- npoints(cases)
n0 <- npoints(controls)
n1
n0

# Observation window as a polygon
window_sf <- sf::st_as_sf(Window(chorley))

# Point locations and categorical marks
chorley_df <- data.frame(
  x = chorley$x,
  y = chorley$y,
  Type = type_labels
)

p_chorley <- ggplot() +
  geom_sf(
    data = window_sf,
    fill = "grey98",
    colour = "grey40"
  ) +
  geom_point(
    data = chorley_df,
    aes(x, y, colour = Type),
    size = 1.2,
    alpha = 0.8
  ) +
  facet_wrap(~ Type) +
  scale_colour_viridis_d(name = "Type", end = 0.85) +
  labs(
    title = "Observed locations",
    x = "Easting (km)",
    y = "Northing (km)"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5))

p_chorley

# Common Gaussian smoothing bandwidth of 1 km
# Same bandwidth for illustration and comparability
den_cases <- density(
  cases,
  sigma = 1,
  edge = TRUE
)
den_controls <- density(
  controls,
  sigma = 1,
  edge = TRUE
)

# Count-normalized relative intensity estimator
alpha_hat <- n1 / n0
R_hat <- den_cases / (alpha_hat * den_controls)

# Log-transformed relative intensity
log_R_hat <- log(R_hat)

df_cases <- as.data.frame(den_cases)
df_controls <- as.data.frame(den_controls)
df_cases$Type <- "Cases"
df_controls$Type <- "Controls"
intensities <- rbind(df_cases, df_controls)

x_limits <- range(intensities$x, na.rm = TRUE)
y_limits <- range(intensities$y, na.rm = TRUE)

maps <- lapply(c("Cases", "Controls"), function(type) {
  ggplot(subset(intensities, Type == type), aes(x, y, fill = value)) +
    geom_raster() +
    scale_fill_viridis_c(name = "Events per km²", na.value = "white") +
    coord_fixed(xlim = x_limits, ylim = y_limits, expand = FALSE) +
    labs(title = type, x = "Easting (km)", y = "Northing (km)") +
    theme_bw() +
    theme(
      legend.position = "bottom",
      plot.title = element_text(hjust = 0.5)
    )
})

p_absolute <- patchwork::wrap_plots(maps, nrow = 1, guides = "keep") +
  patchwork::plot_annotation(
    title = "Absolute intensity estimates",
    subtitle = "Each panel has its own colour scale",
    theme = theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      plot.title.position = "plot"
    )
  )

p_absolute

df_R <- as.data.frame(R_hat)

p_relative <- ggplot(df_R, aes(x, y)) +
  geom_raster(aes(fill = value)) +
  geom_contour(
    aes(z = value),
    breaks = 1,
    colour = "white",
    linewidth = 0.7
  ) +
  scale_fill_viridis_c(
    name = "Relative \nintensity",
    na.value = "white"
  ) +
  coord_fixed(expand = FALSE) +
  labs(
    title = "Estimated relative intensity",
    subtitle = "White contour: relative intensity = 1",
    x = "Easting (km)",
    y = "Northing (km)"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

p_relative

df_log_R <- as.data.frame(log_R_hat)

p_log_relative <- ggplot(df_log_R, aes(x, y)) +
  geom_raster(aes(fill = value)) +
  geom_contour(
    aes(z = value),
    breaks = 0,
    colour = "grey30",
    linewidth = 0.7
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    name = "Log relative \nintensity",
    na.value = "grey95"
  ) +
  coord_fixed(expand = FALSE) +
  labs(
    title = "Log-relative intensity",
    x = "Easting (km)",
    y = "Northing (km)"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5))

p_log_relative

p_relative_combined <- patchwork::wrap_plots(
  p_relative, p_log_relative,
  nrow = 1,
  guides = "keep"
) +
  patchwork::plot_annotation(
    title = "Relative intensity estimates",
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5),
      plot.title.position = "plot"
    )
  )

p_relative_combined
