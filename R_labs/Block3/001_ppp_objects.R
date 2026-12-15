# Spatial point processes: Working with planar point-pattern objects

library(spatstat)
library(sf)
library(ggplot2)


# 1. Build a point pattern from scratch ----------------------------------------

# Define the observation window before creating the points.
# owin() stores the region, not the event locations.
toy_win <- owin(xrange = c(0, 4), yrange = c(0, 3))
class(toy_win)
toy_win

# Generate 50 synthetic coordinate pairs inside the rectangle.
# x[i] and y[i] are the coordinates of the same event.
set.seed(1)
x <- runif(50, min = 0, max = 4)
y <- runif(50, min = 0, max = 3)

# ppp() combines the coordinates and the observation window.
toy <- ppp(x = x, y = y, window = toy_win)

toy
class(toy)            # "ppp": planar point pattern
npoints(toy)          # Number of events
Window(toy)          # The window stored in the object
marks(toy)           # NULL: no marks have been attached yet

plot(toy)
axis(1)
axis(2)

# density() calls density.ppp() if the argument is a ppp object
den1 <- density(toy)
summary(den1)
plot(den1, main = "Intensity")
contour(den1, add = TRUE) # contour plot


# Add one categorical and one continuous mark per event.
# The marks change; the coordinates and observation window do not.
set.seed(43)
marks(toy) <- data.frame(
  side = factor(ifelse(toy$x < 2, "Left", "Right")),
  value = rnorm(npoints(toy), mean = 10, sd = 2))

toy
head(marks(toy))
table(marks(toy)$side)     # Number of points on each side
summary(marks(toy)$value)  # Distribution of the continuous mark

toy_points <- data.frame(x = toy$x, y = toy$y, marks(toy))
head(toy_points)

ggplot(toy_points, aes(x, y, colour = side, size = value)) +
  geom_point(alpha = 0.85) +
  scale_colour_viridis_d(name = "Side", end = 0.85) +
  scale_size_continuous(name = "Value", range = c(2, 6)) +
  coord_fixed(
    xlim = toy_win$xrange,
    ylim = toy_win$yrange,
    expand = FALSE) +
  labs(title = "Point pattern with two marks", x = "x", y = "y") +
  theme_bw()

# The stored window is not the bounding box of the observed points.
rbind(window_x = toy_win$xrange, observed_x = range(toy$x))

rm(list = ls())

# 2. Inspect a real point pattern with numerical marks -------------------------

data("longleaf", package = "spatstat.data")
X <- longleaf
X
# Each point is a tree. Coordinates are in metres.
# The mark is diameter at breast height (dbh), in centimetres.
class(X)
npoints(X)
summary(X)

trees <- data.frame(x = X$x, y = X$y, dbh = marks(X))
head(trees)

# Inspect the survey window.
win <- Window(X)
class(win)                       # "owin": observation window
win
area.owin(win)                   # Surveyed area in square metres



# 3. Plot the tree locations and diameters -------------------------------------

# Both colour and symbol area represent dbh.
# Leave size unset in geom_point() so the mapping to dbh is used.
ggplot(trees, aes(x, y, colour = dbh, size = dbh)) +
  geom_point(alpha = 0.85) +
  scale_colour_viridis_c(name = "Diameter (cm)", end = 0.9) +
  scale_size_area(name = "Diameter (cm)", max_size = 5) +
  coord_fixed(xlim = win$xrange, ylim = win$yrange, expand = FALSE) +
  labs(title = "Longleaf pine diameters", x = "x (m)", y = "y (m)") +
  theme_bw()


# 4. Convert to sf and reconstruct the ppp -------------------------------------

# Keep the tree points and survey window in separate layers.
# These are local planar coordinates; do not assign an EPSG code.
trees_sf <- st_as_sf(trees, coords = c("x", "y"))
window_sf <- st_as_sf(win)

trees_sf
window_sf

# Rebuild the ppp using the same ingredients as in Section 1:
# coordinates, an observation window, and one mark per event.
# For GIS data, first put both layers in the same suitable projected CRS.
xy <- st_coordinates(trees_sf)

X_back <- ppp(
  x = xy[, "X"],
  y = xy[, "Y"],
  window = as.owin(window_sf),
  marks = trees_sf$dbh
)

X_back

# Check that the conversion preserved the coordinates, marks and area.
all(npoints(X_back) == npoints(X),
    identical(X_back$x, X$x),
    identical(X_back$y, X$y),
    identical(marks(X_back), marks(X)),
    isTRUE(all.equal(area.owin(Window(X_back)), area.owin(win))))

