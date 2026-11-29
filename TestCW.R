library(sf)
library(ggplot2)

## Convert to line
poly_line <- st_cast(polmult.df[7, "HRSZ"], "LINESTRING")

## Visualisation with arrows
ggplot() +
    geom_sf(data = poly_line, arrow = arrow(length = unit(0.3, "cm"), 
                                            type = "closed", 
                                            ends = "last"))

    geom_sf_label(data = st_cast(poly_line, "POINT"), aes(label = row.names(.))) +
    theme_minimal()

coords <- as.data.frame(st_coordinates(polmult.df[7, "HRSZ"]))

coords <- matrix(c(), ncol = 2, byrow = TRUE)

coords <- as.data.frame(coords)
names(coords) <- c("X","Y")
coords$L1 <- 1

library(dplyr)
segments <- coords %>%
  group_by(L1) %>%
  mutate(xend = lead(X), 
         yend = lead(Y)) %>%
  filter(!is.na(xend)) # Az utolsó pontot elhagyjuk, mivel az már visszazár az elsőhöz


ggplot() +
    geom_segment(data = segments,
                 aes(x = X, y = Y, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed")) +
    theme_minimal()

geom_sf(data = poly, fill = NA, color = "blue", alpha = 0.3)

library(lwgeom)
st_is_polygon_cw(polmult.df[2, "HRSZ"])
