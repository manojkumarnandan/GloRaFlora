# GRFDB: Global Railway Flora Database
# Figure 1 (map of records and stations) and Figure 6 (studies over time)

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(sf)
library(patchwork)

sf_use_s2(FALSE)
dir.create("figures", showWarnings = FALSE)
file <- "data/GRFDB.xlsx"
ref_key <- function(x) substr(tolower(gsub("[^A-Za-z0-9]", "", x)), 1, 40)


df <- read_excel(file, sheet = "Final file", .name_repair = "minimal")
df <- df[, 1:35]
names(df) <- str_squish(names(df))

df1 <- df %>%
  pivot_longer(7:35, names_to = "country", values_to = "presence") %>%
  filter(presence == 1) %>%
  mutate(country = recode(country,
                          "switzerland" = "Switzerland",
                          "CzechRepublic" = "Czechia",
                          "Bangaladesh" = "Bangladesh")) %>%
  distinct(`Binomial name`, country)

# number of taxa per country
df2 <- df1 %>% count(country, name = "n_taxa")

# studies and publication year
df3 <- read_excel(file, sheet = "No. of Publication year wise")
names(df3) <- str_squish(names(df3))
df3 <- df3 %>%
  select(country = Country, year = Year, reference = References) %>%
  filter(!is.na(reference)) %>%
  mutate(year = as.integer(year)) %>%
  separate_rows(country, sep = ",\\s*") %>%
  mutate(country = str_to_title(str_squish(country)),
         country = recode(country,
                          "Bangaladesh" = "Bangladesh",
                          "Czech Republic" = "Czechia",
                          "Great Britain" = "United Kingdom",
                          "Bosnia And Herzegovina" = "Bosnia and Herzegovina")) %>%
  distinct(reference, country, .keep_all = TRUE)

df4 <- read_excel(file, sheet = "Draft Coordinates")
names(df4) <- c("country", "lat", "lon", "station", "reference")
df4 <- df4 %>%
  filter(!is.na(country)) %>%
  mutate(lat = suppressWarnings(as.numeric(lat)),
         lon = suppressWarnings(as.numeric(lon)),
         country = recode(str_squish(country),
                          "Bangaladesh" = "Bangladesh",
                          "Czech Republic" = "Czechia",
                          "Great Britain" = "United Kingdom"),
         station = str_squish(station))

# Fix an issue...
df4$lon[which(df4$station == "Braunschweig Nord (Nordbahnhof) railway station" &
                abs(df4$lon - 0.5297) < 0.001)] <- 10.5297

df4 <- df4 %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  distinct(country, lat = round(lat, 4), lon = round(lon, 4), .keep_all = TRUE)

df5 <- df3 %>%
  mutate(key = ref_key(reference)) %>%
  group_by(key) %>%
  summarise(year = min(year, na.rm = TRUE))

df4 <- df4 %>%
  mutate(key = ref_key(reference)) %>%
  left_join(df5, by = "key")

nrow(df4)       
sum(is.na(df4$year))


#### Maps ####

iso <- c("Netherlands" = "NLD", "Switzerland" = "CHE", "Latvia" = "LVA", "France" = "FRA",
         "Hungary" = "HUN", "Romania" = "ROU", "Czechia" = "CZE", "Italy" = "ITA",
         "Namibia" = "NAM", "Russia" = "RUS", "Greece" = "GRC", "Sri Lanka" = "LKA",
         "Nigeria" = "NGA", "Pakistan" = "PAK", "Japan" = "JPN", "Egypt" = "EGY",
         "Ukraine" = "UKR", "Germany" = "DEU", "Slovakia" = "SVK", "Bangladesh" = "BGD",
         "Turkey" = "TUR", "Bosnia and Herzegovina" = "BIH", "Croatia" = "HRV",
         "China" = "CHN", "Poland" = "POL", "Finland" = "FIN", "United Kingdom" = "GBR",
         "Austria" = "AUT", "India" = "IND")
df2$iso3 <- iso[df2$country]

world <- st_read("data/ne_countries_110m.geojson", quiet = TRUE) %>%
  filter(CONTINENT != "Antarctica") %>%
  select(iso3 = ISO_A3_EH) %>%
  st_make_valid()

# India boundary from the district layer
unzip("data/IND_DIST.kmz", exdir = tempdir())
india <- st_read(file.path(tempdir(), "doc.kml"), quiet = TRUE) %>%
  st_zm() %>%
  st_make_valid() %>%
  st_transform(7755) %>%
  st_buffer(50) %>%
  st_union() %>%
  st_simplify(dTolerance = 2000) %>%
  st_cast("POLYGON")
india <- st_sfc(lapply(india, function(x) st_polygon(x[1])), crs = 7755) %>%
  st_union() %>%
  st_transform(4326) %>%
  st_make_valid()

geom <- st_geometry(world)
for (i in seq_along(geom)) {
  if (world$iso3[i] == "IND") {
    geom[[i]] <- india[[1]]
  } else if (st_intersects(geom[i], india, sparse = FALSE)[1, 1]) {
    geom[[i]] <- st_difference(geom[i], india)[[1]]
  }
}
world <- st_set_geometry(world, st_sfc(geom, crs = 4326))

# metropolitan France only
fra <- st_crop(world[world$iso3 == "FRA", ],
               st_bbox(c(xmin = -10, ymin = 35, xmax = 15, ymax = 55), crs = st_crs(4326)))
world <- rbind(world[world$iso3 != "FRA", ], fra)

world <- world %>%
  left_join(select(df2, iso3, n_taxa), by = "iso3") %>%
  mutate(class = cut(n_taxa, c(0, 20, 50, 100, 250, 500, Inf), right = FALSE,
                     labels = c("1-19", "20-49", "50-99", "100-249", "250-499", "500+")))

sum(!is.na(world$n_taxa))   # should be 29

crs1 <- "+proj=eqearth +lon_0=0 +datum=WGS84 +units=m +no_defs"
crs2 <- 3035

pts <- st_as_sf(df4, coords = c("lon", "lat"), crs = 4326)

grid <- st_graticule(lat = seq(-60, 90, 30), lon = seq(-180, 180, 60)) %>% st_transform(crs1)
globe <- st_sfc(st_polygon(list(cbind(c(rep(-180, 181), rep(180, 181), -180),
                                      c(-90:90, 90:-90, -90)))), crs = 4326) %>%
  st_transform(crs1)

cols <- rev(viridisLite::mako(8))[2:7]

p1 <- ggplot() +
  geom_sf(data = globe, fill = "white", colour = "grey75", linewidth = 0.2) +
  geom_sf(data = grid, colour = "grey92", linewidth = 0.15) +
  geom_sf(data = st_transform(world, crs1), aes(fill = class), colour = NA) +
  geom_sf(data = st_transform(pts, crs1), shape = 21, size = 0.75, stroke = 0.25,
          fill = "white", colour = "grey10") +
  scale_fill_manual(values = cols, na.value = "grey93", drop = FALSE,
                    breaks = levels(world$class), name = "Taxa recorded on railways",
                    guide = guide_legend(nrow = 1, title.position = "top",
                                         label.position = "bottom",
                                         keywidth = unit(9.5, "mm"),
                                         keyheight = unit(2, "mm"))) +
  coord_sf(crs = crs1, expand = FALSE, ylim = c(-6.3e6, 8.4e6), datum = NA) +
  theme_void(base_size = 7) +
  theme(legend.position = c(0.02, 0.06),
        legend.justification = c(0, 0),
        legend.text = element_text(size = 6),
        legend.title = element_text(size = 6.5))

# Europe
box <- st_bbox(c(xmin = 2.6e6, ymin = 1.55e6, xmax = 7.75e6, ymax = 4.62e6), crs = st_crs(crs2))

eu <- st_read("data/ne_countries_50m.geojson", quiet = TRUE) %>%
  select(iso3 = ISO_A3_EH) %>%
  st_make_valid() %>%
  st_crop(st_bbox(c(xmin = -25, ymin = 25, xmax = 60, ymax = 72), crs = st_crs(4326))) %>%
  mutate(rec = iso3 %in% df2$iso3) %>%
  st_transform(crs2) %>%
  st_crop(box)

p2 <- ggplot() +
  geom_sf(data = eu, fill = ifelse(eu$rec, "grey82", "grey93"), colour = NA) +
  geom_sf(data = st_transform(pts, crs2) %>% arrange(year), aes(fill = year),
          shape = 21, size = 1.05, stroke = 0.15, colour = "grey15") +
  scale_fill_viridis_c(option = "plasma", end = 0.92, name = "Study year",
                       breaks = c(1970, 1990, 2010, 2025),
                       guide = guide_colourbar(title.position = "top",
                                               barwidth = unit(22, "mm"),
                                               barheight = unit(1.6, "mm"))) +
  coord_sf(crs = crs2, xlim = box[c(1, 3)], ylim = box[c(2, 4)], expand = FALSE, datum = NA) +
  theme_void(base_size = 7) +
  theme(legend.position = c(0.02, 0.98),
        legend.justification = c(0, 1),
        legend.direction = "horizontal",
        legend.background = element_rect(fill = "white", colour = NA),
        legend.text = element_text(size = 6),
        legend.title = element_text(size = 6.5),
        panel.border = element_rect(fill = NA, colour = "grey70", linewidth = 0.25))

# stations per 5 degree latitude band
df6 <- df4 %>%
  mutate(band = cut(lat, seq(-30, 70, 5), right = FALSE)) %>%
  count(band, .drop = FALSE) %>%
  mutate(lat = seq(-27.5, 67.5, 5)[as.integer(band)])

p3 <- ggplot(df6, aes(x = n, y = lat)) +
  geom_col(orientation = "y", width = 4.2, fill = "grey35") +
  scale_y_continuous(breaks = seq(-20, 60, 20), labels = function(x) paste0(x, "°"),
                     limits = c(-30, 70), expand = c(0, 0)) +
  scale_x_continuous(breaks = c(0, 40, 80), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Stations", y = "Latitude") +
  theme_classic(base_size = 7) +
  theme(panel.grid.major.x = element_line(colour = "grey88", linewidth = 0.25))

fig1 <- p1 / (p2 + p3 + plot_layout(widths = c(1, 0.16))) +
  plot_layout(heights = c(0.92, 1)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 8))

ggsave("figures/Fig1.pdf", fig1, width = 183, height = 165, units = "mm")
ggsave("figures/Fig1.png", fig1, width = 183, height = 165, units = "mm", dpi = 600, bg = "white")


#### Studies over time ####

region <- c("Finland" = "Northern Europe", "Latvia" = "Northern Europe",
            "United Kingdom" = "Northern Europe",
            "Netherlands" = "Western & Central Europe", "France" = "Western & Central Europe",
            "Germany" = "Western & Central Europe", "Switzerland" = "Western & Central Europe",
            "Austria" = "Western & Central Europe", "Czechia" = "Western & Central Europe",
            "Slovakia" = "Western & Central Europe", "Poland" = "Western & Central Europe",
            "Hungary" = "Western & Central Europe",
            "Italy" = "Southern & SE Europe, Türkiye", "Greece" = "Southern & SE Europe, Türkiye",
            "Croatia" = "Southern & SE Europe, Türkiye",
            "Bosnia and Herzegovina" = "Southern & SE Europe, Türkiye",
            "Romania" = "Southern & SE Europe, Türkiye", "Turkey" = "Southern & SE Europe, Türkiye",
            "Ukraine" = "Eastern Europe & Russia", "Russia" = "Eastern Europe & Russia",
            "Egypt" = "Africa", "Nigeria" = "Africa", "Namibia" = "Africa",
            "India" = "South & East Asia", "Pakistan" = "South & East Asia",
            "Bangladesh" = "South & East Asia", "Sri Lanka" = "South & East Asia",
            "China" = "South & East Asia", "Japan" = "South & East Asia")

cols2 <- c("Northern Europe" = "#56B4E9", "Western & Central Europe" = "#0072B2",
           "Eastern Europe & Russia" = "#009E73", "Southern & SE Europe, Türkiye" = "#CC79A7",
           "Africa" = "#AA7700", "South & East Asia" = "#882255")

years <- 1965:2026

df7 <- df3 %>%
  mutate(region = factor(region[country], levels = names(cols2))) %>%
  distinct(reference, year, region) %>%
  count(region, year) %>%
  complete(region, year = years, fill = list(n = 0)) %>%
  arrange(region, year) %>%
  group_by(region) %>%
  mutate(cum = cumsum(n)) %>%
  ungroup()

df8 <- df3 %>%
  distinct(reference, year) %>%
  count(year) %>%
  complete(year = years, fill = list(n = 0)) %>%
  arrange(year) %>%
  mutate(cum = cumsum(n))

med <- median(distinct(df3, reference, year)$year)
med

df9 <- df7 %>%
  filter(year == max(years)) %>%
  arrange(cum) %>%
  mutate(y = cum)
for (i in 2:nrow(df9)) df9$y[i] <- max(df9$y[i], df9$y[i - 1] + 4.2)
total <- max(df8$cum)

fig6 <- ggplot() +
  geom_vline(xintercept = med, linetype = "22", colour = "grey60", linewidth = 0.25) +
  annotate("text", x = med - 0.8, y = total - 2,
           label = paste0("Half of studies\npublished after ", med),
           hjust = 1, vjust = 1, size = 5.5 / .pt, colour = "grey35", lineheight = 0.9) +
  geom_step(data = df8, aes(year, cum), colour = "grey15", linewidth = 0.55) +
  geom_step(data = df7, aes(year, cum, colour = region), linewidth = 0.45) +
  geom_segment(data = df9, aes(x = 2026.3, xend = 2027.3, y = cum, yend = y, colour = region),
               linewidth = 0.6) +
  geom_text(data = df9, aes(x = 2027.6, y = y, label = paste0(region, " (", cum, ")")),
            hjust = 0, size = 5.5 / .pt, colour = "grey15") +
  annotate("text", x = 2027.6, y = total, label = paste0("All studies (", total, ")"),
           hjust = 0, size = 5.5 / .pt, fontface = "bold", colour = "grey15") +
  scale_colour_manual(values = cols2, guide = "none") +
  scale_x_continuous(breaks = seq(1970, 2020, 10), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.04))) +
  coord_cartesian(xlim = c(1965, 2026.5), clip = "off") +
  labs(x = "Publication year", y = "Cumulative source studies (n)") +
  theme_classic(base_size = 7) +
  theme(panel.grid.major.y = element_line(colour = "grey88", linewidth = 0.25),
        plot.margin = margin(4, 112, 4, 4))

ggsave("figures/Fig6.pdf", fig6, width = 120, height = 70, units = "mm")
ggsave("figures/Fig6.png", fig6, width = 120, height = 70, units = "mm", dpi = 600, bg = "white")
