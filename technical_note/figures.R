# Figures for the technical note. Run from the project root, after data/build_data.R.
suppressPackageStartupMessages({ library(ggplot2); library(dplyr); library(jsonlite) })
e <- read.csv("data/emissions_by_zip.csv", colClasses = c(zip = "character"))
theme_set(theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank()))

s <- e %>% group_by(category) %>% summarise(kg = sum(kg_total)) %>% mutate(share = kg / sum(kg) * 100)
ggsave("technical_note/category_shares.png", width = 6.5, height = 2.8, dpi = 220, bg = "white",
  ggplot(s, aes(share, reorder(category, share))) + geom_col(fill = "#33638a", width = .65) +
    geom_text(aes(label = sprintf("%.1f%%", share)), hjust = -.15) +
    scale_x_continuous(limits = c(0, 38)) + labs(x = "Share of estimated emissions (%)", y = NULL))

z <- e %>% group_by(zip) %>% summarise(kg = sum(kg_pc))
g <- read_json("data/zips.geojson")
poly <- bind_rows(lapply(g$features, function(f) bind_rows(lapply(seq_along(f$geometry$coordinates), function(i) {
  r <- f$geometry$coordinates[[i]][[1]]
  tibble(zip = f$properties$zip, part = paste(f$properties$zip, i), x = sapply(r, `[[`, 1), y = sapply(r, `[[`, 2))
})))) %>% left_join(z, by = "zip")
lab <- poly %>% group_by(zip) %>% summarise(x = mean(range(x)), y = mean(range(y)), kg = first(kg))
lab[lab$zip == "94705", c("x", "y")] <- list(-122.236, 37.860)
lab[lab$zip == "94704", c("x", "y")] <- list(-122.260, 37.8665)
lab[lab$zip == "94703", "y"] <- 37.861
lab[lab$zip == "94702", "y"] <- 37.868
lab[lab$zip == "94709", "y"] <- 37.8785
lab[lab$zip == "94710", "x"] <- -122.299
ggsave("technical_note/choropleth.png", width = 6.5, height = 5.4, dpi = 220, bg = "white",
  ggplot(poly, aes(x, y)) + geom_polygon(aes(group = part, fill = kg), colour = "white", linewidth = .4) +
    geom_text(data = lab, aes(label = zip, colour = kg > 10900), size = 3, show.legend = FALSE) +
    scale_colour_manual(values = c("black", "white")) +
    scale_fill_gradientn(colours = c("#f0e0a4", "#92bca6", "#3f7f90", "#203e5c"), labels = scales::comma, name = "kg CO2e\nper person") +
    coord_quickmap() + theme_void())

city <- sum(e$kg_total) / sum(distinct(read.csv("data/acs_2022.csv"))$population)
cat_city <- e %>% group_by(category) %>% summarise(avg = sum(kg_total)) %>% mutate(avg = avg / sum(avg) * city)
d <- e %>% left_join(cat_city, by = "category") %>% mutate(dev = kg_pc - avg)
ggsave("technical_note/distance_mean.png", width = 6.5, height = 3.8, dpi = 220, bg = "white",
  ggplot(d, aes(dev, reorder(zip, kg_pc, sum), fill = category)) + geom_col(width = .7) + geom_vline(xintercept = 0) +
    scale_fill_manual(values = c(Transportation = "#b4474d", Housing = "#33638a", Food = "#5b8c6b", Goods = "#d3a03f", Services = "#74a9ad"), name = NULL) +
    scale_x_continuous(labels = scales::comma) + labs(x = "Difference from Berkeley average (kg CO2e per person)", y = NULL) + theme(legend.position = "bottom"))
