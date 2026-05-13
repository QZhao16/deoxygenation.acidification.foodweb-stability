setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# =========================
# PArt 1. map Deoxgenation
# =========================
library(ggplot2)
library(dplyr)
library(maps)
library(grid)
library(cowplot)
########################################################### global map
df <-read.csv("acidification.deoxygenation.stbility.csv")
sample_data<-df[df$species=="foodweb",]
unique(df$type)

# keep coordinates within world bounds
sample_data$lon <- pmax(pmin(sample_data$longtitude, 179), -179)
sample_data$lat <- pmax(pmin(sample_data$lattitude, 80), -60)

# 
sample_data$deox_rate <- sample_data$deoxgen_rate
sample_data$type <- sample_data$type

# 
world_map <- map_data("world")
# 
fig_map <- ggplot() +
  geom_polygon(data = world_map,aes(x = long, y = lat, group = group),
               fill = "grey92", color = "grey65", linewidth = 0.2) +
  geom_point(data = sample_data,aes(x = lon, y = lat, fill = deox_rate),shape = 21, 
             color = "grey30", stroke = 0.8, size = 3, alpha = 0.95) +
  scale_fill_gradient2(
    low = "blue",#"#2166AC",     # blue
    mid = "white",#"white",
    high = "red",#"#B35806",    # orange-brown
    midpoint = 0,
    #name = "Deoxygenation\nrate"
    name = ""
  ) +
  coord_quickmap(xlim = c(-180, 180), ylim = c(-65, 75), expand = FALSE) +
  #annotate("text", x = -125, y = -18, label = paste0("N = ", n), size = 5, fontface = "bold") +
  theme_void() +
  theme(
    legend.position = c(0.54, 0.15),
    legend.direction = "horizontal",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
    #plot.margin = margin(5, 5, 5, 5)
  )

fig_map

ggsave("Fig 1.worl-deox_rate.png", fig_map, width = 8, height = 6, dpi = 600)



######################## only safrancisco bay area
library(ggplot2)
library(maps)

sample_data2 <- data.frame(
  longitude = c(-122.1008723, -122.382495, -121.8420216), 
  latitude  = c(38.05875872, 38.019941, 38.03239323),
  deox_rate = c(-0.01357159, -0.014137073, -0.014702556),
  ph_rate   = c(-0.11, -0.108333333, -0.106666667)
)


# keep coordinates within world bounds
sample_data2$lon <- pmax(pmin(sample_data2$longitude, 179), -179)
sample_data2$lat <- pmax(pmin(sample_data2$latitude, 80), -60)

# world map
world_map <- map_data("world")

fig_map2 <- ggplot() +
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    fill = "grey92", color = "grey65", linewidth = 0.2
  ) +
  geom_point(
    data = sample_data2,
    aes(x = lon, y = lat, fill = deox_rate),
    shape = 21,
    color = "grey30",
    stroke = 0.8,
    size = 6,
    alpha = 0.95
  ) +
  scale_fill_gradient2(
    low = "mediumpurple1",
    mid = "white",
    high = "purple",
    midpoint = 0,
    name = ""
  ) +
  coord_quickmap(
    # xlim = c(-123, -121.5),
    # ylim = c(37.8, 38.2),
    xlim = c(-123, -119.5),
    ylim = c(36.8, 39),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    legend.position = c(0.54, 0.07),
    legend.direction = "horizontal",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

fig_map2

ggsave("Fig 1.sanfrancisco bay-deox_rate.png", fig_map2, width = 12, height = 6, dpi = 600)



# =========================
# PArt 2. map acidification
# =========================
library(ggplot2)
library(dplyr)
library(maps)
library(grid)
library(cowplot)
########################################################### global map
df <-read.csv("acidification.deoxygenation.stbility.csv")
sample_data<-df[df$species=="foodweb",]
unique(df$type)

# keep coordinates within world bounds
sample_data$lon <- pmax(pmin(sample_data$longtitude, 179), -179)
sample_data$lat <- pmax(pmin(sample_data$lattitude, 80), -60)

# 
sample_data$deox_rate <- sample_data$PH_rate

sample_data$type <- sample_data$type

# 
world_map <- map_data("world")
# 
library(grid)   # for unit()

fig_map <- ggplot() +
  geom_polygon(data = world_map,
               aes(x = long, y = lat, group = group),
               fill = "grey92", color = "grey65", linewidth = 0.2) +
  geom_point(data = sample_data,
             aes(x = lon, y = lat, fill = deox_rate),
             shape = 21, color = "grey30", stroke = 0.8, size = 3, alpha = 0.95) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    name = "",
    guide = guide_colorbar(
      direction = "horizontal",
      barwidth = unit(4, "cm"),   # make legend wider
      barheight = unit(0.5, "cm")
    )
  ) +
  coord_quickmap(xlim = c(-180, 180), ylim = c(-65, 75), expand = FALSE) +
  theme_void() +
  theme(
    legend.position = c(0.54, 0.15),
    legend.direction = "horizontal",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 8)
  )

fig_map


ggsave("Fig 1.worl-PH_rate.png", fig_map, width = 8, height = 6, dpi = 600)






######################## only safrancisco bay area
library(ggplot2)
library(maps)

sample_data2 <- data.frame(
  longitude = c(-122.1008723, -122.382495, -121.8420216), 
  latitude  = c(38.05875872, 38.019941, 38.03239323),
  deox_rate = c(-0.01357159, -0.014137073, -0.014702556),
  ph_rate   = c(-0.11, -0.108333333, -0.106666667)
)

# keep coordinates within world bounds
sample_data2$lon <- pmax(pmin(sample_data2$longitude, 179), -179)
sample_data2$lat <- pmax(pmin(sample_data2$latitude, 80), -60)

# world map
world_map <- map_data("world")

fig_map2 <- ggplot() +
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    fill = "grey92", color = "grey65", linewidth = 0.2
  ) +
  geom_point(
    data = sample_data2,
    aes(x = lon, y = lat, fill = ph_rate),
    shape = 21,
    color = "grey30",
    stroke = 0.8,
    size = 6,
    alpha = 0.95
  ) +
  scale_fill_gradient2(
    low = "mediumpurple3",
    mid = "white",
    high = "purple",
    midpoint = 0,
    name = ""
  ) +
  coord_quickmap(
    # xlim = c(-123, -121.5),
    # ylim = c(37.8, 38.2),
    xlim = c(-123, -119.5),
    ylim = c(36.8, 39),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    legend.position = c(0.54, 0.07),
    legend.direction = "horizontal",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

fig_map2

ggsave("Fig 1.sanfrancisco bay-PH_rate.png", fig_map2, width = 12, height = 6, dpi = 600)



# =========================
# PArt 3. histgram 
# =========================

############# count plot, combine PH + oxgen
library(dplyr)
library(tidyr)
library(ggplot2)

# 1. reshape to long format
plot_df <- sample_data %>%
  select(PH_rate, deoxgen_rate) %>%
  pivot_longer(
    cols = c(PH_rate, deoxgen_rate),
    names_to = "Variable",
    values_to = "Rate"
  ) %>%
  mutate(
    Variable = recode(
      Variable,
      PH_rate = "Acidification rate [pH units/year]",
      deoxgen_rate = "Deoxygenation rate [mg per litre/year]"
    )
  )

# 2. compute mean for each variable
means_df <- plot_df %>%
  group_by(Variable) %>%
  #summarise(mean_rate = mean(Rate, na.rm = TRUE), .groups = "drop")
  summarise(mean_rate = round(mean(Rate, na.rm = TRUE), 2), .groups = "drop")

# 3. compute variable-specific binwidth (35 bins per panel)
bininfo_df <- plot_df %>%
  group_by(Variable) %>%
  summarise(
    xmin = min(Rate, na.rm = TRUE),
    xmax = max(Rate, na.rm = TRUE),
    n = sum(!is.na(Rate)),
    binwidth = (xmax - xmin) / 35,
    .groups = "drop"
  )

# 4. compute density curves on COUNT scale for each variable
density_df <- plot_df %>%
  left_join(bininfo_df, by = "Variable") %>%
  group_by(Variable) %>%
  do({
    d <- density(.$Rate, na.rm = TRUE, adjust = 1.5)
    data.frame(
      Rate = d$x,
      Count = d$y * unique(.$n) * unique(.$binwidth)
    )
  }) %>%
  ungroup()

# 5. plot
ggplot(plot_df, aes(x = Rate, fill = Variable, color = Variable)) +
  geom_histogram(
    bins = 35,
    alpha = 0.18,
    linewidth = 0.3
  ) +
  geom_line(
    data = density_df,
    aes(x = Rate, y = Count, color = Variable),
    inherit.aes = FALSE,
    linewidth = 1.2
  ) +
  geom_vline(
    data = means_df,
    aes(xintercept = mean_rate, color = Variable),
    linetype = "dashed",
    color="black",
    linewidth = 1
  ) +
  facet_wrap(~Variable, scales = "free_x", ncol = 2) +
  
  scale_fill_manual(values = c(
    "Acidification rate [pH units/year]" = "#d95f02","Deoxygenation rate [mg per litre/year]" = "#00BFC4")) +
  scale_color_manual(values = c(
    "Acidification rate [pH units/year]" = "#ff6f61","Deoxygenation rate [mg per litre/year]" = "#00BFC4")) +
  
  #theme_light() +
  theme_bw()+
  theme(
    legend.position = "none",
    strip.background = element_rect(fill = "grey70", color = "grey70"),
    strip.text = element_text(color = "black", size = 11.5),
    axis.title = element_text(size = 12, color = "black"),
    axis.text = element_text(size = 12, color = "black")
  ) +
  labs(x = NULL, y = "Count")+
  scale_x_continuous(labels = function(x) sprintf("%.2f", x))


ggsave("Fig 1.histgram.PH and oxgen.png", width = 6, height = 3, dpi = 600)



############# correlation between deoxgenation and acidification
df <-read.csv("acidification.deoxygenation.stbility.csv")
sample_data<-df[df$species=="foodweb",]
unique(df$type)

############# correlation deoxgenation Vs acidification
library(ggplot2)
# 1. Compute correlation
cor_val <- cor(sample_data$deoxgen_rate,
               sample_data$PH_rate,
               use = "complete.obs")


# Convert to nicely formatted label
cor_label <- paste0("r = ", round(cor_val, 2))

# 2. Plot
ggplot(sample_data,
       aes(x = deoxgen_rate, y = PH_rate)) +
  geom_point(alpha = 0.6, size=3, shape=19, color = "#00A9FF") +
  geom_smooth(method = "lm", se = FALSE, color = "black", size=1.5) +
  annotate("text",
           x = Inf, y = Inf,
           label = cor_label,
           hjust = 1.2, vjust = 1.5,
           size = 4) +
  theme_classic() +
  theme(axis.title.y = element_text(colour="black",size=12), 
        axis.text.x = element_text(colour="black",size=11),  
        axis.text.y = element_text(colour="black",size=11), 
        axis.title.x = element_text(colour="black",size=12),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  labs(x = "Deoxygenation [mg per litre/year]",
       y = "Acidification [pH units/year]")

ggsave(filename = "Fig 1.correlation.oxgen-acidifi.png", width = 3, height = 2.7, dpi = 600)


