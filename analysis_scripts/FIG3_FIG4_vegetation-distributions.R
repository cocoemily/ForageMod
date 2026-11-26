library(tidyverse)
library(rcompanion)
library(scales)
library(ggthemes)
library(ggpubr)

veg.data = readRDS("results/veg_types_spatial_data.rds")

veg.data$`cycle-duration` = as.factor(veg.data$`cycle-duration`)
veg.data$`veg-cycle-start` = as.factor(veg.data$`veg-cycle-start`)
veg.data$`veg-distribution` = factor(veg.data$`veg-distribution`, 
                                     levels = c("\"random\"", "\"clustered\""))
veg.data$`burnt-neighbor-limit` = as.factor(veg.data$`burnt-neighbor-limit`)
veg.data$`burn-cost` = as.factor(veg.data$`burn-cost`)
veg.data$`burn-veg-type-threshold` = as.factor(veg.data$`burn-veg-type-threshold`)
veg.data$`movement-model` = factor(veg.data$`movement-model`, 
                                   levels = c("\"Random Walk\"", "\"Directed Walk\""))

veg.data = veg.data %>% filter(ticks >= 600)

#create labels
start.labs = c("start with unproductive vegetation", "start with productive vegetation")
names(start.labs) = c("\"unproductive\"", "\"productive\"")

cycle.labs = c("cycle every 250 ticks", "cycle every 100 ticks")
names(cycle.labs) = c(250, 100)

move.labs = c("random walks", "directed walks")
names(move.labs) = c("\"Random Walk\"", "\"Directed Walk\"")

bc.labs = c("no burn cost", "low burn cost", "medium burn cost", "high burn cost")
names(bc.labs) = c(0, 100, 200, 300)
bt.labs = c("can burn limited resource types", "can burn all resource types")
names(bt.labs) = c(4, 7)
bn.labs = c("burn with 8 burnt neighbors", 
            "burn with 4 burnt neighbors", 
            "burn with 1 burnt neighbor")
names(bn.labs) = c(8, 4, 1)

parameters = c(
  "cycle-duration",  # 100, 250
  "veg-cycle-start", # productive, unproductive
  "veg-distribution", # random, clustered
  "burnt-neighbor-limit", # 1, 4, 8
  "burn-cost", # 0, 50
  "burn-veg-type-threshold", # 4, 7
  "movement-model" #Random, Directed
)
group_cols <- c("exp", parameters)


####vegetation spatial autocorrelation####
# veg.cluster.plot = ggplot(veg.data %>% filter(p.value < 0.05)) +
#   geom_boxplot(mapping = aes(x = ticks, y = morans.i, color = climate.condition, group = ticks)) +
#   geom_smooth(mapping = aes(x = ticks, y = morans.i), method = "lm") +
#   facet_grid(`movement-model` ~ `cycle-duration` + `veg-cycle-start` , labeller = 
#                labeller(`cycle-duration` = cycle.labs, 
#                         `veg-cycle-start` = start.labs, 
#                         `movement-model` = move.labs)) +
#   labs(color = "climate condition", y = "Global Moran's I") +
#   scale_color_brewer(palette = "Dark2") +
#   theme(legend.position = "bottom", strip.text = element_text(size = 6.5),)
# plot(veg.cluster.plot)

# ggsave(filename = "preliminary_figures/veg-type-clustering.png", plot = veg.cluster.plot,
#        dpi = 300, width = 8, height = 5.5)

img = png::readPNG("netlogo_figures/ForageModv02_250ticks.png")
img.in = grid::rasterGrob(img, interpolate = T)
img.plot1 = ggplot()+
  geom_blank()+
  annotation_custom(img.in, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
  theme_minimal()

img = png::readPNG("netlogo_figures/ForageModv02_1401ticks.png")
img.in = grid::rasterGrob(img, interpolate = T)
img.plot2 = ggplot()+
  geom_blank()+
  annotation_custom(img.in, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
  theme_minimal()

img = png::readPNG("netlogo_figures/ForageModv02_3003ticks.png")
img.in = grid::rasterGrob(img, interpolate = T)
img.plot3 = ggplot()+
  geom_blank()+
  annotation_custom(img.in, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
  theme_minimal()

veg.data$morans.i = as.numeric(veg.data$morans.i)


plot.data = veg.data %>% 
  filter(p.value < 0.05) %>% 
  filter(`cycle-duration` == 100) %>% 
  filter(`veg-cycle-start` == "\"productive\"")

delta.data <- plot.data %>%
  group_by(across(all_of(group_cols))) %>%
  filter(ticks %in% c(min(ticks), max(ticks))) %>%
  arrange(ticks, .by_group = TRUE) %>%
  summarise(
    delta_morans = last(morans.i) - first(morans.i),
    .groups = "drop"
  )

p1 = ggplot(delta.data, aes(x = `burn-cost`, y = delta_morans, color = `burn-cost`, fill = `burn-cost`)) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.45
  ) +
  geom_violin(
    alpha = 0.25,
    scale = "width",
    trim = TRUE,
    linewidth = 0.4
  ) +
  stat_summary(
    fun.data = median_hilow,
    fun.args = list(conf.int = 0.95),
    size = 0.45,
    linewidth = 0.7
  ) +
  facet_grid( `cycle-duration` + `veg-cycle-start` ~ `movement-model`, 
              labeller = labeller(`cycle-duration` = cycle.labs, 
                        `veg-cycle-start` = start.labs, 
                        `movement-model` = move.labs)) +
  labs(
    x = "Burn Cost",
    y = expression(Delta~"Global Moran's I"),
    color = NULL,
    fill = NULL
  ) +
  scale_color_brewer(palette = "Set2",
                     labels = label_dictionary(bc.labs)) +
  scale_fill_brewer(palette = "Set2",
                     labels = label_dictionary(bc.labs)) +
  theme_bw() +
  theme(legend.position = "bottom", 
        strip.text = element_text(size = 7.5), 
        axis.title = element_text(size = 7.5))
plot(p1)

# ggsave(filename = "preliminary_figures/veg_morans_i_fig2d.png", plot = p1, 
#        dpi = 300, width = 8, height = 4)

all.plot =  ggarrange(
  ggarrange(img.plot1, img.plot2, img.plot3, labels = "AUTO", nrow = 1),
  p1, ncol = 1, nrow = 2, 
  common.legend = T, legend = "bottom", labels = c("", "D"), heights = c(1.5, 1.25)) +
  theme(axis.title = element_text(size = 7))

ggsave(filename = "figures/veg-type-dispersion.png", plot = all.plot,
       dpi = 300, width = 8, height = 6)

#### vegetation diversity####
# veg.div.plot = ggplot(veg.data) +
#   geom_boxplot(mapping = aes(x = ticks, y = shannon.div, color = climate.condition, group = ticks)) +
#   geom_smooth(mapping = aes(x = ticks, y = shannon.div)) +
#   facet_grid(`movement-model` ~ `cycle-duration` + `veg-cycle-start` , labeller = 
#                labeller(`cycle-duration` = cycle.labs, 
#                         `veg-cycle-start` = start.labs, 
#                         `movement-model` = move.labs)) +
#   labs(color = "climate condition", y = "Shannon Diversity Index") +
#   scale_color_brewer(palette = "Dark2") +
#   theme(legend.position = "bottom", strip.text = element_text(size = 6.5),)
# plot(veg.div.plot)

# ggsave(filename = "preliminary_figures/veg-type-diversity.png", plot = veg.div.plot,
#        dpi = 300, width = 8, height = 5.5)


plot.data = veg.data %>% 
  filter(`cycle-duration` == 100) %>% 
  filter(`veg-cycle-start` == "\"productive\"") %>% 
  filter(`burnt-neighbor-limit` != 4)

delta.data <- plot.data %>%
  filter(
    (`burnt-neighbor-limit` == 1 & `burn-veg-type-threshold` == 4) |
      (`burnt-neighbor-limit` == 8 & `burn-veg-type-threshold` %in% c(4, 7))
  ) %>%
  group_by(across(all_of(group_cols))) %>%
  filter(ticks %in% c(min(ticks), max(ticks))) %>%
  arrange(ticks, .by_group = TRUE) %>%
  summarise(
    delta_shannon = last(shannon.div) - first(shannon.div),
    .groups = "drop"
  ) %>%
  mutate(
    unrestricted_col = (`burnt-neighbor-limit` == 8 & `burn-veg-type-threshold` == 7),
    large_drop = unrestricted_col & (`burn-cost` %in% c(0, 100))
  )

p2 = ggplot(delta.data, aes(x = `burn-cost`, y = delta_shannon, color = `burn-cost`, fill = `burn-cost`)) +
  geom_rect(
    data = subset(delta.data, unrestricted_col),
    aes(xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#FFF4E5",
    alpha = 0.1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.45
  ) +
  geom_violin(
    alpha = 0.25,
    scale = "width",
    trim = TRUE,
    linewidth = 0.4
  ) +
  stat_summary(
    fun.data = median_hilow,
    fun.args = list(conf.int = 0.95),
    size = 0.45,
    linewidth = 0.7
  ) +
  facet_grid(
    `movement-model` ~ `burnt-neighbor-limit` + `burn-veg-type-threshold`,
    labeller = labeller(
      `burnt-neighbor-limit` = bn.labs,
      `burn-veg-type-threshold` = bt.labs,
      `movement-model` = move.labs
    )
  ) +
  labs(
    x = "Burn Cost",
    y = expression(Delta~"Shannon Diversity"),
    color = NULL,
    fill = NULL
  ) +
  scale_color_brewer(palette = "Set2",
                     labels = label_dictionary(bc.labs)) +
  scale_fill_brewer(palette = "Set2",
                    labels = label_dictionary(bc.labs)) +
  theme_bw() +
  theme(legend.position = "bottom", 
        strip.text = element_text(size = 7.5), 
        axis.title = element_text(size = 7.5))

plot(p2)

ggsave(filename = "figures/veg-type-diversity.png", plot = p2,
       dpi = 300, width = 8, height = 5)
