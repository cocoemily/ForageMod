library(tidyverse)
library(ggthemes)
library(scales)
library(rcompanion)
theme_set(theme_bw())

#source("analysis_scripts/filter-out-unsuccessful-runs.R")
#raw_data = readRDS("results/full_experiments_data.rds")
data = readRDS(file = "results/outputs/output-evolution-comparison.rds")

parameters = c(
  "cycle-duration",  # 100, 250
  "veg-cycle-start", # productive, unproductive
  "veg-distribution", # random, clustered
  "burnt-neighbor-limit", # 1, 4, 8
  "burn-cost", # 0, 50
  "burn-veg-type-threshold", # 4, 7
  "movement-model" #Random, Directed
)
data$`cycle-duration` = as.factor(data$`cycle-duration`)
data$`veg-cycle-start` = as.factor(data$`veg-cycle-start`)
data$`veg-distribution` = factor(data$`veg-distribution`, 
                                 levels = c("\"random\"", "\"clustered\""))
data$`burnt-neighbor-limit` = as.factor(data$`burnt-neighbor-limit`)
data$`burn-cost` = as.factor(data$`burn-cost`)
data$`burn-veg-type-threshold` = as.factor(data$`burn-veg-type-threshold`)
data$`movement-model` = factor(data$`movement-model`, 
                               levels = c("\"Random Walk\"", "\"Directed Walk\""))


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

group_cols <- c("exp", parameters)

sample = sample(unique(data$exp), size = 25)

#### mobility analysis ####
hist(data$avg.mean.fm)

data %>%
  filter(tick_mid > 0, exp %in% sample) %>%
  ggplot() +
  geom_point(aes(x = tick_mid, y = avg.mean.fm, shape = climate.condition)) +
  geom_line(aes(x = tick_mid, y = avg.mean.fm, color = `movement-model`)) +
  geom_smooth(
    aes(x = tick_mid, y = avg.mean.fm),
    method = "loess",
    span = 0.9,
    method.args = list(degree = 1)
  ) +
  facet_wrap(~exp) +
  scale_color_colorblind(labels = label_dictionary(move.labs)) +
  labs(y = "average steps per foraging bout")

span_sensitivity <- purrr::map_dfr(c(0.5, 0.65, 0.75, 0.9, 1.0), function(s) {
  data %>%
    group_by(across(all_of(c("exp", parameters)))) %>%
    summarize(
      span = s,
      mod = list(loess(avg.mean.fm ~ tick_mid, span = s, degree = 1)),
      start_val = predict(mod[[1]], newdata = data.frame(tick_mid = min(tick_mid))),
      end_val   = predict(mod[[1]], newdata = data.frame(tick_mid = max(tick_mid))),
      total_change = end_val - start_val,
      .groups = "drop"
    ) %>%
    select(-mod)
})

span_sensitivity %>%
  group_by(span, `movement-model`) %>%
  summarize(median_change = median(total_change), .groups = "drop")


loess_endpoints = data %>%
  arrange(exp, climate.condition, tick_mid) %>%
  group_by(across(all_of(c("exp", "climate.condition", parameters)))) %>%
  summarize(
    mod = list(loess(avg.mean.fm ~ tick_mid, span = 0.9, degree = 1)),
    start_tick   = min(tick_mid),
    end_tick     = max(tick_mid),
    start_val    = predict(mod[[1]], newdata = data.frame(tick_mid = start_tick)),
    end_val      = predict(mod[[1]], newdata = data.frame(tick_mid = end_tick)),
    total_change = end_val - start_val,
    .groups      = "drop"
  ) %>%
  select(-mod)


p1 = ggplot(
  loess_endpoints,
  aes(
    x = `burn-cost`,
    y = total_change,
    fill = `burn-cost`,
    color = `burn-cost`, 
    group = interaction(`burn-cost`, climate.condition)
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.45
  ) +
  geom_violin(
    aes(alpha = climate.condition),
    position = position_dodge(width = 0.78),
    scale = "width",
    trim = TRUE,
    linewidth = 0.4
  ) +
  stat_summary(
    aes(shape = climate.condition),
    position = position_dodge(width = 0.78),
    fun.data = median_hilow,
    fun.args = list(conf.int = 0.95),
    size = 0.45,
    linewidth = 0.7
  ) +
  facet_grid(
    ~ `movement-model`,
    labeller = labeller(`movement-model` = move.labs)
  ) +
  labs(
    x = "Burn Cost",
    y = expression(Delta ~ "Average Number of Steps per Foraging Bout"),
    color = NULL,
    fill = NULL,
    alpha = "Climate Condition",
    shape = "Climate Condition"
  ) +
  scale_fill_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  scale_color_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  scale_alpha_manual(values = c("productive" = 0.55, "unproductive" = 0.15)) +
  scale_shape_manual(values = c("productive" = 16, "unproductive" = 17)) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.text = element_text(size = 7.5),
    legend.title = element_text(size = 7.5),
    strip.text = element_text(size = 7.5),
    axis.title = element_text(size = 7.5)
  )
plot(p1)

ggsave(filename = "figures/forager-mobility.png", plot = p1,
       dpi = 300, width = 8, height = 4.5)





