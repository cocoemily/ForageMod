library(tidyverse)
library(ggthemes)
library(scales)
library(rcompanion)
library(ggpubr)
theme_set(theme_bw())

source("analysis_scripts/filter-out-unsuccessful-runs.R")
avg_data = readRDS(file = "results/outputs/output-evolution-comparison.rds")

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

#### interaction proportions ####
avg_data %>%
  filter(tick_mid > 0, exp %in% sample) %>%
  ggplot() +
  geom_point(aes(x = tick_mid, y = avg.mean.fi, shape = climate.condition)) +
  geom_line(aes(x = tick_mid, y = avg.mean.fi, color = `movement-model`)) +
  geom_smooth(
    aes(x = tick_mid, y = avg.mean.fi),
    method = "loess"
  ) +
  facet_wrap(~exp, scales = "free") +
  scale_color_colorblind(labels = label_dictionary(move.labs)) +
  labs(y = "average proportion of the population interacted with")



avg_data %>%
  filter(tick_mid > 0) %>%
  ggplot() +
  geom_point(aes(x = tick_mid, y = avg.mean.fi, shape = climate.condition)) +
  geom_line(aes(x = tick_mid, y = avg.mean.fi, color = `burn-cost`)) +
  geom_smooth(
    aes(x = tick_mid, y = avg.mean.fi),
    method = "loess"
  ) +
  facet_grid(`burn-cost`~`movement-model`, scales = "free", 
              labeller = labeller(
                `burn-cost` = bc.labs,
                `movement-model`= move.labs
              )) +
  scale_color_brewer(palette = "Set2",
                     labels = label_dictionary(bc.labs)) +
  labs(y = "average proportion of the population interacted with")


avg_data %>%
  filter(tick_mid > 0, `movement-model` == "\"Directed Walk\"") %>%
  ggplot() +
  geom_smooth(
    aes(x = tick_mid, y = avg.mean.fi, color = `burn-cost`),
    method = "loess", se = T
  ) +
  facet_grid(`burnt-neighbor-limit`~`burn-veg-type-threshold`, 
             labeller = label_both) +
  scale_color_brewer(palette = "Set2",
                     labels = label_dictionary(bc.labs)) +
  labs(y = "average proportion of the population interacted with")


span_sensitivity <- purrr::map_dfr(c(0.5, 0.65, 0.75, 0.9, 1.0), function(s) {
  avg_data %>%
    group_by(across(all_of(c("exp", parameters)))) %>%
    summarize(
      span = s,
      mod = list(loess(avg.mean.fi ~ tick_mid, span = s, degree = 2)),
      start_val = predict(mod[[1]], newdata = data.frame(tick_mid = min(tick_mid))),
      end_val   = predict(mod[[1]], newdata = data.frame(tick_mid = max(tick_mid))),
      total_change = end_val - start_val,
      .groups = "drop"
    ) %>%
    select(-mod)
})

span_sensitivity %>%
  group_by(span,`burn-cost`) %>%
  summarize(median_change = median(total_change), .groups = "drop")

span_sensitivity %>%
  group_by(span,`movement-model`) %>%
  summarize(median_change = median(total_change), .groups = "drop")


loess_fits = avg_data %>%
  arrange(exp, tick_mid) %>%
  group_by(across(all_of(c("exp", parameters)))) %>%
  summarize(
    mod = list(loess(avg.mean.fi ~ tick_mid, span = 0.75, degree = 2)),
    start_tick   = min(tick_mid),
    end_tick     = max(tick_mid),
    start_val    = predict(mod[[1]], newdata = data.frame(tick_mid = start_tick)),
    end_val      = predict(mod[[1]], newdata = data.frame(tick_mid = end_tick)),
    total_change = end_val - start_val,
    min_info = list({
      grid_ticks <- seq(min(tick_mid), max(tick_mid), length.out = 200)
      preds <- predict(mod[[1]], newdata = data.frame(tick_mid = grid_ticks))
      idx <- which.min(preds)
      tibble(
        min_val  = preds[idx],
        min_tick = grid_ticks[idx]
      )
    }),
    .groups = "drop"
  ) %>%
  unnest(min_info) %>%
  select(-mod)

p1 = ggplot(
  loess_fits,
  aes(
    x = `burn-cost`,
    y = total_change,
    fill = `burn-cost`,
    color = `burn-cost`,
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.45
  ) +
  geom_violin(
    position = position_dodge(width = 0.78),
    scale = "width",
    trim = TRUE,
    linewidth = 0.4, 
    alpha = 0.5
  ) +
  stat_summary(
    position = position_dodge(width = 0.78),
    fun.data = median_hilow,
    fun.args = list(conf.int = 0.95),
    size = 0.45,
    linewidth = 0.7
  ) +
  facet_grid(~ `movement-model`,
    labeller = labeller(`movement-model` = move.labs)
  ) +
  labs(
    x = "Burn Cost",
    y = expression(Delta ~ "Average Proportion of Population Interacted With"),
    color = NULL,
    fill = NULL,
  ) +
  scale_fill_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  scale_color_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.text = element_text(size = 7.5),
    legend.title = element_text(size = 7.5),
    strip.text = element_text(size = 6.5),
    axis.title = element_text(size = 7.5)
  )
plot(p1)

p2_box <- ggplot(
  loess_fits %>%
    filter(`movement-model` == "\"Directed Walk\"", `burnt-neighbor-limit` == 8, `burn-cost` != 300),
  aes(
    x = `burn-cost`,
    y = min_tick,
    fill = `burn-cost`,
    color = `burn-cost`
  )
) +
  geom_boxplot(
    width = 0.75,
    alpha = 0.45,
    linewidth = 0.45,
    outlier.size = 0.9,
    outlier.alpha = 0.4,
    show.legend = TRUE
  ) +
  facet_grid( `burnt-neighbor-limit` + `burn-veg-type-threshold` ~ `movement-model`,
    labeller = labeller(`burn-veg-type-threshold` = bt.labs, 
                        `burnt-neighbor-limit` = bn.labs, 
                        `movement-model` = move.labs)
  ) +
  labs(
    x = "Burn Cost",
    y = "Foraging Bout (Tick) with Minimum Interaction",
    color = NULL,
    fill = NULL
  ) +
  scale_x_discrete(expand = expansion(add = 0.45)) +
  scale_fill_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  scale_color_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.text = element_text(size = 7.5),
    legend.title = element_text(size = 7.5),
    strip.text = element_text(size = 6.5),
    axis.title = element_text(size = 7.5)
  ) +
  coord_flip()

plot(p2_box)

fig_combined <- ggarrange(
  p1,
  p2_box,
  ncol = 2,
  nrow = 1,
  widths = c(1.65, 1),
  labels = "AUTO",
  common.legend = TRUE,
  legend = "bottom"
)

plot(fig_combined)

ggsave(filename = "figures/forager-interactions-and-timing.png", plot = fig_combined,
       dpi = 300, width = 8, height = 4)



#### network similarity ####
avg_data %>%
  filter(tick_mid > 0, exp %in% sample) %>%
  ggplot() +
  geom_point(aes(x = tick_mid, y = avg.net.sim, shape = climate.condition)) +
  geom_line(aes(x = tick_mid, y = avg.net.sim, color = `movement-model`)) +
  geom_smooth(
    aes(x = tick_mid, y = avg.net.sim),
    method = "loess"
  ) +
  facet_wrap(~exp, scales = "free") +
  scale_color_colorblind(labels = label_dictionary(move.labs)) +
  labs(y = "average network similarity")

span_sensitivity <- purrr::map_dfr(c(0.5, 0.65, 0.75, 0.9, 1.0), function(s) {
  avg_data %>%
    group_by(across(all_of(c("exp", parameters)))) %>%
    summarize(
      span = s,
      mod = list(loess(avg.net.sim ~ tick_mid, span = s, degree = 2)),
      start_val = predict(mod[[1]], newdata = data.frame(tick_mid = min(tick_mid))),
      end_val   = predict(mod[[1]], newdata = data.frame(tick_mid = max(tick_mid))),
      total_change = end_val - start_val,
      .groups = "drop"
    ) %>%
    select(-mod)
})

span_sensitivity %>%
  group_by(span,`burn-cost`) %>%
  summarize(median_change = median(total_change), .groups = "drop")

span_sensitivity %>%
  group_by(span,`movement-model`) %>%
  summarize(median_change = median(total_change), .groups = "drop")

loess_fits = avg_data %>%
  arrange(exp, tick_mid) %>%
  group_by(across(all_of(c("exp", parameters)))) %>%
  summarize(
    mod = list(loess(avg.net.sim ~ tick_mid, span = 0.75, degree = 2)),
    start_tick   = min(tick_mid),
    end_tick     = max(tick_mid),
    start_val    = predict(mod[[1]], newdata = data.frame(tick_mid = start_tick)),
    end_val      = predict(mod[[1]], newdata = data.frame(tick_mid = end_tick)),
    total_change = end_val - start_val,
    max_info = list({
      grid_ticks <- seq(min(tick_mid), max(tick_mid), length.out = 200)
      preds <- predict(mod[[1]], newdata = data.frame(tick_mid = grid_ticks))
      idx <- which.max(preds)
      tibble(
        max_val  = preds[idx],
        max_tick = grid_ticks[idx]
      )
    }),
    .groups = "drop"
  ) %>%
  unnest(max_info) %>%
  select(-mod)

p3 = ggplot(
  loess_fits %>% filter(`movement-model` == "\"Directed Walk\"", `burnt-neighbor-limit` != 4),
  aes(
    x = `burn-cost`,
    y = total_change,
    fill = `burn-cost`,
    color = `burn-cost`,
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.45
  ) +
  geom_violin(
    position = position_dodge(width = 0.78),
    scale = "width",
    trim = TRUE,
    linewidth = 0.4, 
    alpha = 0.5
  ) +
  stat_summary(
    position = position_dodge(width = 0.78),
    fun.data = median_hilow,
    fun.args = list(conf.int = 0.95),
    size = 0.45,
    linewidth = 0.7
  ) +
  facet_grid( `burnt-neighbor-limit` ~ `movement-model`,
               labeller = labeller(`burn-veg-type-threshold` = bt.labs, 
                                   `burnt-neighbor-limit` = bn.labs, 
                                   `movement-model` = move.labs)
  ) +
  labs(
    x = "Burn Cost",
    y = expression(Delta ~ "Network Similarity"),
    color = NULL,
    fill = NULL,
  ) +
  scale_fill_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  scale_color_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.text = element_text(size = 7.5),
    legend.title = element_text(size = 7.5),
    strip.text = element_text(size = 6.5),
    axis.title = element_text(size = 7.5)
  )
plot(p3)



#### network distance ####
avg_data %>%
  filter(tick_mid > 0, exp %in% sample) %>%
  ggplot() +
  geom_point(aes(x = tick_mid, y = avg.net.clust, shape = climate.condition)) +
  geom_line(aes(x = tick_mid, y = avg.net.clust, color = `movement-model`)) +
  geom_smooth(
    aes(x = tick_mid, y = avg.net.clust),
    method = "loess"
  ) +
  facet_wrap(~exp, scales = "free") +
  scale_color_colorblind(labels = label_dictionary(move.labs)) +
  labs(y = "average network distance")


span_sensitivity <- purrr::map_dfr(c(0.5, 0.65, 0.75, 0.9, 1.0), function(s) {
  avg_data %>%
    group_by(across(all_of(c("exp", parameters)))) %>%
    summarize(
      span = s,
      mod = list(loess(avg.net.clust ~ tick_mid, span = s, degree = 2)),
      start_val = predict(mod[[1]], newdata = data.frame(tick_mid = min(tick_mid))),
      end_val   = predict(mod[[1]], newdata = data.frame(tick_mid = max(tick_mid))),
      total_change = end_val - start_val,
      .groups = "drop"
    ) %>%
    select(-mod)
})

span_sensitivity %>%
  group_by(span,`burn-cost`) %>%
  summarize(median_change = median(total_change), .groups = "drop")

span_sensitivity %>%
  group_by(span,`movement-model`) %>%
  summarize(median_change = median(total_change), .groups = "drop")


loess_fits = avg_data %>%
  arrange(exp, tick_mid) %>%
  group_by(across(all_of(c("exp", parameters)))) %>%
  summarize(
    mod = list(loess(avg.net.clust ~ tick_mid, span = 0.75, degree = 1)),
    start_tick   = min(tick_mid),
    end_tick     = max(tick_mid),
    start_val    = predict(mod[[1]], newdata = data.frame(tick_mid = start_tick)),
    end_val      = predict(mod[[1]], newdata = data.frame(tick_mid = end_tick)),
    total_change = end_val - start_val,
    min_info = list({
      grid_ticks <- seq(min(tick_mid), max(tick_mid), length.out = 200)
      preds <- predict(mod[[1]], newdata = data.frame(tick_mid = grid_ticks))
      idx <- which.min(preds)
      tibble(
        min_val  = preds[idx],
        min_tick = grid_ticks[idx]
      )
    }),
    .groups = "drop"
  ) %>%
  unnest(min_info) %>%
  select(-mod)

p4 = ggplot(
  loess_fits,
  aes(
    x = `burn-cost`,
    y = total_change,
    fill = `burn-cost`,
    color = `burn-cost`,
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.45
  ) +
  geom_violin(
    position = position_dodge(width = 0.78),
    scale = "width",
    trim = TRUE,
    linewidth = 0.4, 
    alpha = 0.5
  ) +
  stat_summary(
    position = position_dodge(width = 0.78),
    fun.data = median_hilow,
    fun.args = list(conf.int = 0.95),
    size = 0.45,
    linewidth = 0.7
  ) +
  facet_grid(~ `movement-model`,
             labeller = labeller(`movement-model` = move.labs)
  ) +
  labs(
    x = "Burn Cost",
    y = expression(Delta ~ "Distance between Network Members"),
    color = NULL,
    fill = NULL,
  ) +
  scale_fill_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  scale_color_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.text = element_text(size = 7.5),
    legend.title = element_text(size = 7.5),
    strip.text = element_text(size = 7.5),
    axis.title = element_text(size = 7.5)
  )
plot(p4)


ggplot(
  loess_fits %>%
    filter(`movement-model` == "\"Directed Walk\""),
  aes(
    x = `burn-cost`,
    y = min_tick,
    fill = `burn-cost`,
    color = `burn-cost`
  )
) +
  geom_boxplot(
    width = 0.75,
    alpha = 0.45,
    linewidth = 0.45,
    outlier.size = 0.9,
    outlier.alpha = 0.4,
    show.legend = TRUE
  ) +
  facet_wrap(~ `burnt-neighbor-limit` + `burn-veg-type-threshold`,
             labeller = labeller(`burn-veg-type-threshold` = bt.labs, `burnt-neighbor-limit` = bn.labs),
  ) +
  labs(
    x = "Burn Cost",
    y = "Foraging Bout (Tick) with Minimum Interaction",
    color = NULL,
    fill = NULL
  ) +
  scale_x_discrete(expand = expansion(add = 0.45)) +
  scale_fill_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  scale_color_brewer(palette = "Set2", labels = label_dictionary(bc.labs)) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.text = element_text(size = 7.5),
    legend.title = element_text(size = 7.5),
    strip.text = element_text(size = 7.5),
    axis.title = element_text(size = 7.5)
  ) +
  coord_flip()

fig7 <- ggarrange(
  p3,
  p4,
  ncol = 2,
  nrow = 1,
  widths = c(1, 1.65),
  labels = "AUTO",
  common.legend = TRUE,
  legend = "bottom"
)

plot(fig7)

ggsave(filename = "figures/forager-network-similarity-distance.png", plot = fig7,
       dpi = 300, width = 8, height = 4)
