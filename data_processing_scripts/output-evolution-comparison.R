#comparing rates of change with other outputs
library(tidyverse)
library(here)
library(foreach)
library(doParallel)

source("analysis_scripts/filter-out-unsuccessful-runs.R")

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
data$`veg-distribution` = as.factor(data$`veg-distribution`)
data$`burnt-neighbor-limit` = as.factor(data$`burnt-neighbor-limit`)
data$`burn-cost` = as.factor(data$`burn-cost`)
data$`burn-veg-type-threshold` = as.factor(data$`burn-veg-type-threshold`)
data$`movement-model` = as.factor(data$`movement-model`)

data$burnt = data$`veg_-1`
data$unforageable = data$veg_0 + data$burnt

data$bself.prop = data$benefit_self / ((data$pop.density * 51 * 51) * data$mean.fm) #proportion of average total foraging events that result in a benefit to self
data$bother.prop = data$benefit_other / ((data$pop.density * 51 * 51) * data$mean.fm) #proportion of average total foraging events that result in a benefit to self

data$avg.fi.count = (data$pop.density * (51 * 51)) * data$mean.fi #calculating raw average interaction counts 

experiments = unique(data$exp)
exp_list = split(data, data$exp)

calc_window_diff <- function(df, var) {
  df_ord <- df %>%
    dplyr::arrange(ticks) %>%
    dplyr::select(ticks, val = dplyr::all_of(var)) %>%
    tidyr::drop_na()
  
  if (nrow(df_ord) < 2) {
    return(list(start = NA_real_, end = NA_real_, diff = NA_real_, avg = NA_real_))
  }
  
  k <- max(floor(nrow(df_ord) * 0.20), 1L)
  k <- min(k, floor(nrow(df_ord) / 2))
  k <- max(k, 1L)
  
  start_val <- stats::median(utils::head(df_ord$val, k), na.rm = TRUE)
  end_val   <- stats::median(utils::tail(df_ord$val, k), na.rm = TRUE)
  diff_val  <- end_val - start_val
  avg_val   <- mean(df_ord$val, na.rm = TRUE)
  
  list(start = start_val, end = end_val, diff = diff_val, avg = avg_val)
}


num_cores <- detectCores() - 8
cl <- makeCluster(num_cores)
registerDoParallel(cl)

metrics <- c(
  "mean.burn.prob",
  "pop.density",
  "mean.fm",
  "mean.fi",
  "mean.same.fi",
  "bself.prop",
  "bother.prop",
  "net.sim",
  "net.clust",
  "avg.fi.count"
)

final.data <- tryCatch(
  {
    foreach(
      x = exp_list,
      .packages = c("tidyverse"),
      .export = c("calc_window_diff", "metrics"),
      .combine = bind_rows,
      .errorhandling = "stop"
    ) %dopar% {
      cyc_dur <- as.numeric(as.character(first(x$`cycle-duration`)))
      step_size <- if (!is.na(cyc_dur) && cyc_dur == 250) 250 else 100
      tick.seq <- seq(from = 0, to = 4000, by = step_size)
      
      map_dfr(seq_len(length(tick.seq) - 1), function(i) {
        t0 <- tick.seq[i]
        t1 <- tick.seq[i + 1]
        
        lmdata <- x %>% filter(ticks > t0 & ticks <= t1)
        if (nrow(lmdata) < 2) return(NULL)
        
        out <- tibble(
          exp = first(x$exp),
          tick_range = paste0(t0 + 1, "-", t1),
          tick_mid = (t0 + t1) / 2,
          climate.condition = first(lmdata$climate.condition),
          avg.prop.unforageable = mean(lmdata$unforageable, na.rm = TRUE),
          sd.prop.unforageable = sd(lmdata$unforageable, na.rm = TRUE)
        )
        
        for (m in metrics) {
          res <- calc_window_diff(lmdata, m)
          out[[paste0("start.", m)]] <- res$start
          out[[paste0("end.", m)]]   <- res$end
          out[[paste0("diff.", m)]]  <- res$diff
          out[[paste0("avg.", m)]]   <- res$avg
        }
        
        out
      })
    }
  },
  finally = {
    parallel::stopCluster(cl)
  }
)

final.data = final.data %>%
  left_join(
    data %>%
      select(all_of(c("exp", parameters))) %>%
      distinct(exp, .keep_all = TRUE),
    by = "exp"
  )

write_rds(final.data, file = "results/outputs/output-evolution-comparison.rds")


