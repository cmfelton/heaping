library(tidyverse)
library(MASS) 
library(polycor)

rm(list = ls())

gfs <- readRDS(here("data", "gfs_clean.rds")) |>
  dplyr::select(LIFE_SAT, PROMOTE_GOOD, country,
                survey_mode, survey_weight) |>
  na.omit() |>
  filter(country == "DEU" | country == "TZA" | country == "IND" | country == "HKG") #|>

get_dfs_for_est <- function(n_obs,
                            country_name,
                            var_name_1,
                            var_name_2,
                            true_cor) {
  
  dat <- gfs |>
    filter(country == country_name) |>
    ungroup() |>
    dplyr::select(!!sym(var_name_1), !!sym(var_name_2)) |> 
    sample_n(size = n_obs)
  
  var_1_df <- dat |>
    dplyr::select(!!sym(var_name_1)) |>
    rename(obs_var_1 = !!sym(var_name_1)) |>
    mutate(var_1_rank = rank(obs_var_1, ties.method = "random"))
  
  var_2_df <- dat |>
    dplyr::select(!!sym(var_name_2)) |>
    rename(obs_var_2 = !!sym(var_name_2)) |>
    mutate(var_2_rank = rank(obs_var_2, ties.method = "random"))
  
  true_df <- mvrnorm(n = n_obs,
                     mu = c(0,0),
                     Sigma = matrix(c(1, true_cor, true_cor, 1), ncol = 2)) |>
    as.data.frame() |>
    rename(true_var_1 = V1,
           true_var_2 = V2) |>
    mutate(var_1_rank = rank(true_var_1, ties.method = "random"),
           var_2_rank = rank(true_var_2, ties.method = "random"))
  
  sim_df <- left_join(true_df, var_1_df, by = "var_1_rank")
  sim_df <- left_join(sim_df, var_2_df, by = "var_2_rank")
  
  return(sim_df)
  
}

get_one_est <- function(n_obs,
                        country_name,
                        var_name_1,
                        var_name_2,
                        true_cor) {
  
  sim_df <- get_dfs_for_est(n_obs = n_obs,
                            country_name = country_name,
                            var_name_1 = var_name_1,
                            var_name_2 = var_name_2,
                            true_cor = true_cor)
  
  oracle_est <- cor(sim_df$true_var_1, sim_df$true_var_2)
  obs_est <- cor(sim_df$obs_var_1, sim_df$obs_var_2)
  polycor_est <- polychor(sim_df$obs_var_1, sim_df$obs_var_2)
  
  test_obj <- cor.test(sim_df$obs_var_1, sim_df$obs_var_2)
  obs_p <- test_obj$p.value
  
  oracle_reg_est <- coef(lm(true_var_1 ~ true_var_2, data = sim_df))[2]
  
  reg_fit <- lm(obs_var_1 ~ obs_var_2, data = sim_df)
  obs_reg_est <- coef(reg_fit)[2]
  obs_reg_p <- summary(reg_fit)$coefficients[2,4]
  
  est_df <- data.frame(oracle_est = oracle_est,
                       obs_est = obs_est,
                       obs_p = obs_p,
                       oracle_reg_est = oracle_reg_est,
                       obs_reg_est = obs_reg_est,
                       obs_reg_p = obs_reg_p,
                       polycor_est =  polycor_est)
  
  return(est_df)
  
}

run_n_sims <- function(n_sims = 1000,
                       n_obs = 1500,
                       var_name_1,
                       var_name_2,
                       country_name_1,
                       country_name_2,
                       true_cor = true_cor) {
  
  wp_df <- map(.x = c(1:n_sims),
               .f = ~get_one_est(n_obs = n_obs,
                                 country_name = country_name_1,
                                 var_name_1 = var_name_1,
                                 var_name_2 = var_name_2,
                                 true_cor = true_cor)) |>
    bind_rows()
  
  smooth_df <- map(.x = c(1:n_sims),
                   .f = ~get_one_est(n_obs = n_obs,
                                     country_name = country_name_2,
                                     var_name_1 = var_name_1,
                                     var_name_2 = var_name_2,
                                     true_cor = true_cor)) |>
    bind_rows()
  
  wp_df$country <- country_name_1
  smooth_df$country <- country_name_2
  
  out_df <- bind_rows(wp_df, smooth_df)
  out_df$true_cor <- true_cor
  out_df$var_name <- var_name_1
  
  return(out_df)
  
}

run_full_sims <- function(true_cor_vec, var_name_1, var_name_2, country_name_1, country_name_2) {
  
  full_results_df <- map(.x = true_cor_vec,
                         .f = ~run_n_sims(true_cor = .x,
                                          var_name_1 = var_name_1,
                                          var_name_2 = var_name_2,
                                          country_name_1 = country_name_1,
                                          country_name_2 = country_name_2)) |>
    bind_rows()
  
  return(full_results_df)
  
}

set.seed(1)

res_df <- run_full_sims(true_cor_vec = seq(from = 0.05, to = 0.95, by = 0.05),
                        var_name_1 = "PROMOTE_GOOD",
                        var_name_2 = "PROMOTE_GOOD",
                        country_name_1 = "IND", 
                        country_name_2 = "HKG")

saveRDS(res_df, here("results", "ceiling_sims_df.rds"))

res_df |>
  group_by(country, true_cor) |>
  summarize(obs_mean = mean(obs_est)) |>
  print(n=38)

# unbiased...
res_df |>
  group_by(country, true_cor) |>
  summarize(obs_mean = mean(polycor_est)) |>
  print(n=38)

res_df <- run_full_sims(true_cor_vec = seq(from = 0.05, to = 0.95, by = 0.05),
                        var_name_1 = "LIFE_SAT",
                        var_name_2 = "LIFE_SAT",
                        country_name_1 = "TZA", 
                        country_name_2 = "DEU")

saveRDS(res_df, here("results", "WP_sims_df.rds"))

res_df <- run_full_sims(true_cor_vec = seq(from = 0.01, to = 0.1, by = 0.01),
                        var_name_1 = "PROMOTE_GOOD",
                        var_name_2 = "PROMOTE_GOOD",
                        country_name_1 = "IND", 
                        country_name_2 = "HKG")

saveRDS(res_df, here("results", "ceiling_pwr_df.rds"))

res_df <- run_full_sims(true_cor_vec = seq(from = 0.01, to = 0.1, by = 0.01),
                        var_name_1 = "LIFE_SAT",
                        var_name_2 = "LIFE_SAT",
                        country_name_1 = "TZA", 
                        country_name_2 = "DEU")

saveRDS(res_df, here("results", "WP_pwr_df.rds"))

#### making line plots

ceiling_df <- readRDS(here("results", "ceiling_sims_df.rds"))

for_plot <- ceiling_df |>
  group_by(country, true_cor) |>
  summarize(obs_mean = mean(obs_est)) 

for_bias_plot <- for_plot |>
  mutate(bias_est = obs_mean - true_cor,
         clump = case_when(
           country == "IND" ~ "Windowpane + Skew",
           country == "HKG" ~ "Smooth",
           .default = NA
         )) 


wp_df <- readRDS(here("results", "WP_sims_df.rds"))

for_plot_2 <- wp_df |>
  group_by(country, true_cor) |>
  summarize(obs_mean = mean(obs_est)) 

for_bias_plot_2 <- for_plot_2 |>
  mutate(bias_est = obs_mean - true_cor,
         clump = case_when(
           country == "TZA" ~ "Windowpane",
           country == "DEU" ~ "Smooth",
           .default = NA
         )) |>
  filter(country != "DEU")

for_bias_plot <- bind_rows(for_bias_plot, for_bias_plot_2)

for_bias_plot$clump <- factor(for_bias_plot$clump, levels = c("Smooth", "Windowpane", "Windowpane + Skew"))

## labelled lines

for_bias_plot_90 <- for_bias_plot |>
  filter(true_cor < 0.95)

for_breaks <- for_bias_plot_90 |>
  filter(true_cor > 0.88)

ggplot(data = for_bias_plot_90, 
       mapping = aes(x = true_cor, y = bias_est, color = clump, fill = clump)) +
  geom_hline(aes(yintercept = -0.025), color = "gray85") +
  geom_hline(aes(yintercept = -0.050), color = "gray85") +
  geom_hline(aes(yintercept = -0.075), color = "gray85") +
  geom_hline(aes(yintercept = -0.1), color = "gray85") +
  geom_vline(aes(xintercept = 0.1), color = "gray85") +
  geom_vline(aes(xintercept = 0.3), color = "gray85") +
  geom_vline(aes(xintercept = 0.5), color = "gray85") +
  geom_vline(aes(xintercept = 0.7), color = "gray85") +
  geom_vline(aes(xintercept = 0.9), color = "gray85") +
  geom_hline(aes(yintercept = 0), linetype = "dashed", color = "black") +
  geom_line(aes(color = clump), linewidth = 1) +
  scale_color_manual(values = c("#0072b2", "#D55E00", "#009e73")) +
  scale_fill_manual(values = c("#0072b2", "#D55E00", "#009e73")) +
  theme_minimal_grid() +
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=18),
        text = element_text(family = "Arial"),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.grid.major = element_blank(),
        strip.background = element_rect(colour="white", fill="white"),
        legend.position = "none",
        axis.line.y.right = element_blank(),
        axis.ticks.y.right = element_blank(),
        axis.text.y.right = element_text(margin = margin(0, 0, 0, 0))) +
  scale_x_continuous(name = "True Correlation",
                     breaks = seq(from = .1, to = .9, by = .2),
                     expand = expansion(mult = c(0.04, 0.02))) +
  scale_y_continuous(name = 'Estimated Bias',
                     sec.axis = dup_axis(
                       breaks = for_breaks$bias_est,
                       labels = c('Smooth', 'WP + Skew', 'WP'),
                       name = NULL)) +
  guides(color = guide_legend(nrow = 1),
         fill = guide_legend(nrow = 1))

ggsave(here("results", "sim_bias_ext_labs.pdf"), height = 3.6, width = 6.5, units = "in", device = cairo_pdf)

ceiling_df <- readRDS(here("results", "ceiling_pwr_df.rds"))

for_plot <- ceiling_df |>
  group_by(country, true_cor) |>
  summarize(power_est = mean(obs_p < 0.05)) |>
  mutate(clump = case_when(
    country == "IND" ~ "Windowpane + Skew",
    country == "HKG" ~ "Smooth",
    .default = NA
  )) 

wp_df <- readRDS(here("results", "WP_pwr_df.rds"))

for_plot_2 <- wp_df |>
  group_by(country, true_cor) |>
  summarize(power_est = mean(obs_p < 0.05)) 

for_plot_2 <- for_plot_2 |>
  mutate(clump = case_when(
    country == "TZA" ~ "Windowpane",
    country == "DEU" ~ "Smooth",
    .default = NA
  )) |>
  filter(country != "DEU")

for_power_plot <- bind_rows(for_plot, for_plot_2)

for_power_plot$clump <- factor(for_power_plot$clump, levels = c("Smooth", "Windowpane", "Windowpane + Skew"))

for_breaks <- for_power_plot |>
  filter(true_cor > 0.09)

## adding slight buffer to separate text labels a bit more
for_breaks <- for_breaks |>
  mutate(power_est = case_when(
    clump == "Smooth" ~ power_est + 0.01,
    clump == "Windowpane" ~ power_est - 0.01,
    .default = power_est
  ))

ggplot(data = for_power_plot, 
       mapping = aes(x = true_cor, y = power_est, color = clump, fill = clump)) +
  geom_hline(aes(yintercept = 0.8), linetype = "dashed", color = "black") +
  geom_line(aes(color = clump), linewidth = 1) +
  scale_color_manual(values = c("#0072b2", "#D55E00", "#009e73")) +
  scale_fill_manual(values = c("#0072b2", "#D55E00", "#009e73")) +
  theme_minimal_grid() +
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=18),
        text = element_text(family = "Arial"),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        strip.background = element_rect(colour="white", fill="white"),
        legend.position = "none",
        axis.line.y.right = element_blank(),
        axis.ticks.y.right = element_blank(),
        axis.text.y.right = element_text(margin = margin(0, 0, 0, 0))) +
  scale_x_continuous(name = "True Correlation",
                     breaks = seq(from = .02, to = .1, by = .02),
                     expand = expansion(mult = c(0.04, 0.02))) +
  scale_y_continuous(name = 'Estimated Power',
                     labels = scales::percent_format(accuracy = 1),
                     sec.axis = dup_axis(
                       breaks = for_breaks$power_est,
                       labels = c('Smooth', 'WP + Skew', 'WP'),
                       name = NULL)) 

ggsave(here("results", "power_plot.pdf"), height = 3.6, width = 6.5, units = "in", device = cairo_pdf)

