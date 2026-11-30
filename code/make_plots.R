library(tidyverse)
library(here)
library(cowplot)
library(patchwork)
library(forcats)
library(colorblindr)
library(see)
library(survey)
#devtools::install_github("ebenmichael/multical")
library(multical)




#################################################################
#### MAKE HISTOGRAMS --- WINDOW VS. CEILING VS. SMOOTH
#################################################################




##############
## GFS MAIN
##############

gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(country, LIFE_SAT, survey_weight) %>%
  na.omit()


gfs_for_plot <- gfs %>%
  filter(country == "TZA" | country == "TUR" |
         country == "IND" | country == "EGY" |
         country == "HKG" | country == "DEU") %>%
  group_by(country, LIFE_SAT) %>%
  summarize(wtd_count = sum(survey_weight)) %>%
  mutate(wtd_prop = wtd_count / sum(wtd_count)) %>%
  mutate(country_type = case_when(
    country == "TZA" | country == "TUR" ~ 'Windowpane',
    country == "IND" | country == "EGY" ~ 'Windowpane + Skew',
    country == "HKG" | country == "DEU" ~ 'Smooth + Skew',
    .default = NA
  )) %>%
  mutate(country = case_when(
    country == "TZA" ~ "Tanzania",
    country == "TUR" ~ "Turkey",
    country == "IND" ~ "India",
    country == "EGY" ~ "Egypt",
    country == "HKG" ~ "Hong Kong",
    country == "DEU" ~ "Germany",
    .default = NA
  ))

gfs_wp <- gfs_for_plot %>%
  filter(country_type == 'Windowpane')

gfs_ceiling <- gfs_for_plot %>%
  filter(country_type == 'Windowpane + Skew')

gfs_smooth <- gfs_for_plot %>%
  filter(country_type == 'Smooth + Skew')

p_wp <- ggplot(gfs_wp, aes(x = LIFE_SAT, y = wtd_prop)) + 
  geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
  facet_grid(country_type~country) +
  scale_x_continuous(name = "Life Satisfaction", breaks = c(0,5,10)) +
  scale_y_continuous(name = "Proportion of Responses",
                     labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, .05)),
                     limits = c(0,0.48)) +
  theme_minimal_hgrid() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.text = element_text(size=10),
    axis.title = element_text(size=18),
    strip.text = element_text(size = 12),
    text = element_text(family = "Arial"),
    panel.grid.major = element_line(color = "gray89"),
    axis.line.x = element_line(color = "gray89"),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ))

p_c <- ggplot(gfs_ceiling, aes(x = LIFE_SAT, y = wtd_prop)) + 
  geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
  facet_grid(country_type~country) +
  scale_x_continuous(name = "Life Satisfaction", breaks = c(0,5,10)) +
  scale_y_continuous(name = "Proportion of Responses",
                     labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, .05)),
                     limits = c(0,0.48)) +
  theme_minimal_hgrid() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.text = element_text(size=10),
    axis.title = element_text(size=18),
    strip.text = element_text(size = 12),
    text = element_text(family = "Arial"),
    panel.grid.major = element_line(color = "gray89"),
    axis.line.x = element_line(color = "gray89"),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ))

p_smooth <- ggplot(gfs_smooth, aes(x = LIFE_SAT, y = wtd_prop)) + 
  geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
  facet_grid(country_type~country) +
  scale_x_continuous(name = "Life Satisfaction", breaks = c(0,5,10)) +
  scale_y_continuous(name = "Proportion of Responses",
                     labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, .05)),
                     limits = c(0,0.48)) +
  theme_minimal_hgrid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.text = element_text(size=10),
    axis.title = element_text(size=18),
    strip.text = element_text(size = 12),
    text = element_text(family = "Arial"),
    panel.grid.major = element_line(color = "gray89"),
    axis.line.x = element_line(color = "gray89"),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ))

p_combined <- (p_wp / p_c / p_smooth) + plot_layout(axis_titles = "collect")

ggsave(here("results", "gfs_hist_select.pdf"), plot = p_combined, height = 8, width = 6, units = "in",
       device = cairo_pdf)



##############
## WVS MAIN
##############

wvs <- readRDS(here("data", "wvs_clean.rds")) %>%
  dplyr::select(country, life_sat, survey_weight) %>%
  na.omit()

{
  wvs_for_plot <- wvs %>%
    filter(country == "ETH" | country == "ARM" |
             country == "KGZ" | country == "NIC" |
             country == "CAN" | country == "SVK") %>%
    group_by(country, life_sat) %>%
    summarize(wtd_count = sum(survey_weight)) %>%
    mutate(wtd_prop = wtd_count / sum(wtd_count)) %>%
    mutate(country_type = case_when(
      country == "ETH" | country == "ARM" ~ 'Windowpane',
      country == "KGZ" | country == "NIC" ~ 'Windowpane + Skew',
      country == "CAN" | country == "SVK" ~ 'Smooth + Skew',
      .default = NA
    )) %>%
    mutate(country = case_when(
      country == "ETH" ~ "Ethiopia",
      country == "ARM" ~ "Armenia",
      country == "KGZ" ~ "Kyrgyzstan",
      country == "NIC" ~ "Nicaragua",
      country == "CAN" ~ "Canada",
      country == "SVK" ~ "Slovakia",
      .default = NA
    ))
  
  wvs_wp <- wvs_for_plot %>%
    filter(country_type == 'Windowpane')
  
  wvs_ceiling <- wvs_for_plot %>%
    filter(country_type == 'Windowpane + Skew')
  
  wvs_smooth <- wvs_for_plot %>%
    filter(country_type == 'Smooth + Skew')
  
  p_wp <- ggplot(wvs_wp, aes(x = life_sat, y = wtd_prop)) + 
    geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
    facet_grid(country_type~country) +
    scale_x_continuous(name = "Life Satisfaction", breaks = c(1,5,10)) +
    scale_y_continuous(name = "Proportion of Responses",
                       labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, .05)),
                       limits = c(0,0.62)) +
    theme_minimal_hgrid() +
    theme(
      axis.text.x = element_blank(),
      axis.ticks.x=element_blank(),
      axis.ticks.y=element_blank(),
      axis.text = element_text(size=10),
      axis.title = element_text(size=18),
      strip.text = element_text(size = 12),
      text = element_text(family = "Arial"),
      panel.grid.major = element_line(color = "gray89"),
      axis.line.x = element_line(color = "gray89"),
      strip.background = element_rect(
        colour = "gray89",
        fill = "gray89",
        linewidth = 0.75
      ))
  
  p_c <- ggplot(wvs_ceiling, aes(x = life_sat, y = wtd_prop)) + 
    geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
    facet_grid(country_type~country) +
    scale_x_continuous(name = "Life Satisfaction", breaks = c(1,5,10)) +
    scale_y_continuous(name = "Proportion of Responses",
                       labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, .05)),
                       limits = c(0,0.62)) +
    theme_minimal_hgrid() +
    theme(
      axis.text.x = element_blank(),
      axis.ticks.x=element_blank(),
      axis.ticks.y=element_blank(),
      axis.text = element_text(size=10),
      axis.title = element_text(size=18),
      strip.text = element_text(size = 12),
      text = element_text(family = "Arial"),
      panel.grid.major = element_line(color = "gray89"),
      axis.line.x = element_line(color = "gray89"),
      strip.background = element_rect(
        colour = "gray89",
        fill = "gray89",
        linewidth = 0.75
      ))
  
  p_smooth <- ggplot(wvs_smooth, aes(x = life_sat, y = wtd_prop)) + 
    geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
    facet_grid(country_type~country) +
    scale_x_continuous(name = "Life Satisfaction", breaks = c(1,5,10)) +
    scale_y_continuous(name = "Proportion of Responses",
                       labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, .05)),
                       limits = c(0,0.62)) +
    theme_minimal_hgrid() +
    theme(
      strip.clip = "off",
      axis.ticks.x=element_blank(),
      axis.ticks.y=element_blank(),
      axis.text = element_text(size=10),
      axis.title = element_text(size=18),
      strip.text = element_text(size = 12),
      text = element_text(family = "Arial"),
      panel.grid.major = element_line(color = "gray89"),
      axis.line.x = element_line(color = "gray89"),
      strip.background = element_rect(
        colour = "gray89",
        fill = "gray89",
        linewidth = 0.75
      ))
  
  p_combined <- (p_wp / p_c / p_smooth) + plot_layout(axis_titles = "collect")
  
  ggsave(here("results", "wvs_hist_select.pdf"), plot = p_combined, height = 8, width = 6, units = "in",
         device = cairo_pdf)
  
}


##############
## GWP MAIN
##############

gwp <- readRDS(here("data", "gwp_clean.rds")) %>%
  dplyr::select(country, cantril_today, survey_weight) %>%
  na.omit()

{
  gwp_for_plot <- gwp %>%
    filter(country == "KEN" | country == "COG" |
             country == "ESP" | country == "GBR") %>%
    group_by(country, cantril_today) %>%
    summarize(wtd_count = sum(survey_weight)) %>%
    mutate(wtd_prop = wtd_count / sum(wtd_count)) %>%
    mutate(country_type = case_when(
      country == "KEN" | country == "COG" ~ 'Windowpane',
      country == "ESP" | country == "GBR" ~ 'Smooth + Skew',
      .default = NA
    )) %>%
    mutate(country = case_when(
      country == "KEN" ~ "Kenya",
      country == "COG" ~ "Congo Republic",
      country == "ESP" ~ "Spain",
      country == "GBR" ~ "Great Britain",
      .default = NA
    ))
  
  gwp_wp <- gwp_for_plot %>%
    filter(country_type == 'Windowpane')
  
  gwp_smooth <- gwp_for_plot %>%
    filter(country_type == 'Smooth + Skew')
  
  p_wp <- ggplot(gwp_wp, aes(x = cantril_today, y = wtd_prop)) + 
    geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
    facet_grid(country_type~country) +
    scale_x_continuous(name = "Cantril's Ladder", breaks = c(0,5,10)) +
    scale_y_continuous(name = "Proportion of Responses",
                       labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, .05)),
                       limits = c(0,0.3)) +
    theme_minimal_hgrid() +
    theme(
      axis.text.x = element_blank(),
      axis.ticks.x=element_blank(),
      axis.ticks.y=element_blank(),
      axis.text = element_text(size=10),
      axis.title = element_text(size=18),
      strip.text = element_text(size = 12),
      text = element_text(family = "Arial"),
      panel.grid.major = element_line(color = "gray89"),
      axis.line.x = element_line(color = "gray89"),
      strip.background = element_rect(
        colour = "gray89",
        fill = "gray89",
        linewidth = 0.75
      ))
  

  p_smooth <- ggplot(gwp_smooth, aes(x = cantril_today, y = wtd_prop)) + 
    geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
    facet_grid(country_type~country) +
    scale_x_continuous(name = "Cantril's Ladder", breaks = c(0,5,10)) +
    scale_y_continuous(name = "Proportion of Responses",
                       labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, .05)),
                       limits = c(0,0.3)) +
    theme_minimal_hgrid() +
    theme(
      axis.ticks.x=element_blank(),
      axis.ticks.y=element_blank(),
      axis.text = element_text(size=10),
      axis.title = element_text(size=18),
      strip.text = element_text(size = 12),
      text = element_text(family = "Arial"),
      panel.grid.major = element_line(color = "gray89"),
      axis.line.x = element_line(color = "gray89"),
      strip.background = element_rect(
        colour = "gray89",
        fill = "gray89",
        linewidth = 0.75
      ))
  
  p_combined <- (p_wp / p_smooth) + plot_layout(axis_titles = "collect")
  
  ggsave(here("results", "gwp_hist_select.pdf"), plot = p_combined, height = 5.5, width = 6, units = "in",
         device = cairo_pdf)
  
}



##########################################
#### MAKE HEATMAPS --- WINDOWPANES 
##########################################



##############
## WVS TIDY
##############

wvs <- readRDS(here("data", "wvs_clean.rds")) %>%
  dplyr::select(free_choice, finance_sat, country,
         survey_mode, survey_weight) %>%
  na.omit()

wvs_plot_df <- wvs %>%
  filter(country == "CZE" | country == "ARM") %>%
  mutate(country = case_when(
    country == "CZE" ~ "Czech Republic",
    country == "ARM" ~ "Armenia",
    .default = NA
  )) %>%
  group_by(country, free_choice, finance_sat) %>%
  summarize(weighted_sum = sum(survey_weight), .groups = "drop") %>%
  complete(free_choice, finance_sat, country, fill = list(weighted_sum = 0)) %>%
  ungroup() %>%
  group_by(country) %>%
  mutate(weighted_prop = weighted_sum / sum(weighted_sum)) %>%
  mutate(prop_censored = case_when(
    weighted_prop >= 0.03 ~ 0.03,
    .default = weighted_prop
  ))

wvs_plot_df$country <- factor(wvs_plot_df$country, levels = c("Czech Republic", "Armenia"))


############
## GFS TIDY
############


gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(HAPPY, PHYSICAL_HLTH, country,
         survey_mode, survey_weight) %>%
  na.omit()

gfs_plot_df <- gfs %>%
  filter(country == "HKG" | country == "IND") %>%
  mutate(country = case_when(
    country == "HKG" ~ "Hong Kong",
    country == "IND" ~ "India",
    .default = NA
  )) %>%
  group_by(country, HAPPY, PHYSICAL_HLTH) %>%
  summarize(weighted_sum = sum(survey_weight), .groups = "drop") %>%
  complete(HAPPY, PHYSICAL_HLTH, country, fill = list(weighted_sum = 0)) %>%
  ungroup() %>%
  group_by(country) %>%
  mutate(weighted_prop = weighted_sum / sum(weighted_sum)) %>%
  mutate(prop_censored = case_when(
    weighted_prop >= 0.03 ~ 0.03,
    .default = weighted_prop
  ))

gfs_plot_df$country <- factor(gfs_plot_df$country, levels = c("Hong Kong", "India"))


############
## GWP TIDY
############


gwp <- readRDS(here("data", "gwp_clean.rds")) %>%
  dplyr::select(country, cantril_today, cantril_future, survey_weight) %>%
  na.omit()

gwp_plot_df <- gwp %>%
  filter(country == "GBR" | country == "KEN") %>%
  mutate(country = case_when(
    country == "GBR" ~ "United Kingdom",
    country == "KEN" ~ "Kenya",
    .default = NA
  )) %>%
  group_by(country, cantril_today, cantril_future) %>%
  summarize(weighted_sum = sum(survey_weight), .groups = "drop") %>%
  complete(cantril_today, cantril_future, country, fill = list(weighted_sum = 0)) %>%
  ungroup() %>%
  group_by(country) %>%
  mutate(weighted_prop = weighted_sum / sum(weighted_sum)) %>%
  mutate(prop_censored = case_when(
    weighted_prop >= 0.03 ~ 0.03,
    .default = weighted_prop
  ))

gwp_plot_df$country <- factor(gwp_plot_df$country, levels = c("United Kingdom", "Kenya"))


##############
## WVS PLOTS
##############


# main

ggplot(wvs_plot_df, aes(x = free_choice, y = finance_sat, fill = prop_censored)) +
  geom_tile(color = "white", size = 0.3) +
  scale_fill_gradient(breaks = c(0, 0.01, 0.02, 0.03),
                      labels = c("0%", "1%", "2%", "3%+"),
                      high = darken("#0072B2", .3),
                      low = "#E3EDF3",
                      name = "Proportion of Respondents",
                      guide = guide_colorbar(direction = "horizontal",
                                             title.position = "top",
                                             barwidth = grid::unit(2, "in"),
                                             barheight = grid::unit(0.22, "in"),
                                             theme = theme(
                                               legend.ticks = element_line(color = NA)
                                             ))) +
  facet_wrap(~country) +
  theme_half_open() +
  theme(legend.position = "top",
        strip.background = element_rect(color = "gray89", fill = "gray89"),
        axis.title = element_text(size = 18),
        axis.line.x = element_blank(),
        axis.line.y = element_blank(),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 12),
        strip.text = element_text(size = 16),
        legend.box.spacing = unit(0.3, "cm"),
        text = element_text(family = "Arial"),
        axis.ticks = element_blank()) +
  scale_x_continuous(breaks = c(1,5,10),
                     name = "Freedom of Choice (Self-Reported)",
                     expand = c(0,0)) +
  scale_y_continuous(breaks = c(1,5,10),
                     name = "Financial Satisfaction",
                     expand = c(0,0))

ggsave(here("results", "wvs_compare_main.pdf"), device = cairo_pdf,
       height = 4.7, width = 6.5, units = "in")

# supp - uncensored

ggplot(wvs_plot_df, aes(x = free_choice, y = finance_sat, fill = weighted_prop)) +
  geom_tile(color = "white", size = 0.3) +
  scale_fill_gradient(breaks = c(0, 0.05, 0.1, 0.1347),
                      labels = c("0%", "5%", "10%", "~13.5%"),
                      high = darken("#0072B2", .3),
                      low = "#E3EDF3",
                      name = "Proportion of Respondents",
                      guide = guide_colorbar(direction = "horizontal",
                                             title.position = "top",
                                             barwidth = grid::unit(2, "in"),
                                             barheight = grid::unit(0.22, "in"),
                                             theme = theme(
                                               legend.ticks = element_line(color = NA)
                                             ))) +
  facet_wrap(~country) +
  theme_half_open() +
  theme(legend.position = "top",
        strip.clip = "off",
        strip.background = element_rect(color = "gray89", fill = "gray89"),
        axis.title = element_text(size = 18),
        axis.line.x = element_blank(),
        axis.line.y = element_blank(),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 12),
        strip.text = element_text(size = 16),
        legend.box.spacing = unit(0.3, "cm"),
        text = element_text(family = "Arial"),
        axis.ticks = element_blank()) +
  scale_x_continuous(breaks = c(0,5,10),
                     name = "Freedom of Choice (Self-Reported)",
                     expand = c(0,0)) +
  scale_y_continuous(breaks = c(0,5,10),
                     name = "Financial Satisfaction",
                     expand = c(0,0))

ggsave(here("results", "wvs_compare_uncensor.pdf"), device = cairo_pdf,
       height = 4.7, width = 6.5, units = "in")


##############
## GFS PLOTS
##############


# main

ggplot(gfs_plot_df, aes(x = PHYSICAL_HLTH, y = HAPPY, fill = prop_censored)) +
  geom_tile(color = "white", size = 0.3) +
  scale_fill_gradient(breaks = c(0, 0.01, 0.02, 0.03),
                      labels = c("0%", "1%", "2%", "3%+"),
                      high = darken("#0072B2", .3),
                      low = "#E3EDF3",
                      name = "Proportion of Respondents",
                      guide = guide_colorbar(direction = "horizontal",
                                             title.position = "top",
                                             barwidth = grid::unit(2, "in"),
                                             barheight = grid::unit(0.22, "in"),
                                             theme = theme(
                                               legend.ticks = element_line(color = NA)
                                             ))) +
  facet_wrap(~country) +
  theme_half_open() +
  theme(legend.position = "top",
        strip.background = element_rect(color = "gray89", fill = "gray89"),
        axis.title = element_text(size = 18),
        axis.line.x = element_blank(),
        axis.line.y = element_blank(),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 12),
        strip.text = element_text(size = 16),
        legend.box.spacing = unit(0.3, "cm"),
        text = element_text(family = "Arial"),
        axis.ticks = element_blank()) +
  scale_x_continuous(breaks = c(0,5,10),
                     name = "Physical Health (Self-Reported)",
                     expand = c(0,0)) +
  scale_y_continuous(breaks = c(0,5,10),
                     name = "Happiness",
                     expand = c(0,0))

ggsave(here("results", "gfs_compare_main.pdf"), device = cairo_pdf,
       height = 4.7, width = 6.5, units = "in")

# supp - uncensored

ggplot(gfs_plot_df, aes(x = PHYSICAL_HLTH, y = HAPPY, fill = weighted_prop)) +
  geom_tile(color = "white", size = 0.3) +
  scale_fill_gradient(breaks = c(0, 0.1, 0.2, 0.26),
                      labels = c("0%", "10%", "20%", "~26%"),
                      high = darken("#0072B2", .3),
                      low = "#E3EDF3",
                      name = "Proportion of Respondents",
                      guide = guide_colorbar(direction = "horizontal",
                                             title.position = "top",
                                             barwidth = grid::unit(2, "in"),
                                             barheight = grid::unit(0.22, "in"),
                                             theme = theme(
                                               legend.ticks = element_line(color = NA)
                                             ))) +
  facet_wrap(~country) +
  theme_half_open() +
  theme(legend.position = "top",
        strip.background = element_rect(color = "gray89", fill = "gray89"),
        axis.title = element_text(size = 18),
        axis.line.x = element_blank(),
        axis.line.y = element_blank(),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 12),
        strip.text = element_text(size = 16),
        legend.box.spacing = unit(0.3, "cm"),
        text = element_text(family = "Arial"),
        axis.ticks = element_blank()) +
  scale_x_continuous(breaks = c(0,5,10),
                     name = "Physical Health (Self-Reported)",
                     expand = c(0,0)) +
  scale_y_continuous(breaks = c(0,5,10),
                     name = "Happiness",
                     expand = c(0,0))

ggsave(here("results", "gfs_compare_uncensor.pdf"), device = cairo_pdf,
       height = 4.7, width = 6.5, units = "in")


##############
## GWP PLOTS
##############


# main

ggplot(gwp_plot_df, aes(x = cantril_today, y = cantril_future, fill = prop_censored)) +
  geom_tile(color = "white", size = 0.3) +
  scale_fill_gradient(breaks = c(0, 0.01, 0.02, 0.03),
                      labels = c("0%", "1%", "2%", "3%+"),
                      high = darken("#0072B2", .3),
                      low = "#E3EDF3",
                      name = "Proportion of Respondents",
                      guide = guide_colorbar(direction = "horizontal",
                                             title.position = "top",
                                             barwidth = grid::unit(2, "in"),
                                             barheight = grid::unit(0.22, "in"),
                                             theme = theme(
                                               legend.ticks = element_line(color = NA)
                                             ))) +
  facet_wrap(~country) +
  theme_half_open() +
  theme(legend.position = "top",
        strip.clip = "off",
        strip.background = element_rect(color = "gray89", fill = "gray89"),
        axis.title = element_text(size = 18),
        axis.line.x = element_blank(),
        axis.line.y = element_blank(),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 12),
        strip.text = element_text(size = 16),
        legend.box.spacing = unit(0.3, "cm"),
        text = element_text(family = "Arial"),
        axis.ticks = element_blank()) +
  scale_x_continuous(breaks = c(0,5,10),
                     name = "Current Life Evaluation",
                     expand = c(0,0)) +
  scale_y_continuous(breaks = c(0,5,10),
                     name = "Future Life Evaluation",
                     expand = c(0,0))

ggsave(here("results", "gwp_compare_main.pdf"), device = cairo_pdf,
       height = 4.7, width = 6.5, units = "in")

# supp - uncensored

ggplot(gwp_plot_df, aes(x = cantril_today, y = cantril_future, fill = weighted_prop)) +
  geom_tile(color = "white", size = 0.3) +
  scale_fill_gradient(breaks = c(0, 0.04, 0.08, 0.1196),
                      labels = c("0%", "4%", "8%", "~12%"),
                      high = darken("#0072B2", .3),
                      low = "#E3EDF3",
                      name = "Proportion of Respondents",
                      guide = guide_colorbar(direction = "horizontal",
                                             title.position = "top",
                                             barwidth = grid::unit(2, "in"),
                                             barheight = grid::unit(0.22, "in"),
                                             theme = theme(
                                               legend.ticks = element_line(color = NA)
                                             ))) +
  facet_wrap(~country) +
  theme_half_open() +
  theme(legend.position = "top",
        strip.clip = "off",
        strip.background = element_rect(color = "gray89", fill = "gray89"),
        axis.title = element_text(size = 18),
        axis.line.x = element_blank(),
        axis.line.y = element_blank(),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 12),
        strip.text = element_text(size = 16),
        legend.box.spacing = unit(0.3, "cm"),
        text = element_text(family = "Arial"),
        axis.ticks = element_blank()) +
  scale_x_continuous(breaks = c(0,5,10),
                     name = "Current Life Evaluation",
                     expand = c(0,0)) +
  scale_y_continuous(breaks = c(0,5,10),
                     name = "Future Life Evaluation",
                     expand = c(0,0))

ggsave(here("results", "gwp_compare_uncensor.pdf"), device = cairo_pdf,
       height = 4.7, width = 6.5, units = "in")



######################################################
#### MAKE SCATTERPLOTS --- WP RESPONSE RATE x GDP
######################################################



### TIDYING DATA

## get code for avg prop and respondent rds files

gdp <- readRDS(here("data", "gdp.rds"))

gfs <- readRDS(here("results", "avg_prop_gfs.rds"))
gwp <- readRDS(here("results", "avg_prop_gwp.rds"))
wvs <- readRDS(here("results", "avg_prop_wvs.rds"))

gwp <- left_join(gwp, gdp, by = "country") %>%
  mutate(svy_title = "Gallup World Poll") %>%
  rename(avg_prop_wp = avg_prop)

gfs <- left_join(gfs, gdp, by = "country") %>%
  mutate(svy_title = "Global Flourishing Study") %>%
  rename(avg_prop_wp = avg_prop)

wvs <- left_join(wvs, gdp, by = "country") %>%
  mutate(svy_title = "World Values Survey") %>%
  rename(avg_prop_wp = avg_prop)

for_plot <- bind_rows(gwp, gfs, wvs) %>%
  na.omit()

gfs <- readRDS(here("results", "respondent_gfs.rds"))
gwp <- readRDS(here("results", "respondent_gwp.rds"))
wvs <- readRDS(here("results", "respondent_wvs.rds"))

gwp <- left_join(gwp, gdp, by = "country") %>%
  mutate(svy_title = "Gallup World Poll")

gfs <- left_join(gfs, gdp, by = "country") %>%
  mutate(svy_title = "Global Flourishing Study")

wvs <- left_join(wvs, gdp, by = "country") %>%
  mutate(svy_title = "World Values Survey")

for_plot_2 <- bind_rows(gwp, gfs, wvs) %>%
  na.omit()

gfs <- readRDS(here("results", "respondent_gfs_2.rds"))
gwp <- readRDS(here("results", "respondent_gwp_2.rds"))
wvs <- readRDS(here("results", "respondent_wvs_2.rds"))

gwp <- left_join(gwp, gdp, by = "country") %>%
  mutate(svy_title = "Gallup World Poll")

gfs <- left_join(gfs, gdp, by = "country") %>%
  mutate(svy_title = "Global Flourishing Study")

wvs <- left_join(wvs, gdp, by = "country") %>%
  mutate(svy_title = "World Values Survey")

for_plot_3 <- bind_rows(gwp, gfs, wvs) %>%
  na.omit()

## sorting by strength and shape of association
for_plot$svy_title <- fct_relevel(for_plot$svy_title,
                                  "Global Flourishing Study",
                                  "World Values Survey",
                                  "Gallup World Poll")

for_plot_2$svy_title <- fct_relevel(for_plot_2$svy_title,
                                    "World Values Survey",
                                    "Global Flourishing Study",
                                    "Gallup World Poll")

for_plot_3$svy_title <- fct_relevel(for_plot_3$svy_title,
                                    "World Values Survey",
                                    "Global Flourishing Study",
                                    "Gallup World Poll")

fp_gfs <- for_plot %>%
  filter(svy_title == "Global Flourishing Study")

fp_gwp <- for_plot %>%
  filter(svy_title == "Gallup World Poll")

fp_wvs <- for_plot %>%
  filter(svy_title == "World Values Survey")

##############
## AVG PROP
##############



ggplot(data = for_plot, 
       mapping = aes(x = log_gdp, y = avg_prop_wp)) +
  geom_point(alpha = .65, color = "grey60", size = 4) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~svy_title, scales = "fixed", ncol = 3) +
  theme_minimal_grid() +
  theme(axis.title.x = element_text(
    margin = margin(t = 10)   
  ),
  axis.title.y = element_text(
    margin = margin(r = 10)   
  ),
  axis.title = element_text(size = 20),
  strip.text = element_text(size = 13),
  axis.text = element_text(size = 14),
  text = element_text(family = "Arial"),
  strip.text.x = element_text(hjust = 0.5),
  axis.ticks.x=element_blank(),
  axis.ticks.y=element_blank(),
  panel.border = element_rect(color = "gray80", linewidth = 1),
  panel.grid.major = element_line(color = "gray89"),
  strip.placement = "outside",
  strip.background = element_rect(color = "gray89", fill = "gray89"),
  legend.position = c(.363, .2),
  legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
  legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
  legend.text = element_text(size=12),
  legend.title = element_text(size = 12, face = "bold")) +
  scale_x_continuous(name = "GDP Per Capita (Logged)",
                     breaks = c(5,7,9,11)) +
  scale_y_continuous(name = 'Windowpane \nResponse Rate',
                     labels = scales::percent_format(accuracy = 1),
                     limits = c(.05,0.77),
                     expand = c(0,0))

ggsave(here("results", "prop_gdp.pdf"), height = 3.15, width = 8, units = "in", device = cairo_pdf)


#### TESTING

for_plot_col <- for_plot %>%
  filter(continent != "Oceania")

for_plot_col$svy_title <- fct_recode(for_plot_col$svy_title,
                                     GFS = "Global Flourishing Study",
                                     WVS = "World Values Survey",
                                     GWP = "Gallup World Poll")

for_plot_col$continent <- fct_recode(for_plot_col$continent,
                                     Africa = "Africa",
                                     Asia = "Asia",
                                     Europe = "Europe",
                                     `N. Am.` = "North America",
                                     `S. Am.` = "South America")

ggplot(data = for_plot_col, 
       mapping = aes(x = log_gdp, y = avg_prop_wp, color = continent, shape = continent, fill = continent)) +
  geom_point(alpha = .7, size = 4) +
  scale_shape_manual(values = 21:25) +
  scale_color_OkabeIto(order=c(2, 1, 3, 4, 5), darken = 0.3) +
  scale_fill_OkabeIto(order=c(2, 1, 3, 4, 5), darken = 0.1, alpha = 0.7) +
  facet_grid(continent~svy_title, scales = "fixed") +
  theme_minimal_grid() +
  theme(axis.title.x = element_text(
    margin = margin(t = 10)   
  ),
  axis.title.y = element_text(
    margin = margin(r = 10)   
  ),
  axis.title = element_text(size = 18),
  strip.text = element_text(size = 14),
  text = element_text(family = "Arial"),
  strip.text.x = element_text(hjust = 0.5),
  axis.ticks.x = element_blank(),
  axis.ticks.y = element_blank(),
  strip.placement = "outside",
  strip.background = element_rect(color = "gray89", fill = "gray89"),
  panel.border = element_rect(color = "gray80", linewidth = 1),
  legend.position = "none",
  panel.grid.major = element_line(color = "gray89")
  #legend.direction = "horizontal",
  #legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
  #legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
  #legend.text = element_text(size = 12),
  #legend.title = element_blank()
  ) +
  scale_x_continuous(name = "GDP Per Capita (Logged)",
                     limits = c(5,12.5)) +
  scale_y_continuous(name = 'Windowpane Response Rate',
                     labels = scales::percent_format(accuracy = 1),
                     limits = c(0,0.77),
                     expand = c(0,0))

ggsave(here("results", "prop_gdp_col.pdf"), height = 8, width = 6.75, units = "in", device = cairo_pdf)





#########################
## RESPONDENT-LEVEL 1
#########################



ggplot(data = for_plot_2, mapping = aes(x = log_gdp, y = prop_wp_wt)) +
  geom_point(size = 4, alpha = .8, color = "darkgray", fill = "gray", shape = 21) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~svy_title, scales = "fixed", ncol = 3) +
  theme_minimal_grid() +
  theme(axis.title.x = element_text(
    margin = margin(t = 10)   
  ),
  axis.title.y = element_text(
    margin = margin(r = 10)
  ),
  axis.title = element_text(size=18),
  strip.text = element_text(size = 14),
  text = element_text(family = "Arial"),
  strip.text.x = element_text(hjust = 0.5),
  axis.ticks.x=element_blank(),
  axis.ticks.y=element_blank(),
  strip.placement = "outside",
  strip.background = element_rect(color = "gray89", fill = "gray89"),
  legend.position = c(.363, .2),
  legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
  legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
  legend.text=element_text(size=12),
  legend.title = element_text(size = 12, face = "bold")) +
  scale_x_continuous(name = "GDP Per Capita (Logged)") +
  scale_y_continuous(name = 'Proportion of Total \n Respondents',
                     labels = scales::percent_format(accuracy = 1)) +
  ggtitle("Respondents Who Answer Every SWB \nItem with Windowpane Values, by Country and Survey")

ggsave(here("results", "wp_gdp_respondents_1.pdf"), height = 4, width = 10, units = "in", device = cairo_pdf)



#########################
## RESPONDENT-LEVEL 2
#########################



ggplot(data = for_plot_3, mapping = aes(x = log_gdp, y = prop_wp_wt)) +
  geom_point(size = 4, alpha = .8, color = "darkgray", fill = "gray", shape = 21) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~svy_title, scales = "fixed", ncol = 3) +
  theme_minimal_grid() +
  theme(axis.title.x = element_text(
    margin = margin(t = 10)   
  ),
  axis.title.y = element_text(
    margin = margin(r = 10)
  ),
  axis.title = element_text(size = 18),
  strip.text = element_text(size = 14),
  text = element_text(family = "Arial"),
  strip.text.x = element_text(hjust = 0.5),
  axis.ticks.x = element_blank(),
  axis.ticks.y = element_blank(),
  strip.placement = "outside",
  strip.background = element_rect(color = "gray89", fill = "gray89"),
  legend.position = c(.363, .2),
  legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
  legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
  legend.text=element_text(size = 12),
  legend.title = element_text(size = 12, face = "bold")) +
  scale_x_continuous(name = "GDP Per Capita (Logged)") +
  scale_y_continuous(name = 'Proportion of Total \n Respondents',
                     labels = scales::percent_format(accuracy = 1)) +
  ggtitle("Respondents Who Answer Every SWB Item with Windowpane Values, Excluding \nThose Who Use the Same Value For Every Question, by Country and Survey")

ggsave(here("results", "wp_gdp_respondents_2.pdf"), height = 4, width = 10, units = "in", device = cairo_pdf)



###############################################
#### MAKE SCATTERPLOTS --- COR VS WP PROP
###############################################

## Uses the wp prop only for the two items used

gfs <- readRDS(here("results", "for_cor_plot_gfs.rds")) 

gfs_10 <- readRDS(here("results", "for_cor_plot10_gfs.rds")) %>%
  dplyr::select(country, avg_prop) %>%
  rename(avg_prop_10 = avg_prop)

gfs <- left_join(gfs, gfs_10, by = "country") %>%
  rename(avg_prop_wp = avg_prop) %>%
  mutate(svy_title = "GFS: Physical Health and \nHappiness")

gwp <- readRDS(here("results", "for_cor_plot_gwp.rds")) 

gwp_10 <- readRDS(here("results", "for_cor_plot10_gwp.rds")) %>%
  dplyr::select(country, avg_prop) %>%
  rename(avg_prop_10 = avg_prop)

gwp <- left_join(gwp, gwp_10, by = "country") %>%
  rename(avg_prop_wp = avg_prop) %>%
  mutate(svy_title = "GWP: Current and \nFuture Life Evaluation")

wvs <- readRDS(here("results", "for_cor_plot_wvs.rds")) 

wvs_10 <- readRDS(here("results", "for_cor_plot10_wvs.rds")) %>%
  dplyr::select(country, avg_prop) %>%
  rename(avg_prop_10 = avg_prop)

wvs <- left_join(wvs, wvs_10, by = "country") %>%
  rename(avg_prop_wp = avg_prop) %>%
  mutate(svy_title = "WVS: Free Choice and \nFinancial Satisfaction")

for_plot <- bind_rows(gwp, gfs, wvs) %>%
  na.omit()

for_plot$svy_title <- fct_relevel(for_plot$svy_title, 
                                  "WVS: Free Choice and \nFinancial Satisfaction", 
                                  "GFS: Physical Health and \nHappiness", 
                                  "GWP: Current and \nFuture Life Evaluation")

ggplot(data = for_plot, 
       mapping = aes(x = avg_prop_wp, y = weighted_cor)) +
  geom_point(alpha = .7, color = "grey60", size = 4) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~svy_title, scales = "fixed", ncol = 3) +
  theme_minimal_grid() +
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=18),
        strip.text = element_text(size = 14),
        text = element_text(family = "Arial"),
        strip.text.x = element_text(hjust = 0),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        strip.background = element_rect(colour="gray89", fill="gray89"),
        legend.position = c(.363, .2),
        legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
        legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
        legend.text=element_text(size=12),
        legend.title = element_text(size = 12)) +
  scale_x_continuous(name = "Windowpane Response Rate",
                     labels = scales::percent_format(accuracy = 1),
                     breaks = c(0.2,0.4,0.6)) +
  scale_y_continuous(name = 'Estimated Correlation')

ggsave(here("results", "wp_cor_plot.pdf"), height = 4, width = 10, units = "in", device = cairo_pdf)

ggplot(data = for_plot, 
       mapping = aes(x = avg_prop_wp, y = weighted_beta)) +
  geom_point(alpha = .7, color = "grey60", size = 4) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~svy_title, scales = "fixed", ncol = 3) +
  theme_minimal_grid() +
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=18),
        strip.text = element_text(size = 14),
        text = element_text(family = "Arial"),
        strip.text.x = element_text(hjust = 0),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        strip.background = element_rect(colour="gray89", fill="gray89"),
        legend.position = c(.363, .2),
        legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
        legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
        legend.text=element_text(size=12),
        legend.title = element_text(size = 12)) +
  scale_x_continuous(name = "Windowpane Response Rate",
                     labels = scales::percent_format(accuracy = 1),
                     breaks = c(0.2,0.4,0.6)) +
  scale_y_continuous(name = 'Estimated Coefficient')

ggsave(here("results", "wp_beta_plot.pdf"), height = 4, width = 10, units = "in", device = cairo_pdf)




########################################################
#### MAKE SIDE-BY-SIDE HISTOGRAMS --- MODE COMPARISONS
########################################################



#############
#### GFS
#############



gfs_mode <- readRDS(here("results", "mode_list_gfs.rds"))

# subsetting to plot countries
gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(LIFE_SAT, country,
         survey_mode, survey_weight) %>%
  na.omit() %>%
  filter(country %in% gfs_mode)

gfs_prop <- readRDS(here("results", "full_prop_gfs.rds")) %>%
  filter(varname == "LIFE_SAT" & weighted == 1 & country %in% gfs_mode) 

gfs_country_levels <- gfs_prop %>%
  arrange(desc(prop_window)) %>%
  dplyr::select(country) %>%
  unlist() %>%
  unname()

gfs_for_plot <- gfs %>%
  filter(survey_mode != "CAPI") %>%
  group_by(country, survey_mode, LIFE_SAT) %>%
  summarize(wtd_count = sum(survey_weight),
            unwtd_count = n()) %>%
  mutate(wtd_prop = wtd_count / sum(wtd_count),
         wtd_plot_prop = case_when(
           survey_mode == "CAWI" ~ -1*wtd_prop,
           .default = wtd_prop
         ),
         unwtd_prop = unwtd_count / sum(unwtd_count),
         survey_mode = case_when(
           survey_mode == "CAWI" ~ "Web (CAWI)",
           survey_mode == "CATI" ~ "Phone (CATI)",
           .default = NA
         ))

gfs_for_plot$country <- factor(gfs_for_plot$country, levels = gfs_country_levels)

gfs_for_plot$country <- fct_recode(gfs_for_plot$country,
                                   Argentina = "ARG",
                                   Brazil = "BRA",
                                   Egypt = "EGY",
                                   Indonesia = "IDN",
                                   India = "IND",
                                   Israel = "ISR",
                                   Japan = "JPN",
                                   Kenya = "KEN",
                                   Mexico = "MEX",
                                   Nigeria = "NGA",
                                   Philippines = "PHL",
                                   Poland = "POL",
                                   Turkey = "TUR",
                                   Tanzania = "TZA",
                                   `South Africa` = "ZAF")

gfs_for_plot_1 <- gfs_for_plot %>%
  filter(country %in% c("India", "Tanzania", "Egypt",
                        "Kenya", "Indonesia", "Philippines",
                        "Nigeria", "Turkey", "South Africa",
                        "Mexico", "Brazil", "Argentina"))

gfs_for_plot_2 <- gfs_for_plot %>%
  filter(!country %in% c("India", "Tanzania", "Egypt",
                         "Kenya", "Indonesia", "Philippines",
                         "Nigeria", "Turkey", "South Africa",
                         "Mexico", "Brazil", "Argentina"))

##################################
## GRID -- ALL COUNTRIES -- SUPP
##################################

gfs_for_plot_1$survey_mode <- factor(gfs_for_plot_1$survey_mode, levels = c("Web (CAWI)", "Phone (CATI)"))
gfs_for_plot_2$survey_mode <- factor(gfs_for_plot_2$survey_mode, levels = c("Web (CAWI)", "Phone (CATI)"))

ggplot(gfs_for_plot_1, aes(x = LIFE_SAT, y = wtd_plot_prop, fill = survey_mode)) + 
  geom_col(width = 0.85) +
  facet_wrap(~country, ncol = 3) +
  coord_flip() +
  scale_x_continuous(name = "Life Satisfaction", breaks = c(0,5,10), expand = expansion(mult = 0.03)) +
  scale_y_continuous(name = "Proportion of Responses by Mode",
                     labels = ~scales::percent(abs(.), accuracy = 1),
                     limits = c(-.5,.5),
                     breaks = c(-.3, 0, .3)) +
  scale_fill_manual(values = c("#0072B2", "#D55E00"), name = "Survey Mode") +
  theme_minimal_grid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.line.y.left = element_blank(),
    axis.text = element_text(size=10),
    axis.title = element_text(size=16),
    strip.text = element_text(size = 12),
    text = element_text(family = "Arial"),
    legend.position = "top",
    legend.title = element_text(size = 14),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    )) +
  guides(fill = guide_legend(title.position = "top"))

ggsave(here("results", "hist_mode_wp.pdf"), height = 8.3, width = 6, units = "in",
       device = cairo_pdf)

ggplot(gfs_for_plot_2, aes(x = LIFE_SAT, y = wtd_plot_prop, fill = survey_mode)) + 
  geom_col(width = 0.85) +
  facet_wrap(~country, ncol = 3) +
  coord_flip() +
  scale_x_continuous(name = "Life Satisfaction", breaks = c(0,5,10), expand = expansion(mult = 0.03)) +
  scale_y_continuous(name = "Proportion of Responses by Mode",
                     labels = ~scales::percent(abs(.), accuracy = 1),
                     limits = c(-.31,.31),
                     breaks = c(-.25,0,.25)) +
  scale_fill_manual(values = c("#0072B2", "#D55E00"), name = "Survey Mode") +
  theme_minimal_grid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.line.y.left = element_blank(),
    axis.text = element_text(size=10),
    axis.title = element_text(size=14),
    strip.text = element_text(size = 12),
    text = element_text(family = "Arial"),
    legend.position = "top",
    legend.title = element_text(size = 14),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    )) +
  guides(fill = guide_legend(title.position = "top"))

ggsave(here("results", "hist_mode_nwp.pdf"), height = 3.2, width = 6, units = "in",
       device = cairo_pdf)


#############
#### GWP
#############

gwp_mode <- readRDS(here("results", "mode_list_gwp.rds"))

# subsetting to plot countries
gwp <- readRDS(here("data", "gwp_clean.rds")) %>%
  dplyr::select(cantril_today, country,
         survey_mode, survey_weight) %>%
  na.omit() %>%
  filter(country %in% gwp_mode)

gwp_prop <- readRDS(here("results", "full_prop_gwp.rds")) %>%
  filter(varname == "cantril_today" & weighted == 1 & country %in% gwp_mode) 

gwp_country_levels <- gwp_prop %>%
  arrange(desc(prop_window)) %>%
  dplyr::select(country) %>%
  unlist() %>%
  unname()

gwp_for_plot <- gwp %>%
  group_by(country, survey_mode, cantril_today) %>%
  summarize(wtd_count = sum(survey_weight),
            unwtd_count = n()) %>%
  mutate(wtd_prop = wtd_count / sum(wtd_count),
         wtd_plot_prop = case_when(
           survey_mode == "Web" ~ -1*wtd_prop,
           .default = wtd_prop
         ),
         unwtd_prop = unwtd_count / sum(unwtd_count),
         survey_mode = case_when(
           survey_mode == "Web" ~ "Web (CAWI)",
           survey_mode == "Telephone" ~ "Phone (CATI)",
           .default = NA
         ))

gwp_for_plot$country <- factor(gwp_for_plot$country, levels = gwp_country_levels)

##################################
## GRID -- ALL COUNTRIES -- SUPP
##################################

gwp_for_plot$survey_mode <- factor(gwp_for_plot$survey_mode, levels = c("Web (CAWI)", "Phone (CATI)"))

ggplot(gwp_for_plot, aes(x = cantril_today, y = wtd_plot_prop, fill = survey_mode)) + 
  geom_col(width = 0.75) +
  facet_wrap(~country, ncol = 5) +
  coord_flip() +
  scale_x_continuous(name = "Cantril’s Ladder", breaks = c(0,5,10), expand = expansion(mult = 0.03)) +
  scale_y_continuous(name = "Proportion of Responses by Mode",
                     labels = ~scales::percent(abs(.), accuracy = 1),
                     limits = c(-.4,.4),
                     breaks = c(-.25, 0, .25)) +
  scale_fill_manual(values = c("#0072B2", "#D55E00"), name = "Survey Mode") +
  theme_minimal_grid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.line.y.left = element_blank(),
    axis.text = element_text(size=10),
    axis.title = element_text(size=18),
    strip.text = element_text(size = 12),
    text = element_text(family = "Arial"),
    legend.position = "inside",
    legend.position.inside = c(0.35, 0.065),
    legend.direction = "horizontal",
    legend.title = element_text(size = 14),
    legend.margin = margin(7, 7, 7, 7),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ),
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.5
    )) +
  guides(
    fill = guide_legend(
      nrow = 1,
      title.position = "top"
    )
  )

ggsave(here("results", "hist_mode_gwp.pdf"), height = 9, width = 7, units = "in",
       device = cairo_pdf)






##############################################################
#### MAKE SIDE-BY-SIDE HISTOGRAMS --- NO EFFECT OF WEIGHTING
##############################################################



# very inefficient code
get_wtd_hist <- function(weight_name, mc = FALSE) {
  
  gfs_mode <- readRDS(here("results", "mode_list_gfs.rds"))
  
  # subsetting to plot countries
  gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
    dplyr::select(LIFE_SAT, country,
           survey_mode, survey_weight) %>%
    na.omit() %>%
    filter(country %in% gfs_mode)
  
  gfs_prop <- readRDS(here("results", "full_prop_gfs.rds")) %>%
    filter(varname == "LIFE_SAT" & weighted == 1 & country %in% gfs_mode) 
  
  gfs_country_levels <- gfs_prop %>%
    arrange(desc(prop_window)) %>%
    dplyr::select(country) %>%
    unlist() %>%
    unname()
  
  gfs_for_plot <- gfs %>%
    filter(survey_mode != "CAPI") %>%
    group_by(country, survey_mode, LIFE_SAT) %>%
    summarize(wtd_count = sum(survey_weight),
              unwtd_count = n()) %>%
    mutate(wtd_prop = wtd_count / sum(wtd_count),
           wtd_plot_prop = case_when(
             survey_mode == "CAWI" ~ -1*wtd_prop,
             .default = wtd_prop
           ),
           unwtd_prop = unwtd_count / sum(unwtd_count),
           survey_mode = case_when(
             survey_mode == "CAWI" ~ "Web (CAWI)",
             survey_mode == "CATI" ~ "Phone (CATI)",
             .default = NA
           ))
  
  gfs_for_plot$country <- factor(gfs_for_plot$country, levels = gfs_country_levels)
  
  gfs_for_plot_2 <- gfs_for_plot
  
  ## getting histogram data for re-weighted phone responses
  
  gfs <- readRDS(here("results", "reweighted_mode.rds"))
  
  if (mc == TRUE) {
    
    gfs <- readRDS(here("results", "reweighted_mode_mc.rds"))
    
  }
  
  gfs_prop <- readRDS(here("results", "full_prop_gfs.rds")) %>%
    filter(varname == "LIFE_SAT" & weighted == 1 & country %in% gfs_mode) 

  gfs_country_levels <- gfs_prop %>%
    arrange(desc(prop_window)) %>%
    dplyr::select(country) %>%
    unlist() %>%
    unname()
  
  gfs_for_plot <- gfs %>%
    filter(survey_mode != "CAPI") %>%
    group_by(country, survey_mode, LIFE_SAT) %>%
    summarize(wtd_count = sum(!!sym(weight_name))) %>%
    mutate(wtd_prop = wtd_count / sum(wtd_count),
           wtd_plot_prop = case_when(
             survey_mode == "CAWI" ~ -1*wtd_prop,
             .default = wtd_prop
           ),
           survey_mode = case_when(
             survey_mode == "CAWI" ~ "Web (CAWI)",
             survey_mode == "CATI" ~ "Phone (CATI)",
             .default = NA
           ))
  
  gfs_for_plot$country <- factor(gfs_for_plot$country, levels = gfs_country_levels)
  
  ## merging unweighted phone data w/ weighted phone data
  
  gfs_for_plot_2 <- gfs_for_plot_2 %>%
    group_by(country) %>%
    filter(survey_mode == "Phone (CATI)") %>%
    dplyr::select(country, survey_mode, LIFE_SAT, unwtd_prop) %>%
    rename(hist_prop = unwtd_prop) %>%
    mutate(wtd = 0)
  
  gfs_for_plot <- gfs_for_plot %>%
    group_by(country) %>%
    filter(survey_mode == "Phone (CATI)") %>%
    dplyr::select(country, survey_mode, LIFE_SAT, wtd_prop) %>%
    rename(hist_prop = wtd_prop) %>%
    mutate(wtd = 1)
  
  gfs_plot_df <- bind_rows(gfs_for_plot, gfs_for_plot_2) %>%
    mutate(plot_prop = case_when(
      wtd == 1 ~ -1*hist_prop,
      .default = hist_prop
    ),
    wtd = case_when(
      wtd == 0 ~ "Phone Responses, \nUnweighted",
      .default = "Phone Responses, Reweighted to \nMatch Web Survey Demographics"
    ))
  
  gfs_plot_df <- gfs_plot_df %>%
    filter(!country %in% c("JPN", "ISR", "POL"))
  
  gfs_plot_df$wtd <- factor(gfs_plot_df$wtd, 
                            levels = c("Phone Responses, Reweighted to \nMatch Web Survey Demographics",
                                       "Phone Responses, \nUnweighted"))
  
  gfs_plot_df$country <- fct_recode(gfs_plot_df$country,
                                    Argentina = "ARG",
                                    Brazil = "BRA",
                                    Egypt = "EGY",
                                    Indonesia = "IDN",
                                    India = "IND",
                                    Kenya = "KEN",
                                    Mexico = "MEX",
                                    Nigeria = "NGA",
                                    Philippines = "PHL",
                                    Turkey = "TUR",
                                    Tanzania = "TZA",
                                    `South Africa` = "ZAF")
  
  if (mc == TRUE) {
    gfs_plot_df <- gfs_plot_df[!gfs_plot_df$country %in% c("Indonesia", "Tanzania"),]
  }
  
  ggplot(gfs_plot_df, aes(x = LIFE_SAT, y = plot_prop, fill = wtd)) + 
    geom_col(width = 0.87, key_glyph = draw_key_point) +
    facet_wrap(~country, ncol = 3) +
    coord_flip() +
    scale_x_continuous(name = "Life Satisfaction", breaks = c(0,5,10), expand = expansion(mult = 0.015)) +
    scale_y_continuous(name = "Proportion of Responses",
                       labels = ~scales::percent(abs(.), accuracy = 1),
                       limits = c(-.5,.5),
                       breaks = c(-.3,0,.3)) +
    scale_fill_manual(values = c("#56B4E9", "#009E73")) +
    theme_minimal_grid() +
    theme(
      axis.ticks.x=element_blank(),
      axis.ticks.y=element_blank(),
      axis.line.y.left = element_blank(),
      axis.text = element_text(size=10),
      axis.title = element_text(size=16),
      strip.text = element_text(size = 12),
      text = element_text(family = "Arial"),
      legend.position = "top",
      legend.title = element_blank(),
      strip.background = element_rect(
        colour = "gray89",
        fill = "gray89",
        linewidth = 0.75
      )) +
    guides(fill = guide_legend(title.position = "top",
                               override.aes = list(
                                 shape = 22,
                                 size = 7,
                                 color = NA
                               )))
  
  plot_name <- paste0("hist_grid_", weight_name, ".pdf")
  
  ggsave(here("results", plot_name), height = 8.2, width = 6, units = "in",
         device = cairo_pdf)

}

map(.x = c("linear_weights", "rake_weights", 
           "trimmed_lin_weights", "trimmed_rake_weights"),
    .f = ~get_wtd_hist(weight_name = .x))

map(.x = c("multical_weights", "trimmed_mult_weights"),
    .f = ~get_wtd_hist(weight_name = .x, mc = TRUE))


#########################################
### POLYCHORIC vs. CLASSICAL COMPARISON
#########################################

# PURPOSE, HOPE FUTURE

gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(LIFE_PURPOSE, HOPE_FUTURE, country,
                survey_mode, survey_weight) %>%
  na.omit()

compare_df <- gfs %>%
  group_by(country) %>%
  summarize(est_cor = cor(LIFE_PURPOSE, HOPE_FUTURE),
            est_poly = polychor(LIFE_PURPOSE, HOPE_FUTURE))

gdp <- readRDS(here("data", "gdp.rds"))

compare_df <- left_join(compare_df, gdp, by = "country")

for_plot <- compare_df %>%
  pivot_longer(cols = c(est_cor, est_poly),
               names_to = "estimator",
               values_to = "est")

for_plot$estimator <- factor(for_plot$estimator)

for_plot$estimator <- fct_recode(for_plot$estimator, 
                                 `Classic` = "est_cor", 
                                 `Polychoric` = "est_poly")

ggplot(data = for_plot, 
       mapping = aes(x = log_gdp, y = est)) +
  geom_point(alpha = .7, color = "grey60", size = 4) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~estimator) +
  theme_minimal_grid() +
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=18),
        strip.text = element_text(size = 14),
        strip.clip = "off",
        text = element_text(family = "Arial"),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.border = element_rect(color = "gray85", linewidth = 1),
        strip.background = element_rect(colour="gray89", fill="gray89"),
        legend.position = c(.363, .2),
        legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
        legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
        legend.text=element_text(size=12),
        legend.title = element_text(size = 12, face = "bold")) +
  scale_x_continuous(name = "GDP Per Capita (Logged)",
                     breaks = c(7,9,11)) +
  scale_y_continuous(name = "Estimated Correlation",
                     breaks = c(0.4,0.6,0.8)) +
  ggtitle("Country-Level Correlations Between \nSense of Purpose and Hope for the Future")

ggsave(here("results", "poly_cor_ph.pdf"), height = 4.1, width = 7, units = "in",
       device = cairo_pdf)


#########################################
### FULL SAMPLE VS. WEB ONLY
#########################################

# PURPOSE, HOPE FUTURE

gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(LIFE_PURPOSE, HOPE_FUTURE, country,
                survey_mode, survey_weight) %>%
  na.omit()

gfs_web <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(LIFE_PURPOSE, HOPE_FUTURE, country,
                survey_mode, survey_weight) %>%
  filter(survey_mode == "CAWI") %>%
  na.omit()

compare_df <- gfs %>%
  group_by(country) %>%
  summarize(est_cor = cor(LIFE_PURPOSE, HOPE_FUTURE))

compare_df_web <- gfs_web %>%
  group_by(country) %>%
  summarize(est_cor_web = cor(LIFE_PURPOSE, HOPE_FUTURE))

compare_df <- left_join(compare_df, compare_df_web, by = "country")

gdp <- readRDS(here("data", "gdp.rds"))

compare_df <- left_join(compare_df, gdp, by = "country")

for_plot <- compare_df %>%
  pivot_longer(cols = c(est_cor, est_cor_web),
               names_to = "subsamp",
               values_to = "est")

for_plot$subsamp <- factor(for_plot$subsamp)

for_plot$subsamp <- fct_recode(for_plot$subsamp, 
                               `Full Sample` = "est_cor", 
                               `Web Sample Only` = "est_cor_web")

ggplot(data = for_plot, 
       mapping = aes(x = log_gdp, y = est)) +
  geom_point(alpha = .7, color = "grey60", size = 4) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~subsamp) +
  theme_minimal_grid() +
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=18),
        strip.text = element_text(size = 14),
        strip.clip = "off",
        text = element_text(family = "Arial"),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.border = element_rect(color = "gray85", linewidth = 1),
        strip.background = element_rect(colour="gray89", fill="gray89"),
        legend.position = c(.363, .2),
        legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
        legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
        legend.text=element_text(size=12),
        legend.title = element_text(size = 12, face = "bold")) +
  scale_x_continuous(name = "GDP Per Capita (Logged)",
                     breaks = c(7,9,11)) +
  scale_y_continuous(name = "Estimated Correlation",
                     breaks = c(0.4,0.6,0.8)) +
  ggtitle("Country-Level Correlations Between \nSense of Purpose and Hope for the Future")

ggsave(here("results", "web_cor_ph.pdf"), height = 4.1, width = 7, units = "in",
       device = cairo_pdf)

##########################################
#### SUPPLEMENT -- PURPOSE AND LIFE SAT
##########################################

gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(LIFE_PURPOSE, LIFE_SAT, country,
                survey_mode, survey_weight) %>%
  na.omit()

compare_df <- gfs %>%
  group_by(country) %>%
  summarize(est_cor = cor(LIFE_PURPOSE, LIFE_SAT),
            est_poly = polychor(LIFE_PURPOSE, LIFE_SAT))

gdp <- readRDS(here("data", "gdp.rds"))

compare_df <- left_join(compare_df, gdp, by = "country")

for_plot <- compare_df %>%
  pivot_longer(cols = c(est_cor, est_poly),
               names_to = "estimator",
               values_to = "est")

for_plot$estimator <- factor(for_plot$estimator)

for_plot$estimator <- fct_recode(for_plot$estimator, 
                                 `Classic` = "est_cor", 
                                 `Polychoric` = "est_poly")

ggplot(data = for_plot, 
       mapping = aes(x = log_gdp, y = est)) +
  geom_point(alpha = .7, color = "grey60", size = 4) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~estimator) +
  theme_minimal_grid() +
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=18),
        strip.text = element_text(size = 14),
        strip.clip = "off",
        text = element_text(family = "Arial"),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.border = element_rect(color = "gray85", linewidth = 1),
        strip.background = element_rect(colour="gray89", fill="gray89"),
        legend.position = c(.363, .2),
        legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
        legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
        legend.text=element_text(size=12),
        legend.title = element_text(size = 12, face = "bold")) +
  scale_x_continuous(name = "GDP Per Capita (Logged)",
                     breaks = c(7,9,11)) +
  scale_y_continuous(name = "Estimated Correlation",
                     breaks = c(0.2,0.4,0.6)) +
  ggtitle("Country-Level Correlations Between \nSense of Purpose and Life Satisfaction")

ggsave(here("results", "poly_cor_ps.pdf"), height = 4.1, width = 7, units = "in",
       device = cairo_pdf)

gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(LIFE_PURPOSE, LIFE_SAT, country,
                survey_mode, survey_weight) %>%
  na.omit()

gfs_web <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(LIFE_PURPOSE, LIFE_SAT, country,
                survey_mode, survey_weight) %>%
  filter(survey_mode == "CAWI") %>%
  na.omit()

compare_df <- gfs %>%
  group_by(country) %>%
  summarize(est_cor = cor(LIFE_PURPOSE, LIFE_SAT))

compare_df_web <- gfs_web %>%
  group_by(country) %>%
  summarize(est_cor_web = cor(LIFE_PURPOSE, LIFE_SAT))

compare_df <- left_join(compare_df, compare_df_web, by = "country")

gdp <- readRDS(here("data", "gdp.rds"))

compare_df <- left_join(compare_df, gdp, by = "country")

for_plot <- compare_df %>%
  pivot_longer(cols = c(est_cor, est_cor_web),
               names_to = "subsamp",
               values_to = "est")

for_plot$subsamp <- factor(for_plot$subsamp)

for_plot$subsamp <- fct_recode(for_plot$subsamp, 
                               `Full Sample` = "est_cor", 
                               `Web Sample Only` = "est_cor_web")

ggplot(data = for_plot, 
       mapping = aes(x = log_gdp, y = est)) +
  geom_point(alpha = .7, color = "grey60", size = 4) +
  geom_smooth(color = "#0072B2", se = FALSE, linewidth = 1, show.legend = FALSE, span = 1) +
  facet_wrap(~subsamp) +
  theme_minimal_grid() +
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=18),
        strip.text = element_text(size = 14),
        strip.clip = "off",
        text = element_text(family = "Arial"),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.border = element_rect(color = "gray85", linewidth = 1),
        strip.background = element_rect(colour="gray89", fill="gray89"),
        legend.position = c(.363, .2),
        legend.box.background = element_rect(fill = "white", color = "black", linewidth = .5),
        legend.box.margin = margin(t = .2, r = .2, b = .2, l = .2, unit = "cm"),
        legend.text=element_text(size=12),
        legend.title = element_text(size = 12, face = "bold")) +
  scale_x_continuous(name = "GDP Per Capita (Logged)",
                     breaks = c(7,9,11)) +
  scale_y_continuous(name = "Estimated Correlation",
                     breaks = c(0.2,0.4,0.6))  +
  ggtitle("Country-Level Correlations Between \nSense of Purpose and Life Satisfaction")

ggsave(here("results", "web_cor_ps.pdf"), height = 4.1, width = 7, units = "in",
       device = cairo_pdf)

#######################################
#### APPENDIX -- HISTOGRAMS FULL GRID
#######################################



########
## GFS
########

gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(LIFE_SAT, country,
         survey_mode, survey_weight) %>%
  na.omit()

gfs_for_plot <- gfs %>%
  group_by(country, LIFE_SAT) %>%
  summarize(wtd_count = sum(survey_weight)) %>%
  mutate(wtd_prop = wtd_count / sum(wtd_count))

gfs_prop <- readRDS(here("results", "full_prop_gfs.rds")) %>%
  filter(weighted == 1, varname == "LIFE_SAT") %>%
  mutate(country_pct = paste0(country, " (", 
                              round(prop_window*100, digits = 0), 
                              "%)")) %>%
  arrange(desc(prop_window)) %>%
  dplyr::select(country, country_pct)

gfs_for_plot$country <- factor(gfs_for_plot$country, levels = unname(unlist(gfs_prop$country)), 
                               labels = unname(unlist(gfs_prop$country_pct)))

ggplot(gfs_for_plot, aes(x = LIFE_SAT, y = wtd_prop)) + 
  geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
  facet_wrap(~country, ncol = 4) +
  scale_x_continuous(name = "Life Satisfaction", breaks = c(0,5,10)) +
  scale_y_continuous(name = "Proportion of Responses",
                     labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, .05))) +
  theme_minimal_hgrid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.text = element_text(size=8),
    axis.title = element_text(size=16),
    strip.text = element_text(size = 10),
    text = element_text(family = "Arial"),
    panel.grid.major = element_line(color = "gray89"),
    axis.line.x = element_line(color = "gray89"),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ))

ggsave(here("results", "gfs_hist_grid.pdf"), height = 8, width = 6, units = "in",
       device = cairo_pdf)

## GRID FOR CANTRIL IN GFS

gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(WB_TODAY, country,
                survey_mode, survey_weight) %>%
  na.omit()

gfs_for_plot <- gfs %>%
  group_by(country, WB_TODAY) %>%
  summarize(wtd_count = sum(survey_weight)) %>%
  mutate(wtd_prop = wtd_count / sum(wtd_count))

gfs_prop <- readRDS(here("results", "full_prop_gfs.rds")) %>%
  filter(weighted == 1, varname == "WB_TODAY") %>%
  mutate(country_pct = paste0(country, " (", 
                              round(prop_window*100, digits = 0), 
                              "%)")) %>%
  arrange(desc(prop_window)) %>%
  dplyr::select(country, country_pct)

gfs_for_plot$country <- factor(gfs_for_plot$country, levels = unname(unlist(gfs_prop$country)), 
                               labels = unname(unlist(gfs_prop$country_pct)))

ggplot(gfs_for_plot, aes(x = WB_TODAY, y = wtd_prop)) + 
  geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
  facet_wrap(~country, ncol = 4) +
  scale_x_continuous(name = "Cantril's Ladder", breaks = c(0,5,10)) +
  scale_y_continuous(name = "Proportion of Responses",
                     labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, .05))) +
  theme_minimal_hgrid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.text = element_text(size=8),
    axis.title = element_text(size=16),
    strip.text = element_text(size = 10),
    text = element_text(family = "Arial"),
    panel.grid.major = element_line(color = "gray89"),
    axis.line.x = element_line(color = "gray89"),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ))

ggsave(here("results", "gfs_hist_grid_cantril.pdf"), height = 8, width = 6, units = "in",
       device = cairo_pdf)

## five cat

get_fivecat_hist <- function(var_name, good_name) {
  
  gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
    dplyr::select(!!sym(var_name), country,
           survey_mode, survey_weight) %>%
    na.omit()
  
  gfs_for_plot <- gfs %>%
    group_by(country, !!sym(var_name)) %>%
    summarize(wtd_count = sum(survey_weight)) %>%
    mutate(wtd_prop = wtd_count / sum(wtd_count))
  
  gfs_prop <- readRDS(here("results", "avg_prop_gfs.rds")) %>%
    mutate(country_pct = paste0(country, " (", 
                                round(avg_prop*100, digits = 0), 
                                "%)")) %>%
    arrange(desc(avg_prop)) %>%
    dplyr::select(country, country_pct)
  
  gfs_for_plot$country <- factor(gfs_for_plot$country, levels = unname(unlist(gfs_prop$country)), 
                                 labels = unname(unlist(gfs_prop$country_pct)))
  
  ggplot(gfs_for_plot, aes(x = !!sym(var_name), y = wtd_prop)) + 
    geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
    facet_wrap(~country, ncol = 4) +
    scale_x_continuous(name = good_name, breaks = c(1,3,5)) +
    scale_y_continuous(name = "Proportion of Responses",
                       labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, .05))) +
    theme_minimal_hgrid() +
    theme(
      axis.ticks.x=element_blank(),
      axis.ticks.y=element_blank(),
      axis.text = element_text(size=8),
      axis.title = element_text(size=16),
      strip.text = element_text(size = 10),
      text = element_text(family = "Arial"),
      panel.grid.major = element_line(color = "gray89"),
      axis.line.x = element_line(color = "gray89"),
      strip.background = element_rect(
        colour = "gray89",
        fill = "gray89",
        linewidth = 0.75
      ))
  
  plot_name <- paste0("gfs_hist_", var_name, ".pdf")
  
  ggsave(here("results", plot_name), height = 8, width = 6, units = "in",
         device = cairo_pdf)
  
  
}

var_vec <- c("TRUST_PEOPLE", "HEALTH_GROWUP", "APPROVE_GOVT", "INCOME_DIFF", "OBEY_LAW")
good_vec <- c("Number of People in Country Who \nTrust One Another (1 = All, 5 = None)",
              "Health When Growing Up \n(1 = Excellent, 5 = Poor)",
              "National Government Approval \n(1 = Strongly Approve, 5 = Strongly Disapprove)",
              "Government Should Reduce Income \nInequality (1 = Strongly Agree, 5 = Strongly Disagree)",
              "Law Should Always Be Obeyed \n(1 = Strongly Agree, 5 = Strongly Disagree)")

map2(.x = var_vec,
     .y = good_vec,
     .f = ~get_fivecat_hist(var_name = .x,
                            good_name = .y))

########
## WVS
########


wvs <- readRDS(here("data", "wvs_clean.rds")) %>%
  dplyr::select(life_sat, country,
         survey_mode, survey_weight) %>%
  na.omit()

wvs_for_plot <- wvs %>%
  group_by(country, life_sat) %>%
  summarize(wtd_count = sum(survey_weight)) %>%
  mutate(wtd_prop = wtd_count / sum(wtd_count))

wvs_prop <- readRDS(here("results", "full_prop_wvs.rds")) %>%
  filter(weighted == 1, varname == "life_sat") %>%
  mutate(country_pct = paste0(country, " (", 
                              round(prop_window*100, digits = 0), 
                              "%)")) %>%
  arrange(desc(prop_window)) %>%
  dplyr::select(country, country_pct)

wvs_for_plot$country <- factor(wvs_for_plot$country, levels = unname(unlist(wvs_prop$country)), 
                               labels = unname(unlist(wvs_prop$country_pct)))

ggplot(wvs_for_plot, aes(x = life_sat, y = wtd_prop)) + 
  geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
  facet_wrap(~country, ncol = 7) +
  scale_x_continuous(name = "Life Satisfaction", breaks = c(1,5,10)) +
  scale_y_continuous(name = "Proportion of Responses",
                     labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, .05))) +
  theme_minimal_hgrid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.text = element_text(size=8),
    axis.title = element_text(size=16),
    strip.text = element_text(size = 8),
    text = element_text(family = "Arial"),
    panel.grid.major = element_line(color = "gray89"),
    axis.line.x = element_line(color = "gray89"),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ))

ggsave(here("results", "wvs_hist_grid.pdf"), height = 9, width = 7, units = "in",
       device = cairo_pdf)


########
## GWP
########


gwp <- readRDS(here("data", "gwp_clean.rds")) %>%
  dplyr::select(country, cantril_today, survey_weight) %>%
  na.omit()

gwp_for_plot <- gwp %>%
  group_by(country, cantril_today) %>%
  summarize(wtd_count = sum(survey_weight)) %>%
  mutate(wtd_prop = wtd_count / sum(wtd_count))

gwp_prop <- readRDS(here("results", "full_prop_gwp.rds")) %>%
  filter(weighted == 1, varname == "cantril_today") %>%
  mutate(country_pct = paste0(country, " (", 
                              round(prop_window*100, digits = 0), 
                              "%)")) %>%
  arrange(desc(prop_window)) %>%
  dplyr::select(country, country_pct)

gwp_for_plot$country <- factor(gwp_for_plot$country, levels = unname(unlist(gwp_prop$country)), 
                               labels = unname(unlist(gwp_prop$country_pct)))

gwp_first <- unname(unlist(gwp_prop$country_pct))[1:81]

gwp_1 <- gwp_for_plot %>%
  filter(country %in% gwp_first)

ggplot(gwp_1, aes(x = cantril_today, y = wtd_prop)) + 
  geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
  facet_wrap(~country, ncol = 9) +
  scale_x_continuous(name = "Cantril's Ladder", breaks = c(0,5,10)) +
  scale_y_continuous(name = "Proportion of Responses",
                     labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, .05))) +
  theme_minimal_hgrid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.text = element_text(size=6),
    axis.title = element_text(size=16),
    strip.text = element_text(size = 8),
    text = element_text(family = "Arial"),
    panel.grid.major = element_line(color = "gray89"),
    axis.line.x = element_line(color = "gray89"),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ))

ggsave(here("results", "gwp_hist_grid.pdf"), height = 8.7, width = 7, units = "in",
       device = cairo_pdf)

gwp_2 <- gwp_for_plot %>%
  filter(!(country %in% gwp_first))

ggplot(gwp_2, aes(x = cantril_today, y = wtd_prop)) + 
  geom_col(fill = lighten(desaturate("#56B4E9", .2),.2)) +
  facet_wrap(~country, ncol = 9) +
  scale_x_continuous(name = "Cantril's Ladder", breaks = c(0,5,10)) +
  scale_y_continuous(name = "Proportion of Responses",
                     labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, .05))) +
  theme_minimal_hgrid() +
  theme(
    axis.ticks.x=element_blank(),
    axis.ticks.y=element_blank(),
    axis.text = element_text(size=6),
    axis.title = element_text(size=16),
    strip.text = element_text(size = 8),
    text = element_text(family = "Arial"),
    panel.grid.major = element_line(color = "gray89"),
    axis.line.x = element_line(color = "gray89"),
    strip.background = element_rect(
      colour = "gray89",
      fill = "gray89",
      linewidth = 0.75
    ))

ggsave(here("results", "gwp_hist_grid_2.pdf"), height = 7.2, width = 7, units = "in",
       device = cairo_pdf)



#######################################
#### SCATTERPLOTS --- FROM HEAT PAIRS
#######################################

## saved as jpg; vector-imaging makes the files too large for this number of points

########
## GWP
########


gwp <- readRDS(here("data", "gwp_clean.rds")) %>%
  dplyr::select(cantril_today, cantril_future, country) %>%
  na.omit()

gwp_prop <- readRDS(here("results", "avg_prop_gwp.rds"))

gwp_country_order <- gwp_prop %>%
  mutate(country_pct = paste0(country, " (", 
                              round(avg_prop*100, digits = 0), 
                              "%)")) %>%
  arrange(desc(avg_prop)) %>%
  dplyr::select(country, country_pct) 

gwp$country <- factor(gwp$country, levels = unname(unlist(gwp_country_order$country)), 
                      labels = unname(unlist(gwp_country_order$country_pct)))

top_countries <- gwp_country_order$country_pct[1:81]

gwp_first <- gwp %>%
  filter(country %in% top_countries)

set.seed(1)

ggplot(gwp_first, aes(x = cantril_today, y = cantril_future)) +
  geom_jitter(alpha = 0.1, color = "#0072B250", size = 0.1) +
  geom_smooth(
    method = 'lm', se = FALSE, size = 1.25, color = '#D55E00',
    fullrange = TRUE
  ) + 
  facet_wrap(~country, ncol = 9) +
  theme_minimal_grid() +
  theme(legend.position = "none",
        axis.text=element_blank(),
        axis.title=element_text(size=20),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.background = element_rect(color = "gray", fill = "white"),
        strip.placement = "outside",
        strip.background = element_rect(colour="white", fill="white"),
        strip.text = element_text(size = 9),
        text = element_text(family = "Arial")) +
  scale_x_continuous(name = expression(paste("Current Life Evaluation (0", "\U2012", "10)", sep = ""))) +
  scale_y_continuous(name = expression(paste("Future Life Evaluation (0", "\U2012", "10)", sep = "")))

ggsave(here("results", "gwp_grid_1_with.jpg"), height = 9, width = 7.2, units = "in",
       dpi = 150)

set.seed(1)

ggplot(gwp_first, aes(x = cantril_today, y = cantril_future)) +
  geom_jitter(alpha = 0.1, color = "#0072B250", size = 0.1) +
  facet_wrap(~country, ncol = 9) +
  theme_minimal_grid() +
  theme(legend.position = "none",
        axis.text=element_blank(),
        axis.title=element_text(size=20),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.background = element_rect(color = "gray", fill = "white"),
        strip.placement = "outside",
        strip.background = element_rect(colour="white", fill="white"),
        strip.text = element_text(size = 9),
        text = element_text(family = "Arial")) +
  scale_x_continuous(name = expression(paste("Current Life Evaluation (0", "\U2012", "10)", sep = ""))) +
  scale_y_continuous(name = expression(paste("Future Life Evaluation (0", "\U2012", "10)", sep = "")))

ggsave(here("results", "gwp_grid_1_without.jpg"), height = 9, width = 7.2, units = "in",
       dpi = 150)

gwp_sec <- gwp %>%
  filter(!(country %in% top_countries))

set.seed(1)

ggplot(gwp_sec, aes(x = cantril_today, y = cantril_future)) +
  geom_jitter(alpha = 0.1, color = "#0072B250", size = 0.1) +
  geom_smooth(
    method = 'lm', se = FALSE, size = 1.25, color = '#D55E00',
    fullrange = TRUE
  ) + 
  facet_wrap(~country, ncol = 9) +
  theme_minimal_grid() +
  theme(legend.position = "none",
        axis.text=element_blank(),
        axis.title=element_text(size=20),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.background = element_rect(color = "gray", fill = "white"),
        strip.placement = "outside",
        strip.background = element_rect(colour="white", fill="white"),
        strip.text = element_text(size = 9),
        text = element_text(family = "Arial")) +
  scale_x_continuous(name = expression(paste("Current Life Evaluation (0", "\U2012", "10)", sep = ""))) +
  scale_y_continuous(name = expression(paste("Future Life Evaluation (0", "\U2012", "10)", sep = "")))

ggsave(here("results", "gwp_grid_2_with.jpg"), height = 7.1, width = 7.2, units = "in",
       dpi = 150)

set.seed(1)

ggplot(gwp_sec, aes(x = cantril_today, y = cantril_future)) +
  geom_jitter(alpha = 0.1, color = "#0072B250", size = 0.1) +
  facet_wrap(~country, ncol = 9) +
  theme_minimal_grid() +
  theme(legend.position = "none",
        axis.text=element_blank(),
        axis.title=element_text(size=20),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.background = element_rect(color = "gray", fill = "white"),
        strip.placement = "outside",
        strip.background = element_rect(colour="white", fill="white"),
        strip.text = element_text(size = 9),
        text = element_text(family = "Arial")) +
  scale_x_continuous(name = expression(paste("Current Life Evaluation (0", "\U2012", "10)", sep = ""))) +
  scale_y_continuous(name = expression(paste("Future Life Evaluation (0", "\U2012", "10)", sep = "")))

ggsave(here("results", "gwp_grid_2_without.jpg"), height = 7.1, width = 7.2, units = "in", 
       dpi = 150)


########
## GFS
########


gfs <- readRDS(here("data", "gfs_clean.rds")) %>%
  dplyr::select(HAPPY, PHYSICAL_HLTH, country,
         survey_mode, survey_weight) %>%
  na.omit() 

gfs_prop <- readRDS(here("results", "avg_prop_gfs.rds"))

gfs_country_order <- gfs_prop %>%
  mutate(country_pct = paste0(country, " (", 
                              round(avg_prop*100, digits = 0), 
                              "%)")) %>%
  arrange(desc(avg_prop)) %>%
  dplyr::select(country, country_pct) 

gfs$country <- factor(gfs$country, levels = unname(unlist(gfs_country_order$country)), 
                      labels = unname(unlist(gfs_country_order$country_pct)))

set.seed(1)

ggplot(gfs, aes(x = PHYSICAL_HLTH, y = HAPPY)) +
  geom_jitter(alpha = 0.1, color = "#0072B250", size = 0.1) +
  geom_smooth(
    method = 'lm', se = FALSE, size = 1.25, color = '#D55E00',
    fullrange = TRUE
  ) + 
  facet_wrap(~country, ncol = 8) +
  theme_minimal_grid() +
  theme(legend.position = "none",
        axis.text=element_blank(),
        axis.title=element_text(size=20),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.background = element_rect(color = "gray", fill = "white"),
        strip.placement = "outside",
        strip.background = element_rect(colour="white", fill="white"),
        strip.text = element_text(size = 9),
        text = element_text(family = "Arial")) +
  scale_x_continuous(name = expression(paste("Physical Health (Self-Reported, 0", "\U2012", "10)", sep = ""))) +
  scale_y_continuous(name = expression(paste("Happiness (0", "\U2012", "10)", sep = "")))

ggsave(here("results", "gfs_grid_with.jpg"), height = 3.6, width = 7, units = "in", dpi = 150)

set.seed(1)

ggplot(gfs, aes(x = PHYSICAL_HLTH, y = HAPPY)) +
  geom_jitter(alpha = 0.1, color = "#0072B250", size = 0.1) +
  facet_wrap(~country, ncol = 8) +
  theme_minimal_grid() +
  theme(legend.position = "none",
        axis.text=element_blank(),
        axis.title=element_text(size=20),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.background = element_rect(color = "gray", fill = "white"),
        strip.placement = "outside",
        strip.background = element_rect(colour="white", fill="white"),
        strip.text = element_text(size = 9),
        text = element_text(family = "Arial")) +
  scale_x_continuous(name = expression(paste("Physical Health (Self-Reported, 0", "\U2012", "10)", sep = ""))) +
  scale_y_continuous(name = expression(paste("Happiness (0", "\U2012", "10)", sep = "")))

ggsave(here("results", "gfs_grid_without.jpg"), height = 3.6, width = 7, units = "in", dpi = 150)


########
## WVS
########


wvs <- readRDS(here("data", "wvs_clean.rds")) %>%
  dplyr::select(free_choice, finance_sat, country,
         survey_mode, survey_weight) %>%
  na.omit()

wvs_prop <- readRDS(here("results", "avg_prop_wvs.rds"))

wvs_country_order <- wvs_prop %>%
  mutate(country_pct = paste0(country, " (", 
                              round(avg_prop*100, digits = 0), 
                              "%)")) %>%
  arrange(desc(avg_prop)) %>%
  dplyr::select(country, country_pct) 

wvs$country <- factor(wvs$country, levels = unname(unlist(wvs_country_order$country)), 
                      labels = unname(unlist(wvs_country_order$country_pct)))

set.seed(1)

ggplot(wvs, aes(x = free_choice, y = finance_sat)) +
  geom_jitter(alpha = 0.22, color = "#0072B250", size = 0.1) +
  geom_smooth(
    method = 'lm', se = FALSE, size = 1.25, color = '#D55E00',
    fullrange = TRUE
  ) + 
  facet_wrap(~country, ncol = 8) +
  theme_minimal_grid() +
  theme(legend.position = "none",
        axis.text=element_blank(),
        axis.title=element_text(size=20),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.background = element_rect(color = "gray", fill = "white"),
        strip.placement = "outside",
        strip.background = element_rect(colour="white", fill="white"),
        strip.text = element_text(size = 9),
        text = element_text(family = "Arial")) +
  scale_x_continuous(name = expression(paste("Freedom of Choice (Self-Reported, 1", "\U2012", "10)", sep = ""))) +
  scale_y_continuous(name = expression(paste("Financial Satisfaction (1", "\U2012", "10)", sep = "")))

ggsave(here("results", "wvs_grid_with.jpg"), height = 9.5, width = 7, units = "in", dpi = 150)

set.seed(1)

ggplot(wvs, aes(x = free_choice, y = finance_sat)) +
  geom_jitter(alpha = 0.22, color = "#0072B250", size = 0.1) +
  facet_wrap(~country, ncol = 8) +
  theme_minimal_grid() +
  theme(legend.position = "none",
        axis.text=element_blank(),
        axis.title=element_text(size=20),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.ticks.x=element_blank(),
        axis.ticks.y=element_blank(),
        panel.background = element_rect(color = "gray", fill = "white"),
        strip.placement = "outside",
        strip.background = element_rect(colour="white", fill="white"),
        strip.text = element_text(size = 9),
        text = element_text(family = "Arial")) +
  scale_x_continuous(name = expression(paste("Freedom of Choice (Self-Reported, 1", "\U2012", "10)", sep = ""))) +
  scale_y_continuous(name = expression(paste("Financial Satisfaction (1", "\U2012", "10)", sep = "")))

ggsave(here("results", "wvs_grid_without.jpg"), height = 9.5, width = 7, units = "in",
       dpi = 150)

gfs00 <- readRDS(here("data", "gfs_clean.rds")) |>
  filter(country %in% gfs_mode_trim)
