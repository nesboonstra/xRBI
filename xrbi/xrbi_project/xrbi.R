library(tidyverse)

#### Aggregate Historical Data ####

agg_2001_prepitch <- read_csv(file = "xrbi_2001_prepitch.csv") %>% 
  mutate(
    state = (as_factor(str_c("x",as.double(first_state),as.double(second_state),as.double(third_state),out_state)))
  )

#### Calculate xRBI ####

table_xrbi_summary <- agg_2001_prepitch %>% 
  group_by(state) %>% 
  summarise(
    total_pa = sum(pa),
    total_rbi = sum(rbi),
    xrbi_per = round(total_rbi / total_pa,4)
  )


#### 2026 Batters Data #### 

batters_ids <- read_csv("pacounts_2026_full.csv") %>%
  distinct(player_additional, player)

batters_2026_summary <- read_csv("pacounts_2026_full.csv") %>% 
  select(state,player,split,year,games,pa,rbi,player_additional) %>% 
  left_join(table_xrbi_summary %>% select(state, xrbi_per), by = "state") %>% 
  mutate(
    pa = replace_na(pa,0),
    rbi = replace_na(rbi,0),
    xrbi_state = pa * xrbi_per
  ) %>% 
  group_by(player_additional) %>% 
  summarise(
    total_pa = sum(pa),
    total_rbi = sum(rbi),
    xrbi = sum(xrbi_state)
  ) %>% 
  filter(total_pa >= 502) %>% 
  mutate(
    xrbi_diff = total_rbi - xrbi,
    xrbi_rate = total_rbi/xrbi
  ) %>% 
  arrange(desc(xrbi_diff)) %>% 
  mutate(xrbi_diff_rank=min_rank(-xrbi_diff)) %>% 
  left_join(batters_ids)

#### Plots ####

plot_xrbi_box_prepitch <- ggplot(agg_2001_prepitch, aes(x=state,y=(rbi/pa))) +
  geom_boxplot() +
  labs(
    title = "RBI per Plate Appearance by Base-Out State, 2001-2025",
    x = "Base-Out State",
    y = "RBI per PA"
  ) +
  theme_bw()
