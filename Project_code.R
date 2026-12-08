library(tidyverse)
library(ggsoccer)
library(StatsBombR)
library(latex2exp)
library(corrplot)
library(patchwork)

comps <- FreeCompetitions()

comp <- FreeCompetitions() %>%
  filter(competition_id == 55 | competition_id == 1267 | (competition_id == 43 & season_id == 106))

season_id <- as.character(comp$season_id)  
year_id <- comp$season_name

Matches <- FreeMatches(comps)

WorldCup <- free_allevents(MatchesDF = Matches, Parallel = T)
WorldCup_df <- allclean(WorldCup)

WorldCup_df_a <- WorldCup_df %>% 
  mutate(season_id = as.character(season_id))

WorldCup_df$season_id <- factor(WorldCup_df$season_id, levels = season_id, labels = year_id)


WorldCup_corner_events_df <- WorldCup_df %>% 
  filter(play_pattern.name == "From Corner")

x = 110
y = 35
df = data.frame(x,y)

df %>% ggplot(aes(x, y)) +
  annotate_pitch(dimensions = pitch_statsbomb, limits = FALSE) +
  coord_flip(xlim = c(80, 120)) +
  theme_pitch() +
  annotate(geom = "segment", x = 110, y = 35, xend = 120, yend = 36, color = "red") +
  annotate(geom = "segment", x = 110, y = 35, xend = 120, yend = 44, color = "purple") +
  geom_curve(aes(x = 120, y = 0, xend = 110, yend = 34), curvature = -0.3,
             arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
             linetype = "dashed") +
  geom_curve(aes(x = 112, y = 35.2, xend = 112, yend = 36.8)) +
  annotate(geom = "text", label = TeX("$\\theta$"), x = 113.2, y = 36.5) +
  annotate(geom = "text", label = "(pass.end_location.x, \npass.end_location.y)", x = 110, y = 50.5,
           size = 3, color = "blue") +
  geom_segment(aes(x=110, y = 35, xend = 111, yend = 40), linetype = "dotted", color = "blue") +
  annotate(geom = "text", label = TeX("$v_{lp}$"), x = 118, y = 34, color = "red") +
  annotate(geom = "text", label = TeX("$v_{rp}$"), x = 118, y = 44.5, color = "purple") +
  geom_point(color = "blue")


WorldCup_corner_events_df_corner_event_id <- WorldCup_corner_events_df %>% 
  mutate(is_corner = pass.type.name == "Corner",
         is_imcomplete = pass.outcome.name == "Incomplete") 

WorldCup_corner_events_df_corner_event_id <- WorldCup_corner_events_df_corner_event_id %>% 
  mutate(is_corner = ifelse(is.na(is_corner), FALSE, is_corner))

WorldCup_corner_events_df_corner_event_id <- 
  WorldCup_corner_events_df_corner_event_id %>%
  arrange(match_id, period, timestamp) %>%
  group_by(match_id) %>%
  mutate(corner_id = cumsum(is_corner)) %>%
  ungroup()

WorldCup_corner_events_df_corner_event_id <- 
  WorldCup_corner_events_df_corner_event_id %>%
  mutate(is_goal = (shot.outcome.name == "Goal"|type.name == "Own Goal For"))

WorldCup_corner_events_df_corner_event_id <- WorldCup_corner_events_df_corner_event_id %>% 
  mutate(is_goal = ifelse(is.na(is_goal), FALSE, is_goal))

corner_dataset <- WorldCup_corner_events_df_corner_event_id %>%
  group_by(match_id, corner_id) %>%
  summarise(
    goal = any(is_goal),
    .groups = "drop"
  )

corner_pass_dataset <- WorldCup_corner_events_df_corner_event_id %>% 
  filter(pass.type.name == "Corner")

corner_pass_dataset_1 <- corner_pass_dataset %>%
  left_join(corner_dataset, by = c("match_id", "corner_id"))

corner_pass_dataset_1 <- corner_pass_dataset_1 %>%
  mutate(
    # --- standardisera pitch side ---
    flip = location.y > 40,
    
    pass.end_location.y = ifelse(flip, 80 - pass.end_location.y, pass.end_location.y),
    location.y          = ifelse(flip, 80 - location.y, location.y),

    # --- distance ---
    distance_to_center =
      sqrt((pass.end_location.x - 120)^2 +
             (pass.end_location.y - 40)^2),
    
    # --- goal posts ---
    vx_left  = 120 - pass.end_location.x,
    vy_left  = 36  - pass.end_location.y,
    
    vx_right = 120 - pass.end_location.x,
    vy_right = 44  - pass.end_location.y,
    
    dot = vx_left * vx_right + vy_left * vy_right,
    
    norm_left  = sqrt(vx_left^2 + vy_left^2),
    norm_right = sqrt(vx_right^2 + vy_right^2),
    
    cos_angle = pmin(pmax(dot / (norm_left * norm_right), -1), 1),
    
    opening_angle = acos(cos_angle),
    pass.technique.name = ifelse(is.na(pass.technique.name), 0, pass.technique.name),
    pass.inswinging = ifelse(!is.na(pass.inswinging), 1, 0),
    pass.outswinging = ifelse(!is.na(pass.outswinging), 1, 0),
    is_incomplete = ifelse(is_imcomplete == FALSE|is.na(is_imcomplete), 0, 1),
    position = case_when(
      pass.end_location.y <= 40 & pass.end_location.y >= 30 & pass.end_location.x <= 120 & pass.end_location.x >= 114 ~ "Near Post",
      pass.end_location.y >= 40 & pass.end_location.y <= 50 & pass.end_location.x <= 120 & pass.end_location.x >= 114 ~ "Far Post",
      pass.end_location.y <= 18 & pass.end_location.x >= 102 ~ "Short Corner",
      pass.end_location.y >= 30 & pass.end_location.y <= 50 & pass.end_location.x > 100 & pass.end_location.x <= 114 ~ "Central Penalty Box",
      pass.end_location.y >= 18 & pass.end_location.y <= 30 & pass.end_location.x > 100 & pass.end_location.x <= 120 ~ "Short Inside Penalty Box",
      pass.end_location.y >= 50 & pass.end_location.y <= 62 & pass.end_location.x > 100 & pass.end_location.x <= 120 ~ "Long Inside Penalty Box"
    )
  ) %>%
  select(-flip)

np <- corner_pass_dataset_1 %>% filter(is.na(position))

np %>% 
  ggplot(aes(pass.end_location.x, pass.end_location.y)) +
  annotate_pitch(dimensions = pitch_statsbomb) +
  geom_point()

p1 <- corner_pass_dataset_1 %>% 
  ggplot(aes(pass.end_location.x, pass.end_location.y)) +
  annotate_pitch(dimensions = pitch_statsbomb) +
  geom_point(alpha = 0.3, size = 0.5) +
  coord_cartesian(xlim = c(60,120)) +
  theme_void()

p2 <- corner_pass_dataset_1 %>% 
  ggplot(aes(pass.end_location.x, pass.end_location.y)) +
  annotate_pitch(dimensions = pitch_statsbomb) +
  geom_density2d_filled(alpha = 0.7, show.legend = F) +
  coord_cartesian(xlim = c(60,120)) +
  theme_void()

p1+p2


ggplot() +
  annotate_pitch(dimensions = pitch_statsbomb,
                 colour = "black") +
  theme_bw() +
  labs(x = "location.x", y = "location.y")


c <- corner_pass_dataset_1 %>% 
  select(distance_to_center, cos_angle, pass.end_location.y, pass.length, pass.inswinging, pass.outswinging, is_incomplete)
corrplot(cor(c), method = "number")

glm_dataset <- corner_pass_dataset_1 %>% 
  select(goal, distance_to_center, opening_angle, pass.end_location.y, pass.inswinging, pass.outswinging, is_incomplete)

corner_model <- glm(data = glm_dataset, 
                    formula = goal~opening_angle+pass.end_location.y+pass.inswinging+pass.outswinging+is_incomplete,
                    family = "binomial")
summary(corner_model)

trunc_data_np <- corner_pass_dataset_1 %>% 
  filter(position == "Near Post") %>% 
  select(pass.end_location.y, pass.end_location.x, opening_angle, is_incomplete,
         pass.inswinging, pass.outswinging)

mean_incompletion_inswing <- trunc_data_np %>% 
  filter(pass.inswinging == 1) %>% 
  summarise(mean(is_incomplete))

goals_np_inswing <- numeric(100)
goals_mean_np_inswing <- numeric(100)

for(i in 1:100){
  corner_sample <- trunc_data_np[sample(1:nrow(trunc_data_np), size = 1000, replace = T), ]
  corner_sample$pass.inswinging <- rep(1, nrow(corner_sample))
  corner_sample$pass.outswinging <- rep(0, nrow(corner_sample))
  incomplete <- rbinom(1000, 1, mean_incompletion_inswing$`mean(is_incomplete)`)
  corner_sample$is_incomplete <- incomplete
  corner_sample$pred <- predict.glm(corner_model, corner_sample, type = "response")
  corner_sample$goal <- rbinom(nrow(corner_sample), 1, corner_sample$pred)
  goals_np_inswing[i] <- sum(corner_sample$goal)
  goals_mean_np_inswing[i] <- mean(corner_sample$goal)
}

mean_incompletion_outswing <- trunc_data_np %>% 
  filter(pass.outswinging == 1) %>% 
  summarise(mean(is_incomplete))

goals_np_outswing <- numeric(100)
goals_mean_np_outswing <- numeric(100)

for(i in 1:100){
  corner_sample <- trunc_data_np[sample(1:nrow(trunc_data_np), size = 1000, replace = T), ]
  corner_sample$pass.inswinging <- rep(0, nrow(corner_sample))
  corner_sample$pass.outswinging <- rep(1, nrow(corner_sample))
  incomplete <- rbinom(1000, 1, mean_incompletion_outswing$`mean(is_incomplete)`)
  corner_sample$is_incomplete <- incomplete
  corner_sample$pred <- predict.glm(corner_model, corner_sample, type = "response")
  corner_sample$goal <- rbinom(nrow(corner_sample), 1, corner_sample$pred)
  goals_np_outswing[i] <- sum(corner_sample$goal)
  goals_mean_np_outswing[i] <- mean(corner_sample$goal)
}

trunc_data_fp <- corner_pass_dataset_1 %>% 
  filter(pass.end_location.y >= 40 & pass.end_location.y <= 50 & pass.end_location.x < 120 & pass.end_location.x >= 114) %>% 
  select(pass.end_location.y, pass.end_location.x, opening_angle, is_incomplete,
         pass.inswinging, pass.outswinging)

mean_incompletion_inswing_fp <- trunc_data_fp %>% 
  filter(pass.inswinging == 1) %>% 
  summarise(mean(is_incomplete))

mean_incompletion_outswing_fp <- trunc_data_fp %>% 
  filter(pass.outswinging == 1) %>% 
  summarise(mean(is_incomplete))

goals_fp_inswing <- numeric(100)
goals_mean_fp_inswing <- numeric(100)

goals_fp_outswing <- numeric(100)
goals_mean_fp_outswing <- numeric(100)


for(i in 1:100){
  corner_sample <- trunc_data_fp[sample(1:nrow(trunc_data_fp), size = 1000, replace = T), ]
  corner_sample$pass.inswinging <- rep(1, nrow(corner_sample))
  corner_sample$pass.outswinging <- rep(0, nrow(corner_sample))
  incomplete <- rbinom(1000, 1, mean_incompletion_inswing_fp$`mean(is_incomplete)`)
  corner_sample$is_incomplete <- incomplete
  corner_sample$pred <- predict.glm(corner_model, corner_sample, type = "response")
  corner_sample$goal <- rbinom(nrow(corner_sample), 1, corner_sample$pred)
  goals_fp_inswing[i] <- sum(corner_sample$goal)
  goals_mean_fp_inswing[i] <- mean(corner_sample$goal)
}

for(i in 1:100){
  corner_sample <- trunc_data_fp[sample(1:nrow(trunc_data_fp), size = 1000, replace = T), ]
  corner_sample$pass.inswinging <- rep(0, nrow(corner_sample))
  corner_sample$pass.outswinging <- rep(1, nrow(corner_sample))
  incomplete <- rbinom(1000, 1, mean_incompletion_outswing_fp$`mean(is_incomplete)`)
  corner_sample$is_incomplete <- incomplete
  corner_sample$pred <- predict.glm(corner_model, corner_sample, type = "response")
  corner_sample$goal <- rbinom(nrow(corner_sample), 1, corner_sample$pred)
  goals_fp_outswing[i] <- sum(corner_sample$goal)
  goals_mean_fp_outswing[i] <- mean(corner_sample$goal)
}

trunc_data_center <- corner_pass_dataset_1 %>% 
  filter(pass.end_location.y >= 30 & pass.end_location.y <= 50 & pass.end_location.x > 100 & pass.end_location.x <= 114) %>% 
  select(pass.end_location.y, pass.end_location.x, opening_angle, is_incomplete,
         pass.inswinging, pass.outswinging)

mean_incompletion_outswing_center <- trunc_data_center %>% 
  filter(pass.outswinging == 1) %>% 
  summarise(mean(is_incomplete))

goals_center_outswing <- numeric(100)
goals_mean_center_outswing <- numeric(100)

for(i in 1:100){
  corner_sample <- trunc_data_center[sample(1:nrow(trunc_data_center), size = 1000, replace = T), ]
  corner_sample$pass.inswinging <- rep(0, nrow(corner_sample))
  corner_sample$pass.outswinging <- rep(1, nrow(corner_sample))
  incomplete <- rbinom(1000, 1, mean_incompletion_outswing_center$`mean(is_incomplete)`)
  corner_sample$is_incomplete <- incomplete
  corner_sample$pred <- predict.glm(corner_model, corner_sample, type = "response")
  corner_sample$goal <- rbinom(nrow(corner_sample), 1, corner_sample$pred)
  goals_center_outswing[i] <- sum(corner_sample$goal)
  goals_mean_center_outswing[i] <- mean(corner_sample$goal)
}


count_data_position <- corner_pass_dataset_1 %>% 
  count(position) %>% 
  mutate(percentage = n/1998*100)

ggplot() +
  annotate_pitch(dimensions = pitch_statsbomb) +
  coord_cartesian(xlim = c(70, 120)) +
  annotate(geom = "segment", y = 0, yend = 18, x = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 50, x = 120, xend = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 30, x = 120, xend = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 40, x = 120, xend = 114, linetype = "dashed") +
  annotate(geom = "text", label = "Short Corner", x = 115, y = 10) +
  annotate(geom = "text", label = "Short Corner inside Box", x = 110, y = 25) +
  annotate(geom = "text", label = "Central Penalty Box", x = 108, y = 43) +
  annotate(geom = "text", label = "Long Corner inside Box", x = 110, y = 57) +
  annotate(geom = "text", label = "Near Post", x = 117, y = 35) +
  annotate(geom = "text", label = "Far Post", x = 117, y = 45) +
  annotate(geom = "text", label = "Outside Penalty Box", x = 90, y = 40) +
  annotate(geom = "text", label = "Outside Penalty Box", x = 110, y = 70) +
  theme_void()

p4 <- ggplot() +
  annotate_pitch(dimensions = pitch_statsbomb) +
  coord_cartesian(xlim = c(70, 120)) +
  annotate(geom = "segment", y = 0, yend = 18, x = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 50, x = 120, xend = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 30, x = 120, xend = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 40, x = 120, xend = 114, linetype = "dashed") +
  annotate(geom = "text", label = paste(round(count_data_position[5, 3],1), "%"), x = 115, y = 10) +
  annotate(geom = "text", label = paste(round(count_data_position[6, 3],1), "%"), x = 110, y = 25) +
  annotate(geom = "text", label = paste(round(count_data_position[1, 3],1), "%"), x = 108, y = 43) +
  annotate(geom = "text", label = paste(round(count_data_position[3, 3],1), "%"), x = 110, y = 57) +
  annotate(geom = "text", label = paste(round(count_data_position[4, 3],1), "%"), x = 117, y = 35) +
  annotate(geom = "text", label = paste(round(count_data_position[2, 3],1), "%"), x = 117, y = 45) +
  annotate(geom = "text", label = paste(round(count_data_position[7, 3],1), "%"), x = 90, y = 40) +
  theme_void()

count_data_position_comp <- corner_pass_dataset_1 %>% 
  count(position, is_incomplete) %>% 
  pivot_wider(names_from = is_incomplete, values_from = n, names_prefix = "x") %>% 
  mutate(n = x0 + x1,
         convertion_rate = x0/n*100)


ggplot() +
  annotate_pitch(dimensions = pitch_statsbomb) +
  coord_cartesian(xlim = c(70, 120)) +
  annotate(geom = "segment", y = 0, yend = 18, x = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 50, x = 120, xend = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 30, x = 120, xend = 102, linetype = "dashed") +
  annotate(geom = "segment", y = 40, x = 120, xend = 114, linetype = "dashed") +
  annotate(geom = "text", label = paste(round(count_data_position_comp[5, 5],1), "%"), x = 115, y = 10) +
  annotate(geom = "text", label = paste(round(count_data_position_comp[6, 5],1), "%"), x = 110, y = 25) +
  annotate(geom = "text", label = paste(round(count_data_position_comp[1, 5],1), "%"), x = 108, y = 43) +
  annotate(geom = "text", label = paste(round(count_data_position_comp[3, 5],1), "%"), x = 110, y = 57) +
  annotate(geom = "text", label = paste(round(count_data_position_comp[4, 5],1), "%"), x = 117, y = 35) +
  annotate(geom = "text", label = paste(round(count_data_position_comp[2, 5],1), "%"), x = 117, y = 45) +
  annotate(geom = "text", label = paste(round(count_data_position_comp[7, 5],1), "%"), x = 90, y = 40) +
  theme_void()

pchisq(586.69 - 559.57, df = 5, lower.tail = FALSE)

np_inswing <- data.frame(goals_np_inswing)

print(quantile(goals_np_inswing, 0.05))
print(quantile(goals_np_inswing, 0.95))
print(mean(goals_center_outswing)+1.96*sd(goals_center_outswing)/sqrt(100))


plot(density(goals_mean_fp_inswing))
boxplot(goals_center_outswing)
