# load in packages
library(tidyverse)
library(gtsummary)
library(xtable)
library(MASS)
library(topmodels)

# load in data
soccer <- read_csv("https://sta712-f26.github.io/project/many-analysts.csv")

# aggregate data by player
player_info <- soccer |>
group_by(player, club, leagueCountry, height, weight, position, rater1, rater2) |>
  summarize(
    total_games = sum(games, na.rm = TRUE),
    total_victories = sum(victories, na.rm = TRUE), 
    total_defeats = sum(defeats, na.rm = TRUE),
    total_yellowReds = sum(yellowReds, na.rm = TRUE),
    total_redCards = sum(redCards, na.rm = TRUE)
  ) |>
  mutate(total_yellowReds_reds = sum(total_yellowReds, total_redCards),
         avg_rater = mean(rbind(rater1, rater2)))

# drop NA values
player_info_no_NA_in_predictors <- player_info |>
  drop_na()

# bin positions into goalkeeper, defense, midfield, forward
goalkeeper <- "Goalkeeper"
defender <- c("Center Back", "Left Fullback", "Right Fullback")
midfielder <- c("Right Midfielder", "Left Midfielder", "Defensive Midfielder", 
                "Attacking Midfielder", "Center Midfielder")
forward <- c("Center Forward", "Left Winger", "Right Winger")

player_info_no_NA_in_predictors_binned <- player_info_no_NA_in_predictors |>
  mutate(binned_position = case_when(
    position %in% goalkeeper ~ "Goalkeeper",
    position %in% defender ~ "Defender",
    position %in% midfielder ~ "Midfielder",
    position %in% forward ~ "Forward"
  ))


# EDA

## five number summary of total yellow red and red cards
fivenum(player_info_no_NA_in_predictors_binned$total_yellowReds_reds)

## number of yellow-red and red cards boxplot count
ggplot(data = player_info_no_NA_in_predictors_binned) +
  geom_boxplot(aes(x = total_yellowReds_reds)) +
  labs(x = "Total Number of Yellow-Red and Red Cards") +
  coord_flip()

# distribution of average skin tones in the data
ggplot(data = player_info_no_NA_in_predictors_binned) +
  geom_bar(aes(x = factor(avg_rater))) +
  labs(x = "Average Perceived Skin Tone Rating")

## number of cards by average rating for each binned position
ggplot(data = player_info_no_NA_in_predictors_binned) +
  geom_col(aes(x = factor(avg_rater), y = total_yellowReds_reds)) +
  facet_wrap(~binned_position) +
  labs(x = "Average Perceived Skin Tone", y = "Total Number of Yellow-Red and Red Cards")

## average number of cards per person by average perceived skin tone
player_info_no_NA_in_predictors_binned |> 
  group_by(avg_rater) |> 
  summarise(avg_cards = mean(total_yellowReds_reds, na.rm = TRUE)) |> 
  ggplot(aes(x = factor(avg_rater), y = avg_cards)) + 
  geom_col() +
  labs(
    x = "Average Perceived Skin Tone",
    y = "Average Cards per Person"
  )

# Modeling

## Model 1
nb_model1 <- glm.nb(formula = total_yellowReds_reds ~ avg_rater + binned_position + 
                      offset(log(total_games)),
                    data = player_info_no_NA_in_predictors_binned)

## Model 2
nb_model2 <- glm.nb(formula = total_yellowReds_reds ~ avg_rater + binned_position + 
                      leagueCountry + offset(log(total_games)),
                    data = player_info_no_NA_in_predictors_binned)

## Model 3
nb_model3 <- glm.nb(formula = total_yellowReds_reds ~ avg_rater + binned_position + 
                      height + weight + offset(log(total_games)),
                    data = player_info_no_NA_in_predictors_binned)

## Model 4
nb_model4 <- glm.nb(formula = total_yellowReds_reds ~ avg_rater + binned_position + 
                      leagueCountry + height + weight + offset(log(total_games)),
                    data = player_info_no_NA_in_predictors_binned)

# Diagnostics

## Model 1

### Rootogram
rootogram(nb_model1, 
          xlab = "Total Yellow-Red and Red Cards",
          ylab = "Sqrt(Frequency)")

### QQ-Plot
residuals1 <- residuals(nb_model1, type = "deviance")
qqnorm(residuals1)
qqline(residuals1)

## Model 2

### Rootogram
rootogram(nb_model2, 
          xlab = "Total Yellow-Red and Red Cards",
          ylab = "Sqrt(Frequency)")

### QQ-Plot
residuals2 <- residuals(nb_model2, type = "deviance")
qqnorm(residuals2)
qqline(residuals2)

## Model 3

### Rootogram
rootogram(nb_model3, 
          xlab = "Total Yellow-Red and Red Cards",
          ylab = "Sqrt(Frequency)")

### QQ-Plot
residuals3 <- residuals(nb_model3, type = "deviance")
qqnorm(residuals3)
qqline(residuals3)

## Model 4

### Rootogram
rootogram(nb_model4, 
          xlab = "Total Yellow-Red and Red Cards",
          ylab = "Sqrt(Frequency)")

### QQ-Plot
residuals4 <- residuals(nb_model4, type = "deviance")
qqnorm(residuals4)
qqline(residuals4)

# Tables

## Model 1
tbl1 <- tbl_regression(nb_model1,
                       label = list(
                         avg_rater ~ "Average Perceived Skin Tone",
                         binned_position ~ " Binned Position"),
                       exponentiate = TRUE
)

## Model 2
tbl2 <- tbl_regression(nb_model2,
                       label = list(
                         avg_rater ~ "Average Perceived Skin Tone",
                         binned_position ~ " Binned Position",
                         leagueCountry ~ "League Country"),
                       exponentiate = TRUE
)

## Model 3
tbl3 <- tbl_regression(nb_model3,
                       label = list(
                         avg_rater ~ "Average Perceived Skin Tone",
                         binned_position ~ " Binned Position",
                         height ~ "Height",
                         weight ~ "Weight"),
                       exponentiate = TRUE
)

## Model 4
tbl4 <- tbl_regression(nb_model4,
                       label = list(
                         avg_rater ~ "Average Perceived Skin Tone",
                         binned_position ~ " Binned Position",
                         leagueCountry ~ "League Country",
                         height ~ "Height",
                         weight ~ "Weight"),
                       exponentiate = TRUE
)

# Create xtable for Overleaf

## Model 1 Coefficients

### clean up tbl1 first for xtable purposes
tbl1_clean <- as.tibble(tbl1) |>
  rename_with(~ gsub("\\*\\*", "", .x)) |>
  rename(`95\\% CI` = `95% CI`)

print(xtable(as.tibble(tbl1_clean),
             align = c("l", "l", "l", "l", "l"),
             caption = "Coefficients Estimates for Model 1"),
      include.rownames = FALSE,
      caption.placement = "top",
      sanitize.colnames.function = function(x) paste0("\\textbf{", x, "}"),
      type = "latex")

## Model 2, 3, 4 Coefficients for skin tone
results <- bind_rows(
  tbl2$table_body |> slice(1),
  tbl3$table_body |> slice(1),
  tbl4$table_body |> slice(1)
) |>
  mutate(Model = 2:4,
         conf.int = paste0(sprintf("%.2f", conf.low), ", ",
           sprintf("%.2f", conf.high)
         )
         )|>
  dplyr::select(Model, estimate, conf.int, p.value) |>
  mutate(p.value = ifelse(p.value < 0.001, "<0.001", p.value)) |>
  rename(IRR = estimate,
         `95\\% CI` = conf.int,
         `p-value` = p.value)

print(
  xtable(results, align = c("l", "l", "l", "l", "l"),
         caption = "Coefficient Estimates for Average Perceived Skin Tone"),
  include.rownames = FALSE,
  caption.placement = "top",
  sanitize.colnames.function = function(x) paste0("\\textbf{", x, "}")
)

# Hypothesis testing with use p-values from above tables


