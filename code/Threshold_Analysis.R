
library(dplyr)
library(ggplot2)
library(pROC)

# load the team stats and the tournament games
teams <- read.csv("../data/March_Madness_2024_2026_Key_Stats.csv", fileEncoding = "UTF-8-BOM")
games <- read.csv("../data/Tournament_Matchups_2024_2026.csv", fileEncoding = "UTF-8-BOM")

teams <- teams %>%
  mutate(Strength_Index = SOS + PPG_Diff)

# same five stats as the logistic regression script
stats <- c("Strength_Index", "EFG_O", "EFG_D", "TOR", "ORB")
x <- paste0("d_", stats)

# puts both teams' stats next to each other for every game in the years we pick
get_games <- function(years) {

  a <- teams %>% select(Year, Team, Seed, all_of(stats))
  names(a) <- c("Season", "Team1", "Seed1", paste0("a_", stats))

  b <- teams %>% select(Year, Team, Seed, all_of(stats))
  names(b) <- c("Season", "Team2", "Seed2", paste0("b_", stats))

  g <- games %>%
    filter(Season %in% years) %>%
    left_join(a, by = c("Season", "Team1")) %>%
    left_join(b, by = c("Season", "Team2"))

  for (s in stats) {
    g[[paste0("d_", s)]] <- g[[paste0("a_", s)]] - g[[paste0("b_", s)]]
  }
  g$win <- as.integer(g$Winner == g$Team1)
  g
}

# adds a flipped copy of every game (Team 2's point of view)
flip_games <- function(g) {
  flipped <- g
  flipped[, x] <- -flipped[, x]
  flipped$win <- 1 - flipped$win
  bind_rows(g, flipped)
}

# train on earlier seasons only, then predict the test season
# every game is scored from both teams' points of view, so the results
# don't depend on which team happens to be listed as Team 1
preds <- data.frame()

for (yr in 2025:2026) {
  model <- glm(reformulate(x, response = "win"),
               data = flip_games(get_games(2024:(yr - 1))),
               family = binomial())

  test <- flip_games(get_games(yr))
  test$p <- predict(model, newdata = test, type = "response")
  preds <- rbind(preds, data.frame(Season = yr, p = test$p, win = test$win))
}

preds$Outcome <- ifelse(preds$win == 1, "Team won", "Team lost")

# double density plot: predicted win probability for teams that won vs lost
ggplot(preds, aes(x = p, fill = Outcome)) +
  geom_density(alpha = 0.5) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  scale_fill_manual(values = c("Team won" = "#2E8B57", "Team lost" = "#C0392B")) +
  labs(title = "Predicted win probability, 2025 and 2026 tournaments",
       x = "Predicted probability of winning", y = "Density", fill = NULL) +
  theme_minimal(base_size = 12)

ggsave("double_density.png", width = 8, height = 4.5, dpi = 300, bg = "white")

# ROC curve and AUC for each test season
roc_2025 <- roc(preds$win[preds$Season == 2025], preds$p[preds$Season == 2025], quiet = TRUE)
roc_2026 <- roc(preds$win[preds$Season == 2026], preds$p[preds$Season == 2026], quiet = TRUE)

cat("AUC 2025:", round(auc(roc_2025), 3), "\n")
cat("AUC 2026:", round(auc(roc_2026), 3), "\n")

roc_data <- rbind(
  data.frame(Season = sprintf("2025 (AUC = %.3f)", auc(roc_2025)),
             FPR = 1 - roc_2025$specificities, TPR = roc_2025$sensitivities),
  data.frame(Season = sprintf("2026 (AUC = %.3f)", auc(roc_2026)),
             FPR = 1 - roc_2026$specificities, TPR = roc_2026$sensitivities)
)
roc_data <- roc_data[order(roc_data$Season, roc_data$FPR, roc_data$TPR), ]

ggplot(roc_data, aes(x = FPR, y = TPR, color = Season)) +
  geom_line(linewidth = 1) +
  geom_abline(linetype = "dashed", color = "gray50") +
  coord_equal() +
  labs(title = "ROC curve for the logistic regression model",
       x = "False positive rate (1 - specificity)",
       y = "True positive rate (sensitivity)", color = NULL) +
  theme_minimal(base_size = 12)

ggsave("roc_curve.png", width = 6.5, height = 5.5, dpi = 300, bg = "white")

# how accuracy changes when we move the threshold away from 0.5
thresholds <- c(0.30, 0.40, 0.45, 0.50, 0.55, 0.60, 0.70)
threshold_table <- data.frame()

for (t in thresholds) {
  acc <- preds %>%
    group_by(Season) %>%
    summarise(Accuracy = round(100 * mean((p >= t) == (win == 1)), 1), .groups = "drop")
  threshold_table <- rbind(threshold_table,
                           data.frame(Threshold = t,
                                      Acc_2025 = acc$Accuracy[acc$Season == 2025],
                                      Acc_2026 = acc$Accuracy[acc$Season == 2026]))
}
print(threshold_table)

# upsets: games where the team with the worse (higher) seed won
upsets <- data.frame()
for (yr in 2024:2026) {
  g <- get_games(yr)
  g <- g[g$Seed1 != g$Seed2, ]
  winner_seed <- ifelse(g$win == 1, g$Seed1, g$Seed2)
  loser_seed  <- ifelse(g$win == 1, g$Seed2, g$Seed1)
  is_upset <- winner_seed > loser_seed
  si_right <- as.integer(g$d_Strength_Index > 0) == g$win
  upsets <- rbind(upsets, data.frame(Season = yr,
                                     Upsets = sum(is_upset),
                                     Predicted_by_SI = sum(is_upset & si_right)))
}
print(upsets)
