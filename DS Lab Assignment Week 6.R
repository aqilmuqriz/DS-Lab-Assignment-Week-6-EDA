library(readr)
library(dplyr)
library(ggplot2)

df <- read_csv("players.csv")

df$now_cost <- as.numeric(df[["now_cost (milllion)"]])

ggplot(df, aes(x = now_cost, y = total_points, color = position)) +
  geom_point(alpha = 0.7) +
  labs(title = "Player Cost vs Total Points", x = "Cost", y = "Total Points")

top_players <- df %>% top_n(10, total_points)
ggplot(top_players, aes(x = reorder(web_name, total_points), y = total_points)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 10 Players by Total Points", x = "Player", y = "Total Points")

ggplot(df, aes(x = position, y = total_points)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Total Points Distribution by Position", x = "Position", y = "Total Points")

team_points <- df %>% group_by(team) %>% summarize(total_points = sum(total_points))
ggplot(team_points, aes(x = reorder(team, total_points), y = total_points)) +
  geom_bar(stat = "identity", fill = "darkred") +
  coord_flip() +
  labs(title = "Total Points by Team", x = "Team", y = "Total Points")

ggplot(df, aes(x = goals_scored, y = assists, color = position)) +
  geom_point(alpha = 0.7) +
  labs(title = "Goals vs Assists", x = "Goals Scored", y = "Assists")

df <- df %>% filter(now_cost > 0) %>% mutate(value = total_points / now_cost)
top_value <- df %>% top_n(10, value)
ggplot(top_value, aes(x = reorder(web_name, value), y = value)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  coord_flip() +
  labs(title = "Top 10 Value Players", x = "Player", y = "Points Per Million")
