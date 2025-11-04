#Load packages

library(readxl)
library(tidyverse)
library(ggplot2)
library(ggpubr)

#Read in data
load_velocity_data <- read_excel("data/load_velocity_subject_1.xlsx")
#View(load_velocity_data)
load_velocity_data
#Plot relationship between velocity and load with regression equation in the graph
ggplot(load_velocity_data, aes(x = velocity_ms, y = load_kg)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Load-Velocity Relationship", x = "Velocity (m/s)", y = "Load (kg)") +
  theme_minimal() +
  stat_regline_equation(label.x = 1, label.y = 50
  )                        
#Fit linear model
load_velocity_lm <- lm(load_kg ~ velocity_ms, data = load_velocity_data)
summary(load_velocity_lm)

#Predict 1RM (load at 0 m/s)
predicted_1RM <- predict(load_velocity_lm, newdata = data.frame(velocity_ms = 0.18))
predicted_1RM
cat("Predicted 1RM (load at 0 m/s):", predicted_1RM, "kg\n")

#Predict velocity at 0 load or max velocity
max_velocity <- (0 - coef(load_velocity_lm)[1]) / coef(load_velocity_lm)[2]
cat("Predicted velocity at 0 load:", max_velocity, "m/s\n")



#1RM real
RM_real <- (0.16 - coef(load_velocity_lm)[1]) / coef(load_velocity_lm)[2]
cat("Predicted velocity at 0.16 load:", RM_real, "m/s\n")


#Calculate R-squared
r_squared <- summary(load_velocity_lm)$r.squared
cat("R-squared:", r_squared, "\n")
#Calculate RMSE
predicted_values <- predict(load_velocity_lm)
residuals <- load_velocity_data$load_kg - predicted_values
rmse <- sqrt(mean(residuals^2))
cat("RMSE:", rmse, "kg\n")

#Predict 75% of 1RM velocity
load_75_percent_1RM <- predicted_1RM * 0.75
predicted_velocity_75_percent_1RM <- (load_75_percent_1RM - coef(load_velocity_lm)[1]) / coef(load_velocity_lm)[2]
cat("Predicted velocity at 75% of 1RM:", predicted_velocity_75_percent_1RM, "m/s\n")

#Print summary of results
cat("Predicted 75% of 1RM (load at", round(predicted_velocity_75_percent_1RM, digits = 2),"m/s):", round(load_75_percent_1RM, digits = 2), "kg")

#Plot with predicted 1RM and 75% 1RM points, max velocity line and R^2
ggplot(load_velocity_data, aes(x = velocity_ms, y = load_kg)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  geom_point(aes(x = 0.18, y = predicted_1RM), color = "red", size = 3) +
  geom_point(aes(x = predicted_velocity_75_percent_1RM, y = load_75_percent_1RM), color = "green", size = 3) +
  labs(title = "Load-Velocity Relationship with Predicted 1RM and 75% 1RM", x = "Velocity (m/s)", y = "Load (kg)") +
  theme_classic() +
  stat_regline_equation(label.x = 0.2, label.y = 0) +
  annotate("text", x = 0.18, y = predicted_1RM -20, label = paste("Predicted 1RM:", round(predicted_1RM, digits = 2), "kg"), color = "red", angle = 90, vjust = -0.5) +
  geom_vline(xintercept = 0.18, linetype = "dashed", color = "red") +
  annotate("text", x = predicted_velocity_75_percent_1RM + 0.1, y = load_75_percent_1RM + 5, label = paste("75% 1RM:", round(load_75_percent_1RM, digits = 2), "kg"), color = "green") +
  geom_vline(xintercept = max_velocity, linetype = "dashed", color = "purple") +
  annotate("text", x = max_velocity + 0.1, y = 18, label = paste("Max Velocity:", round(max_velocity, digits = 2), "m/s"), color = "purple", angle = 90, vjust = -0.5) +
  annotate("text", x = 0.28, y = 3, label = paste("R²:", round(r_squared, digits = 4)), color = "black") +
  scale_x_continuous(breaks = seq(0, 1.1, by = 0.1))

#Save plot
ggsave("data/load_velocity_plot_subject_1.png")
#End of script
  
