library(ggplot2) # Creating data visualizations
theme_set(theme_bw())
setwd("insert working directory here")
RipData <- read.csv("Rip and Undertow Data.csv")

ggplot(RipData, aes(x = Breaker.Height, y = Undertow.Speed)) +
  geom_point(size = 1) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Undertow Speed vs Breaker Height",
       x = "Breaker Height (m)",
       y = "Undertow Speed (m/s)")

ggplot(RipData, aes(x = Breaker.Height, y = Rip.Speed)) +
  geom_point(size = 1) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Rip Speed vs Breaker Height",
       x = "Rip Speed (m/s)",
       y = "Breaker Height (m)")

ggplot(RipData, aes(x = Period, y = Rip.Speed)) +
  geom_point(size = 1) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Rip Speed vs Period",
       x = "Period (s)",
       y = "Rip Speed (m/s)")

ggplot(RipData, aes(x = Period, y = Undertow.Speed)) +
  geom_point(size = 1) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Undertow Speed vs Period",
       x = "Period (s)",
       y = "Undertow Speed (m/s)")

ggplot(RipData, aes(x = Rip.Area, y = Rip.Speed)) +
  geom_point(size = 1) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Rip Speed vs Rip Area",
       x = "Rip Area (m^2)",
       y = "Rip Speed (m/s)") +
  scale_x_continuous(breaks = seq(0, max(RipData$Rip.Spacing), by = 5))

ggplot(RipData, aes(x = Rip.Spacing, y = Rip.Speed)) +
  geom_point(size = 1) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Rip Spacing vs Rip Speed",
       x = "Rip Spacing (m)",
       y = "Rip Speed (m/s)") +
  scale_x_continuous(breaks = seq(0, max(RipData$Rip.Spacing), by = 50))

