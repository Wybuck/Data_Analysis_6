# Load in packages
library(tidyverse)
library(infer)
library(openintro)

population <- tibble(
  climate_change_affects = c(rep("Yes", 310000), rep("No", 190000))
)

ggplot(population, aes(x = climate_change_affects)) +
  geom_bar() +
  labs(
    x = "", y = "",
    title = "Do you think climate change is affecting your local community?"
  )

population %>%
  count(climate_change_affects) %>%
  mutate(p = n/sum(n))

n <- 180 
samp <- population %>% 
  sample_n(size = n)

samp %>%
  count(climate_change_affects) %>%
  mutate(p = n/sum(n))

# 90% CI
qnorm(0.95, 0, 1)
# 95% CI
qnorm(0.975, 0, 1)
# 85% CI
qnorm(0.925, 0, 1)
# 99% CI
qnorm(0.995, 0, 1)

critical_value <- qnorm(0.975, 0, 1)

sample_props180 <- population %>%
  rep_sample_n(size = 180, reps = 10000, replace = TRUE) %>%
  count(climate_change_affects) %>%
  filter(climate_change_affects == "Yes") %>%
  mutate(p_hat = n / 180) %>%
  mutate(lower = p_hat - (critical_value * sqrt((p_hat*(1-p_hat))/180)), 
         upper = p_hat + (critical_value * sqrt((p_hat*(1-p_hat))/180))) %>%
  mutate(capture_parameter = (lower <= 0.62 & upper >= 0.62))

mean(sample_props180$capture_parameter)

data(births)
non_smoker <- births %>%
  filter(smoke == "nonsmoker")

samp_mean <- mean(non_smoker$m_age)

sd(non_smoker$m_age)

qt(0.95, 99)

lower <- samp_mean - 1.660 * 6.342895
upper <- samp_mean + 1.660 * 6.342895
