library(stringr)
library(forcats)
library(readxl)
library(tidyverse)
library(forecast)
library(rjags)
library(coda)

setwd("C:\\*Directory Goes Here*")

data0 <- read_csv("dynamic_supply_chain_logistics_dataset.csv")

summary(data0)

data0_clean <- data0 %>%
  mutate(
    y = delivery_time_deviation,
    
    traffic_z = as.numeric(scale(traffic_congestion_level)),
    weather_z = as.numeric(scale(weather_condition_severity)),
    port_z    = as.numeric(scale(port_congestion_level)),
    lead_z    = as.numeric(scale(lead_time_days)),
    risk_z    = as.numeric(scale(route_risk_level)),
    customs_z = as.numeric(scale(customs_clearance_time)),
    supplier_z= as.numeric(scale(supplier_reliability_score)),
    fatigue_z = as.numeric(scale(fatigue_monitoring_score))
  ) %>%
  drop_na(y, traffic_z, weather_z, port_z, lead_z, risk_z, customs_z, supplier_z, fatigue_z)

X <- model.matrix(
  ~ traffic_z + weather_z + port_z + lead_z + risk_z + customs_z + supplier_z + fatigue_z,
  data = data0_clean
)[, -1]

jags_data <- list(
  y = data0_clean$y,
  X = X,
  N = nrow(X),
  K = ncol(X)
)

model_string <- "
model {

  for (i in 1:N) {
    y[i] ~ dnorm(mu[i], tau)
    mu[i] <- alpha + inprod(X[i,], beta[])
  }

  alpha ~ dnorm(0, 0.01)

  for (k in 1:K) {
    beta[k] ~ dnorm(0, 0.01)
  }

  sigma ~ dexp(1)
  tau <- pow(sigma, -2)

}
"

jags_model <- jags.model(
  textConnection(model_string),
  data = jags_data,
  n.chains = 3,
  n.adapt = 1000
)

update(jags_model, 1000)

samples <- coda.samples(
  model = jags_model,
  variable.names = c("alpha", "beta", "sigma"),
  n.iter = 5000
)

par(mar=c(3,3,2,1))
plot(samples)
summary(samples)
par(mfrow = c(1, 1))
effectiveSize(samples)
gelman.diag(samples)
traceplot(samples)

traceplot(samples[, "beta[6]"])
traceplot(samples[, "sigma"])


data.frame(
  index = 1:ncol(X),
  feature = colnames(X)
)

# Posterior Table
s <- summary(samples)
posterior_table <- data.frame(
  parameter = rownames(s$statistics),
  mean = s$statistics[, "Mean"],
  sd = s$statistics[, "SD"],
  `2.5%` = s$quantiles[, "2.5%"],
  `97.5%` = s$quantiles[, "97.5%"]
)
posterior_table <- posterior_table %>%
  arrange(desc(abs(mean)))
posterior_table
library(kableExtra)

kable(posterior_table, digits = 3) %>%
  kable_styling(full_width = FALSE)
library(ggplot2)

ggplot(posterior_table, aes(x = reorder(parameter, mean), y = mean)) +
  geom_point() +
  geom_errorbar(aes(ymin = 'X2.5%', ymax = 'X97.5%')) +
  coord_flip()

#=============================================#
# Coefficient Table
#=============================================#


beta_samples <- as.matrix(samples[, grep("beta", varnames(samples))])

beta_summary <- data.frame(
  variable = colnames(X),
  mean = colMeans(beta_samples),
  lower = apply(beta_samples, 2, quantile, 0.025),
  upper = apply(beta_samples, 2, quantile, 0.975)
)
beta_summary <- beta_summary[order(abs(beta_summary$mean), decreasing = TRUE), ]

ggplot(beta_summary, aes(x = reorder(variable, mean), y = mean)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower, ymax = upper)) +
  coord_flip()






library(ggcorrplot)

num_data <- data0 %>% select(where(is.numeric))
corr <- cor(num_data, use = "complete.obs")

ggcorrplot(corr, lab = FALSE)


#=================================================#
#
# Location Mapping
#
#=================================================#


library(ggplot2)
library(maps)

us_map <- map_data("state")

ggplot() +
  geom_polygon(
    data = us_map,
    aes(x = long, y = lat, group = group),
    fill = "gray90",
    color = "darkred"
  ) +
  geom_point(
    data = data0,
    aes(x = vehicle_gps_longitude, y = vehicle_gps_latitude),
    alpha = 0.1,
    size = 0.5
  ) +
  coord_fixed(1.3) +
  theme_minimal()

ggplot() +
  geom_polygon(
    data = us_map,
    aes(x = long, y = lat, group = group),
    fill = "gray90",
    color = "white"
  ) +
  geom_point(
    data = data0,
    aes(
      x = vehicle_gps_longitude,
      y = vehicle_gps_latitude,
      color = delivery_time_deviation
    ),
    alpha = 0.6,
    size = 1
  ) +
  scale_color_viridis_c() +
  coord_fixed(1.3) +
  theme_minimal()
# Going to be a lot of points so was recommended to use
# geom_bin2d()


#=================================================#
#
# Heat Map of delays
#
#=================================================#

ggplot(data0, aes(x = vehicle_gps_longitude, y = vehicle_gps_latitude)) +
  stat_bin2d(aes(fill = after_stat(count)), bins = 50) +
  scale_fill_viridis_c() +
  coord_fixed(1.3) +
  theme_minimal()

#=================================================#
#
# Average Delay by Locations
#
#=================================================#

data0 %>%
  mutate(
    lon_bin = round(vehicle_gps_longitude, 0),
    lat_bin = round(vehicle_gps_latitude, 0)
  ) %>%
  group_by(lon_bin, lat_bin) %>%
  summarise(avg_delay = mean(delivery_time_deviation), .groups = "drop") %>%
  ggplot(aes(x = lon_bin, y = lat_bin, fill = avg_delay)) +
  geom_tile() +
  scale_fill_viridis_c() +
  coord_fixed() +
  theme_minimal()


ggplot(data0, aes(vehicle_gps_longitude, vehicle_gps_latitude)) +
  stat_density_2d(
    aes(fill = ..level..),
    geom = "polygon"
  ) +
  scale_fill_viridis_c() +
  theme_minimal()