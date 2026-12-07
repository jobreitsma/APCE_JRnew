# miniproject great tits

#loading in the latge dataset
datagt <-read_gsdb("https://docs.google.com/spreadsheets/d/10ftwcnis0hG8lLTPbWfEgOxTiErLVfSSDrt0hTB8ywE/")


# sorting some things out we won't use
gtclutch <- datagt$fact_biometry |> dplyr::select(-c(biometry_id, nestbox_id, wing, tarsus, recruit, survival))
gtclutch$layingdatemarch <- gtclutch$layingdate + 31
gtclutch <- gtclutch |> left_join(datagt$dim_individual, by = "individual_id") |> #add sex
   filter(sex != "2") #remove all males

# now we have the df with layingdate in the same format as the temperature data

tempdata <- datagt$fact_temperature |> dplyr::select(-c(Tmin, Tmax, month)) |>
 filter(MarchDay >= 0)

# now we will make a new column which is the mean temperature of the last 2 weeks in March per year
# we can later add this one to the old dataset to see if temperature during egg production can influence clutch size
# for this we will use the slider package 

newtempdata <- tempdata |>
  arrange(year, MarchDay) |>
  group_by(year) |>
  mutate(clutchtemp = slider::slide_dbl(
  Tmean, mean, .before = 13,.complete = TRUE)) |> 
  ungroup()

# leftjoin them to make the ultimate cool dataset and filter it a bit
data <- gtclutch |>
  left_join(newtempdata, join_by(year, layingdatemarch == MarchDay)) |>
filter(clutchtemp >= 0) |>
  select(-c(day, Tmean, layingdate)) |> drop_na() |> filter(weight > 10, weight < 25)

# plot
ggplot(data, aes(x = clutchtemp, y = clutchsize)) + geom_point() + geom_smooth(method = "lm")
# negative correlation? maybe misalign insect peak due to breeding too late

ggplot(data, aes(x = weight, y = clutchsize)) + geom_point() + geom_smooth(method = "lm")
# positive correlation? big strong parents can make more eggs?


##############
m1 <- glmmTMB::glmmTMB(clutchsize ~ (1|individual_id), family = gaussian(link = "identity"), data = data)
summary(m1)
confint(m1)

var_components <- as.data.frame(glmmTMB::VarCorr(m1)$cond)
print(var_components)
names(var_components)

# Random effect variance
var_individual <- as.numeric(glmmTMB::VarCorr(m1)$cond$individual_id[1, 1])

# Residual variance
var_residual <- sigma(m1)^2

# Calculate repeatability
R_m1 <- var_individual / (var_individual + var_residual)
R_m1

###################
# now with year
  m2 <- glmmTMB::glmmTMB(clutchsize ~ (1|year) +(1|individual_id), family = gaussian(link = "identity"), data = data)
summary(m2)
confint(m2)
var_components <- as.data.frame(glmmTMB::VarCorr(m2)$cond)
print(var_components)
names(var_components)

# Random effect variance
var_individual <- as.numeric(glmmTMB::VarCorr(m2)$cond$individual_id[1, 1])
var_year <- as.numeric(glmmTMB::VarCorr(m2)$cond$year[1, 1])

# Residual variance
var_residual <- sigma(m2)^2

# Calculate repeatability
R_m2 <- var_individual / (var_individual + var_residual + var_year)
R_m2.2 <- var_year / (var_individual + var_residual + var_year)
R_m2
R_m2.2

####################
m3 <- glmmTMB::glmmTMB(clutchsize ~ clutchtemp + (1|year) +(1|individual_id), family = gaussian(link = "identity"), data = data)
summary(m3)
confint(m3)
m4 <- glmmTMB::glmmTMB(clutchsize ~ weight + (1|year) +(1|individual_id), family = gaussian(link = "identity"), data = data)
summary(m4)
confint(m4)
m5 <- glmmTMB::glmmTMB(clutchsize ~ clutchtemp + (1|year), family = gaussian(link = "identity"), data = data)
summary(m5)


#################
data_T <- data |>
dplyr::group_by(individual_id) |>
dplyr::mutate(
avgclutchtemp = mean(clutchtemp, na.rm = TRUE),
clutchtemp_cen = clutchtemp - avgclutchtemp
) |>
dplyr::ungroup()

m7 <- glmmTMB::glmmTMB(
clutchsize ~ clutchtemp_cen + avgclutchtemp +
(1|individual_id),
family = gaussian(link = "identity"),
data = data_T
)

summary(m7)
confint(m7)

#within ind dens= -0.1902186, ci = -0.2309321 -0.1495051
#btw ind dens= -0.2142911, ci = -0.2631486 -0.1654335

# overlap, no real difference population and individual


library(viridis)

graph_m7 <- ggplot(data_T, aes(x = clutchtemp, y = clutchsize)) +
  geom_line(
    aes(group = individual_id, color = factor(individual_id)),
    alpha = 0.7, linewidth = 0.8
  ) +
  geom_point(
    aes(color = factor(individual_id)),
    alpha = 0.8, size = 1
  ) +
  geom_smooth(
    method = "lm", se = FALSE,
    color = "black", linewidth = 0.7
  ) +
  scale_color_viridis_d(option = "turbo") +
  theme_minimal() +
  theme(legend.position = "none")

graph_m7


library(ggplot2)
library(data.table)
library(ggeffects)

# Annual averages
data_Y <- data_T |>
  dplyr::group_by(year) |>
  dplyr::summarize(
    clutchtemp_year = mean(clutchtemp, na.rm = TRUE),
    avgclutchsize_year = mean(clutchsize, na.rm = TRUE),
    .groups = "drop"
  )

# Between-individual predictions
pred_between <- as.data.table(
  ggpredict(m7, terms = "avgclutchtemp")
)

setnames(pred_between, "x", "dens_between")

# Within-individual predictions
pred_within <- as.data.table(
  ggpredict(m7, terms = "clutchtemp_cen")
)

setnames(pred_within, "x", "denswithin")

# Put within-individual predictions on the same x-axis
dens_midrange <- mean(c(
  min(data_Y$clutchtemp_year, na.rm = TRUE),
  max(data_Y$clutchtemp_year, na.rm = TRUE)
))

pred_within$dens_within2 <-
  pred_within$denswithin + dens_midrange

# Plot

  FigureCentring <- ggplot() +

    # Individual observations
    geom_point(
      data = data_T,
      aes(x = clutchtemp, y = clutchsize,
          colour = "Individual observations"),
      alpha = 0.35,
      size = 1.5
    ) +

    # Between-individual confidence interval
    geom_ribbon(
      data = pred_between,
      aes(
        x = dens_between,
        ymin = conf.low,
        ymax = conf.high
      ),
      fill = "dodgerblue4",
      alpha = 0.15
    ) +

    # Between-individual effect
    geom_line(
      data = pred_between,
      aes(
        x = dens_between,
        y = predicted,
        colour = "Between-individual effect"
      ),
      linewidth = 1.2,
      linetype = 2
    ) +

    # Within-individual confidence interval
    geom_ribbon(
      data = pred_within,
      aes(
        x = dens_within2,
        ymin = conf.low,
        ymax = conf.high
      ),
      fill = "dodgerblue3",
      alpha = 0.15
    ) +

    # Within-individual effect
    geom_line(
      data = pred_within,
      aes(
        x = dens_within2,
        y = predicted,
        colour = "Within-individual effect"
      ),
      linewidth = 1.4
    ) +

    # Legend colours
    scale_colour_manual(
      name = "Relationships:",
      values = c(
        "Individual observations" = "grey60",
        "Individual trends" = "grey40",
        "Between-individual effect" = "darkblue",
        "Within-individual effect" = "orange"
      )
    ) +

    theme_minimal() +

    theme(
      axis.line = element_line(colour = "black"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(
        fill = NA,
        colour = "black"
      ),
      axis.text = element_text(size = 18),
      axis.title = element_text(size = 16),
      legend.position = "bottom",
      legend.title = element_text(size = 16),
      legend.text = element_text(size = 16),
      legend.background = element_blank()
    ) +

    labs(
      x = "Air temperature during egg production (°C)",
      y = "Laid eggs per female",
    )

  print(FigureCentring)

# sick, now try for weight of the females

data_W <- data |>
dplyr::group_by(individual_id) |>
dplyr::mutate(
avgweight = mean(weight, na.rm = TRUE),
weight_cen = weight - avgweight
) |>
dplyr::ungroup()

m8 <- glmmTMB::glmmTMB(
clutchsize ~ weight_cen + avgweight +
(1|individual_id),
family = gaussian(link = "identity"),
data = data_W
)

summary(m8)
confint(m8)

#within ind dens= 0.05370732, ci =  -0.06474301 0.1721576
#btw ind dens= 0.15421621, ci = 0.06558651 0.2428459

# overlap, no real difference population and individual

graph_m8 <- ggplot(data_W, aes(x = weight, y = clutchsize)) +
  geom_line(
    aes(group = individual_id, color = factor(individual_id)),
    alpha = 0.7, linewidth = 0.8
  ) +
  geom_point(
    aes(color = factor(individual_id)),
    alpha = 0.8, size = 1
  ) +
  geom_smooth(
    method = "lm", se = FALSE,
    color = "black", linewidth = 0.7
  ) +
  scale_color_viridis_d(option = "turbo") +
  theme_minimal() +
  theme(legend.position = "none")

graph_m8


library(ggplot2)
library(data.table)
library(ggeffects)

# Annual averages
data_X <- data_W |>
  dplyr::group_by(year) |>
  dplyr::summarize(weight_year = mean(weight, na.rm = TRUE),
    clutchsize_year = mean(clutchsize, na.rm = TRUE),
    .groups = "drop" )


# Between-individual predictions
pred_between <- as.data.table(ggpredict(m8, terms = "avgweight"))

setnames(pred_between, "x", "weight_between")


# Within-individual predictions
pred_within <- as.data.table(
  ggpredict(m8, terms = "weight_cen"))

setnames(pred_within, "x", "weightwithin")


# Put within-individual predictions on the same x-axis
weight_midrange <- mean(c( min(data_X$weight_year, na.rm = TRUE),
  max(data_X$weight_year, na.rm = TRUE)))

pred_within$weight_within2 <- pred_within$weightwithin + weight_midrange


# Make the plot
FigureCentring2 <- ggplot() +

  # Individual observations
  geom_point(data = data_W, aes( x = weight, y = clutchsize,colour = "Individual observations" ),alpha = 0.35, size = 1.5) +

  # Between-individual confidence interval
  geom_ribbon(data = pred_between, aes(x = weight_between,ymin = conf.low, ymax = conf.high),
    fill = "dodgerblue3", alpha = 0.15) +

  # Between-individual effect
  geom_line(data = pred_between,
    aes(x = weight_between, y = predicted, colour = "Between-individual effect" ),
    linewidth = 1.2, linetype = 2) +

  # Within-individual confidence interval
  geom_ribbon(data = pred_within,
    aes(x = weight_within2, ymin = conf.low, ymax = conf.high),
    fill = "dodgerblue3",
    alpha = 0.15
  ) +

  # Within-individual effect
  geom_line(data = pred_within, aes(x = weight_within2, y = predicted,colour = "Within-individual effect"),
    linewidth = 1.4) +

  # Legend
  scale_colour_manual(name = "Relationships:",values = c(
      "Individual observations" = "grey60",
      "Individual trends" = "grey40",
      "Between-individual effect" = "darkblue",
      "Within-individual effect" = "orange")) +

  theme_minimal() +

  theme(
    axis.line = element_line(colour = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(
      fill = NA,
      colour = "black"),
    axis.text = element_text(size = 18),
    axis.title = element_text(size = 16),
    legend.position = "bottom",
    legend.title = element_text(size = 16),
    legend.text = element_text(size = 16),
    legend.background = element_blank()) +

  labs(x = "Maternal weight (g)", y = "Laid eggs per female")

print(FigureCentring2)


####################### some new repeatability calculations for the table
var_components <- as.data.frame(glmmTMB::VarCorr(m3)$cond)
print(var_components)
names(var_components)

# Random effect variance
var_individual <- as.numeric(glmmTMB::VarCorr(m3)$cond$individual_id[1, 1])
var_year <- as.numeric(glmmTMB::VarCorr(m3)$cond$year[1, 1])

# Residual variance
var_residual <- sigma(m3)^2

# Calculate repeatability
R_m3 <- var_individual / (var_individual + var_residual + var_year)
R_m3.2 <- var_year / (var_individual + var_residual + var_year)
R_m3 # 0.527
R_m3.2 # 0.084

###### model 4 in the table

var_components <- as.data.frame(glmmTMB::VarCorr(m7)$cond)
print(var_components)
names(var_components)

# Random effect variance
var_individual <- as.numeric(glmmTMB::VarCorr(m7)$cond$individual_id[1, 1])

# Residual variance
var_residual <- sigma(m7)^2

# Calculate repeatability
R_m7 <- var_individual / (var_individual + var_residual)
R_m7 # 0.558


########## model 5 in the table

var_components <- as.data.frame(glmmTMB::VarCorr(m4)$cond)
print(var_components)
names(var_components)

# Random effect variance
var_individual <- as.numeric(glmmTMB::VarCorr(m4)$cond$individual_id[1, 1])
var_year <- as.numeric(glmmTMB::VarCorr(m4)$cond$year[1, 1])

# Residual variance
var_residual <- sigma(m4)^2

# Calculate repeatability
R_m4 <- var_individual / (var_individual + var_residual + var_year)
R_m4.2 <- var_year / (var_individual + var_residual + var_year)
R_m4 # 0.515
R_m4.2 # 0.106

###### model 6 in the table

var_components <- as.data.frame(glmmTMB::VarCorr(m8)$cond)
print(var_components)
names(var_components)

# Random effect variance
var_individual <- as.numeric(glmmTMB::VarCorr(m8)$cond$individual_id[1, 1])

# Residual variance
var_residual <- sigma(m8)^2

# Calculate repeatability
R_m8 <- var_individual / (var_individual + var_residual)
R_m8 # 0.543


# see how many individuals
individual_counts <- data %>%
  group_by(individual_id) %>%
  summarise(occurrences = n(), .groups = "drop")

frequency_distribution %>%
  summarise(
    total_individuals = sum(number_of_individuals),
    total_occurrences = sum(occurrences * number_of_individuals),
    total_percentage = sum(number_of_individuals) / 2202 * 100
  )

summary(m7)
summary(m8)
