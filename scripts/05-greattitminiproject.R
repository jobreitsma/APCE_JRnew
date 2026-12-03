# miniproject great tits

#loading in the latge dataset
datagt <-read_gsdb("https://docs.google.com/spreadsheets/d/10ftwcnis0hG8lLTPbWfEgOxTiErLVfSSDrt0hTB8ywE/")


# sorting some things out we wont use
gtclutch <- datagt$fact_biometry |> dplyr::select(-c(biometry_id, nestbox_id, wing, tarsus, recruit, survival))
gtclutch$layingdatemarch <- gtclutch$layingdate + 31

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

m1 <- glmmTMB::glmmTMB(clutchsize ~ (1|individual_id), family = gaussian(link = "identity"), data = data)
summary(m1)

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

# now with year
m2 <- glmmTMB::glmmTMB(clutchsize ~ (1|year) +(1|individual_id), family = gaussian(link = "identity"), data = data)

var_components <- as.data.frame(glmmTMB::VarCorr(m2)$cond)
print(var_components)
names(var_components)

# Random effect variance
var_individual <- as.numeric(glmmTMB::VarCorr(m2)$cond$individual_id[1, 1])

# Residual variance
var_residual <- sigma(m2)^2

# Calculate repeatability
R_m2 <- var_individual / (var_individual + var_residual)
R_m2
