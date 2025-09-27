# Cargar bibliotecas en R
install.packages("haven", "tidyverse", "lubridate", "janitor", "plyr", "dplyr", "openair", "data.table", "dlnm", "gnm", "splines")

library(haven)
library(tidyverse)
library(lubridate)
library(janitor)
library(plyr)
library(dplyr)
library(openair)
library(data.table) # HANDLE LARGE DATASETS
library(dlnm) ; library(gnm) ; library(splines) # MODELLING TOOLS
library(RColorBrewer)
library(SALURhelper)

###Work direction
setwd("C:/Users/karla/Onedrive/Escritorio/mapa/datos_salurbal_CIE10")


##Data:

set_file <- list.files("C:/Users/karla/Onedrive/Escritorio/mapa/datos_salurbal_CIE10")

##In this case all files will be opened and stored in the list called data

datos <- list()
for(i in set_file)
{
  number <- substr(i,1,7)
  datos[[as.character(number)]] <-read_sas(i)
  
}

for(i in set_file )
{
  number <- substr(i,1,7)
  datos[[number]] <- datos[[number]] %>% mutate(year_month=format(as.Date(allDate),"%Y-%m"),
                                                doy=yday(allDate),
                                                dow=wday(allDate),
                                                year_month_dow=paste(year_month,"-",dow))
  
  
  
  
}



j <- 0
for (i in set_file)
{
  number <- substr(i,1,7)
  if(j==0)
  {
    summary_datos <- datos[[number]] %>% filter(thisage %in% c("20-34","35-49","50-64","65+"))%>% 
      summarise(country=unique(country),salid1=unique(salid1),
                sum_diab=sum(diabetes),
                mean_diab=mean(diabetes),
                median_diab=median(diabetes),
                min_diab=min(diabetes),
                max_diab=max(diabetes),
                sum_kidney=sum(kidney),
                mean_kidney=mean(kidney),
                median_kidney=median(kidney),
                min_kidney=min(kidney),
                max_kidney=max(kidney))
    j<-j+1
  }
  else
  {
    
    aux <-  datos[[number]] %>% filter(thisage %in% c("20-34","35-49","50-64","65+"))%>% 
      summarise(country=unique(country),salid1=unique(salid1),
                sum_diab=sum(diabetes),
                mean_diab=mean(diabetes),
                median_diab=median(diabetes),
                min_diab=min(diabetes),
                max_diab=max(diabetes),
                sum_kidney=sum(kidney),
                mean_kidney=mean(kidney),
                median_kidney=median(kidney),
                min_kidney=min(kidney),
                max_kidney=max(kidney))
    
    summary_datos <- rbind(summary_datos,aux)
    
  }
  
}


table(summary_datos$country)

#Convert the list to a data frame
datos_df<-rbind.fill(lapply(datos, as.data.frame))

## We create a vector with all city labels (nsalid1).
cities <- datos_df$salid1 |> unique()


#Check empty cells
sum(is.na(datos_df$L1ADtemp_pw))
sum(datos_df$L1ADtemp_pw == "")

#see column names
colnames(datos_df)

#Collapse death count by age group and day, excluding minors (<20)
datos_df_corr<-datos_df %>%
  clean_names() %>% 
  select(all_date, kidney, l1a_dtemp_pw, thisage, country, salid1, deaths, l1a_dtemp_x, tmp_pw_percentile, tmp_x_percentile, year_month, doy, dow, year_month_dow) %>% 
  mutate(all_date = as.Date(all_date)) %>%
  filter(thisage %in% c("20-34", "35-49", "50-64", "65+")) %>% 
  dplyr::rename(date = all_date) %>% 
  select(-thisage) 

setDT(datos_df_corr) 

gc()

#summarize deaths per day
datos_df_corr2 <- datos_df_corr[, 
                                .(kidney_d = sum(kidney, na.rm = TRUE), 
                                  l1a_dtemp_pw = mean(l1a_dtemp_pw, na.rm = TRUE),
                                  l1a_dtemp_x=mean(l1a_dtemp_x, na.rm = TRUE),
                                  tmp_pw_percentile=mean(tmp_pw_percentile, na.rm = TRUE),
                                  tmp_x_percentile=mean(tmp_x_percentile, na.rm = TRUE),
                                  country = first(country),
                                  year_month=first(year_month),
                                  doy=first(doy),
                                  dow=first(dow),
                                  year_month_dow=first(year_month_dow)),
                                by = .(date, salid1)]

# DEFINE SERIES OF UNIQUE LIAD AND DATES
seql1ad <- sort(unique(datos_df_corr2$salid1))
seqdate <- sort(unique(datos_df_corr2$date))

# ORDER (IMPORTANT FOR KEEPING THE TIME SERIES SEQUENCE BY MSOA)
setkey(datos_df_corr2, salid1, date)

#generate year and month
datos_df_corr2[, `:=`(year=year(date), month=month(date))]

#Temp_measure <- "tmp_pw_percentile"           #use temperature degree Celsius percentile 
minTp <- min(datos_df_corr2[["tmp_pw_percentile"]], na.rm=TRUE) 
maxTp <- max(datos_df_corr2[["tmp_pw_percentile"]], na.rm=TRUE)
medTp <- median(datos_df_corr2[["tmp_pw_percentile"]], na.rm=TRUE)
quan01p <- quantile(datos_df_corr2[["tmp_pw_percentile"]], probs = 0.01, na.rm = TRUE)
quan25p <- quantile(datos_df_corr2[["tmp_pw_percentile"]], probs = 0.25, na.rm = TRUE)
quan75p <- quantile(datos_df_corr2[["tmp_pw_percentile"]], probs = 0.75, na.rm = TRUE)
quan99p <- quantile(datos_df_corr2[["tmp_pw_percentile"]], probs = 0.99, na.rm = TRUE)

#Temp_measure <- "tmp_pw"           #use temperature  Celsius degree
minT <- min(datos_df_corr2[["l1a_dtemp_pw"]], na.rm=TRUE) 
maxT <- max(datos_df_corr2[["l1a_dtemp_pw"]], na.rm=TRUE)
medT <- median(datos_df_corr2[["l1a_dtemp_pw"]], na.rm=TRUE)
quan01 <- quantile(datos_df_corr2[["l1a_dtemp_pw"]], probs = 0.01, na.rm = TRUE)
quan25 <- quantile(datos_df_corr2[["l1a_dtemp_pw"]], probs = 0.25, na.rm = TRUE)
quan75 <- quantile(datos_df_corr2[["l1a_dtemp_pw"]], probs = 0.75, na.rm = TRUE)
quan99 <- quantile(datos_df_corr2[["l1a_dtemp_pw"]], probs = 0.99, na.rm = TRUE)


#percentiles as values between 0 and 1
df3 <- datos_df_corr2 |> 
  mutate(t_percent = tmp_pw_percentile/100)
head(df3, 14)


#strata
setDT(df3)
df3[, strata:=factor(paste(salid1, year, month, dow, sep=":"))] #creating 'strata' variable, making salid1 also part of stratification

#Table 1-percentiles
table1 <- df3[, .(
  deaths = sum(kidney_d, na.rm = TRUE),
  p10 = quantile(l1a_dtemp_pw, probs = 0.10, na.rm = TRUE),
  p50 = quantile(l1a_dtemp_pw, probs = 0.50, na.rm = TRUE),
  p90 = quantile(l1a_dtemp_pw, probs = 0.90, na.rm = TRUE)
), by = country]

# We define our predictor knot locations to percentile form.
pred_knots <- quantile(df3[["t_percent"]], c(10, 75, 90)/100, na.rm=T)

# We specify the locations of the knots in the lag space by choosing the 
# number of lags to include in our model and the number of knots to include
# in the lag space. 
n_lag <- 21
lag_knots <- logknots(n_lag, nk = 3)

# The function below get_cen accepts the output of crosspred or crossreduce
# and returns the temperature that predicts the lowest risk. The crossreduce 
# output (curve) is what is most widely used, and is what is shown below. 
get_cen <- function(crosspred) {
  # We only need this if statement because the output of crosspred and 
  # crossreduce is slightly different. We want this function to work with both.
  if(!is.null(crosspred$fit)) {
    crosspred$predvar[which.min(crosspred$fit)]
  } else if(!is.null(crosspred$allfit)) {
    crosspred$predvar[which.min(crosspred$allfit)]
  } else {
    print("Unable to locate minimum.")
  }
}


# Model-lag 21 ------------------------------------------------------------

# This time we group our cross-basis by city.
cb21 <- crossbasis(df3$t_percent,
                   lag = n_lag,
                   argvar = list(fun = "ns", knots = pred_knots),
                   arglag = list(fun = "ns", knots = lag_knots),
                   group = df3$salid1)


# As before, we fit our model. This time we are incorporating data from all cities.
df3[,  keep:=sum(kidney_d)>0, by=strata] 
model21 <- gnm(kidney_d ~ cb21, 
               family = quasipoisson(),
               eliminate = strata,
               data = df3)
summary(model21)

# Cumulative curve in 1D space (temperature)
perc_graph <- c(0.01, 0.25, 0.50, 0.75, 0.99)


red21 <- crossreduce(cb21, model21, at = seq(0, 1, by = .01), cen = 0.5)
red21 <- crossreduce(cb21, model21, at = seq(0, 1, by = .01), cen = get_cen(red21))

get_cen(red21)
###MMTP=0.82

#Mortality-temperature curve
plot(red21,
     xlab = "Temperature percentile",
     ylab = "RR",
     xaxt = "n",
     type = "n",
     cex.lab = 1.5,
     cex.axis = 1.5
)

split_point <- which.min(abs(red21$predvar - 0.82))


x_left <- red21$predvar[1:split_point]
y_lower_left <- red21$RRlow[1:split_point]
y_upper_left <- red21$RRhigh[1:split_point]
polygon(c(x_left, rev(x_left)),
        c(y_lower_left, rev(y_upper_left)),
        col = rgb(0, 0, 1, 0.2), border = NA)

x_right <- red21$predvar[split_point:length(red21$predvar)]
y_lower_right <- red21$RRlow[split_point:length(red21$predvar)]
y_upper_right <- red21$RRhigh[split_point:length(red21$predvar)]
polygon(c(x_right, rev(x_right)),
        c(y_lower_right, rev(y_upper_right)),
        col = rgb(1, 0, 0, 0.2), border = NA)

lines(x_left, red21$RRfit[1:split_point], col = "blue", lwd = 2)
lines(x_right, red21$RRfit[split_point:length(red21$predvar)], col = "red", lwd = 2)

axis(1, at = pretty(red21$predvar), labels = pretty(red21$predvar) * 100, cex.axis = 1.5)

for (p in perc_graph) {
  abline(v = p, lty = 2, col = "#666666", lwd = 2.0)
}

abline(v = red21$predvar[split_point], lty = 4, col = "#404040", lwd = 2.5)


#Estimate RR
rr_est21_c <- data.frame(temp_perc=red21$predvar,rr=red21$RRfit,lim_inf=red21$RRlow,lim_sup=red21$RRhigh)
rr_est21_c <- round(rr_est21_c,2)
rr_est21_c

write.csv(rr_est21_c,"C:/Users/karla.rangel/Documents/tesis_karla/rr_lag21_kd_update.csv")

# ###AGE GROUPS -------------------------------------------------------

setDT(datos_df) 
datos_df <- dplyr::rename(datos_df, date = allDate)
datos_df <- datos_df |> 
  mutate(t_percent = tmp_pw_percentile/100)
head(datos_df, 14)


#database
df4 <- datos_df |> select(date,thisage,salid1,kidney,dow,year_month,t_percent, doy, dow,year_month_dow)|> 
  filter(thisage %in% c("20-34", "35-49", "50-64", "65+")) |> 
  mutate(thisage = thisage |> 
           fct_collapse(`<65` = c("20-34", "35-49", "50-64"),
                        `65+` = c("65+"))) |> 
  dplyr::summarize(across(c(kidney), sum),
                   across(c(t_percent), first), .by = c(date, thisage,salid1)) |> 
  mutate(strata = paste(thisage,
                        year(date),
                        month(date),
                        wday(date), sep = ":") |> factor(),
         under_65      = ifelse(thisage == "<65", 1, 0),    
         over_65       = ifelse(thisage == "65+", 1, 0))

setDT(df4) 

df4 <-df4 |>
  mutate(year_month=format(as.Date(date),"%Y-%m"),
         doy=yday(date),
         dow=wday(date),
         year_month_dow=paste(year_month,"-",dow))


df4[, strata:=factor(paste(salid1, thisage, year_month, dow, sep=":"))] #creating 'strata' variable, making salid1 also part of stratification
head(df4, 14)

minTpc <- min(df4[["t_percent"]], na.rm=TRUE) 
maxTpc <- max(df4[["t_percent"]], na.rm=TRUE)
medianTpc <- median(df4[["t_percent"]], na.rm=TRUE)

cb21a <- crossbasis(df4$t_percent,
                    lag = n_lag,
                    argvar = list(fun = "ns", knots = pred_knots),
                    arglag = list(fun = "ns", knots = lag_knots),
                    group = paste(df4$salid1, df4$thisage, sep = ":") |> as_factor())
summary(cb21a)

# We can now fit our model as before. In this model, the term cb2 would yield the
# temperature-mortality association as we have see before. However, the association 
# now "adjusts" for age, because age is part of the strata
setDT(df4)
df4[,  keep:=sum(kidney)>0, by=strata] 
model2a <- gnm(kidney ~ cb21a,
               family = quasipoisson(),
               eliminate = strata, 
               data = df4)



# We define a interaction cross-basis for the young, middle aged, and older 
# populations groups.
cb_age1 <- cb21a * df4$under_65     
cb_age2 <- cb21a * df4$over_65      

# In these updated models, the meaning of the cb2 term changes to be the
# temperature-mortality association in the reference group.
model_age1 <- update(model2a, . ~ . + cb_age2) # reference group: <65
model_age2 <- update(model2a, . ~ . + cb_age1) # reference group:  65+

#Statistical interaction
anova(model2a, model_age1, test = "LRT")
anova(model2a, model_age2, test = "LRT")

# Finally, we use these models to get our exposure-response curves.
red_age1 <- crossreduce(cb21a, model_age1, at = seq(0, 1, by = 0.01), cen = medianTpc)
red_age2 <- crossreduce(cb21a, model_age2, at = seq(0, 1, by = 0.01), cen = medianTpc)

red_age1 <- crossreduce(cb21a, model_age1, at = seq(0, 1, by = 0.01), cen = get_cen(red_age1))
red_age2 <- crossreduce(cb21a, model_age2, at = seq(0, 1, by = 0.01), cen = get_cen(red_age2))

get_cen(red_age1)
#0.86

get_cen(red_age2)
#0.81

#Mortality -temperature curve
plot(red_age1,
     xlab = "Temperature percentiles",
     ylab = "RR",
     xaxt = "n",
     col = colores[1],
     ci.arg = list(col = alpha(colores[1], 0.2)),
     ylim=c(1.0,1.4),
     cex.lab = 1.5,    
     cex.axis = 1.5    
)

lines(red_age2,
      ci = "area",
      col = colores[2],
      ci.arg = list(col = alpha(colores[2], 0.2)))


for (p in perc_graph) {
  abline(v = p, lty = 2, col = "#666666", lwd = 2.0)
}

pred_values <- pretty(c(red_age1$predvar, red_age2$predvar))
axis(1, at = pred_values, labels = pred_values * 100, cex.axis = 1.5)


legend("topright",
       c("Under 65", "65 or Over"),
       col = c(colores[1], colores[2]),
       lty = 1,
       lwd = 2.5,
       inset = c(0.11, 0.05),
       cex = 1.1,            
       x.intersp = 1.1,
       y.intersp = 0.9,
       adj = 0,
       text.width = 0.06,
       bg = "white")

##EXPORT RR
rr_est_u65 <- data.frame(temp_perc=red_age1$predvar,rr=red_age1$RRfit,lim_inf=red_age1$RRlow,lim_sup=red_age1$RRhigh)
rr_est_u65 <- round(rr_est_u65,2)
rr_est_u65
write.csv(rr_est_u65,"C:/Users/karla.rangel/Documents/tesis_karla/rr_u65_kd_update.csv")

rr_est_65more <- data.frame(temp_perc=red_age2$predvar,rr=red_age2$RRfit,lim_inf=red_age2$RRlow,lim_sup=red_age2$RRhigh)
rr_est_65more <- round(rr_est_65more,2)
rr_est_65more
write.csv(rr_est_65more,"C:/Users/karla.rangel/Documents/tesis_karla/rr_65more_kd_update.csv")


# CLIMATE ZONES --------------------------------------------------------

BEC_L1AD_08162023 <- read.csv("C:/Users/karla.rangel/Downloads/BEC_L1AD_08162023.csv")
View(BEC_L1AD_08162023)

BEC_L1AD_08162023 <- BEC_L1AD_08162023 %>%
  mutate(clima_rec = case_when(
    BECCZL1AD %in% c("1", "2", "3", "4") ~ "Tropical",
    BECCZL1AD %in% c("5", "6", "7", "8") ~ "Arid",
    BECCZL1AD %in% c("9", "10", "11", "12", "13", "14", "15", "16", "17") ~ "Temperate",
    BECCZL1AD %in% c("18", "19", "20", "21", "22", "23", "24", "25", "26", "27", "28", "29") ~ "Continental",
    BECCZL1AD %in% c("30", "31") ~ "Polar",
    TRUE ~ "Otros"  # For values outside the categories
  ))

table(BEC_L1AD_08162023$clima_rec)

BEC_L1AD_08162023 <- dplyr::rename(BEC_L1AD_08162023, salid1 = SALID1)

climate_zone <- BEC_L1AD_08162023 %>%
  select(salid1, clima_rec)

table(climate_zone$clima_rec)
datos_df_corr3 <- datos_df_corr2 %>%
  left_join(climate_zone, by = "salid1")

any(is.na(datos_df_corr3$clima_rec))
sum(is.na(datos_df_corr3$clima_rec))
table(datos_df_corr3$clima_rec)

#analysis
setDT(datos_df_corr3) 
head(datos_df_corr3, 14)
datos_df_corr3 <- datos_df_corr3 |> 
  mutate(t_percent = tmp_pw_percentile/100)

df9 <- datos_df_corr3 |> 
  select(date, salid1, kidney_d, dow, year_month, t_percent, doy, l1a_dtemp_pw,
         year_month_dow, clima_rec, country) |> 
  dplyr::summarize(
    across(kidney_d, sum),
    across(t_percent, first), 
    across(l1a_dtemp_pw, first), 
    across(l1a_dtemp_pw, first), 
    .by = c(date, salid1, clima_rec)  
  ) |> 
  mutate(
    strata = paste(salid1, clima_rec, year(date), month(date), wday(date), sep = ":") |> factor(),
    Arid      = ifelse(clima_rec == "Arid", 1, 0),    
    Polar     = ifelse(clima_rec == "Polar", 1, 0),
    Temperate = ifelse(clima_rec == "Temperate", 1, 0),
    Tropical  = ifelse(clima_rec == "Tropical", 1, 0)
  )

df9<-df9[df9$clima_rec !="Polar",]

setDT(df9) 
df9 <-df9 |>
  mutate(year_month=format(as.Date(date),"%Y-%m"),
         doy=yday(date),
         dow=wday(date),
         year_month_dow=paste(year_month,"-",dow))

table1 <- df9[, .(
  deaths = sum(kidney_d, na.rm = TRUE),
  p10 = round(quantile(l1a_dtemp_pw, probs = 0.10, na.rm = TRUE), 1),
  median = round(median(l1a_dtemp_pw, na.rm = TRUE), 1),
  p90 = round(quantile(l1a_dtemp_pw, probs = 0.90, na.rm = TRUE), 1)
), by = .(country, clima_rec)]


df9[, strata:=factor(paste(salid1, clima_rec, year_month, dow, sep=":"))] #creating 'strata' variable, making salid1 also part of stratification
head(df9, 14)

minTpc <- min(df9[["t_percent"]], na.rm=TRUE) 
maxTpc <- max(df9[["t_percent"]], na.rm=TRUE)
medianTpc <- median(df9[["t_percent"]], na.rm=TRUE)

cb21_cz <- crossbasis(df9$t_percent,
                      lag = n_lag,
                      argvar = list(fun = "ns", knots = pred_knots),
                      arglag = list(fun = "ns", knots = lag_knots),
                      group = paste(df9$salid1, df9$country, sep = ":") |> as_factor())
summary(cb21_cz)

setDT(df9)
df9[,  keep:=sum(kidney_d)>0, by=strata] 
model_climate <- gnm(kidney_d ~ cb21_cz,
                     family = quasipoisson(),
                     eliminate = strata, 
                     data = df9)
#WITHOUT POLAR CLIMATE ZONE

cb_climate1 <- cb21_cz * df9$Arid     
cb_climate2 <- cb21_cz * df9$Temperate
cb_climate3 <- cb21_cz * df9$Tropical

model_climate1 <- update(model_climate, . ~ . + cb_climate2 + cb_climate3 ) # reference group: Arid
model_climate2 <- update(model_climate, . ~ . + cb_climate1 + cb_climate3 ) # reference group: Temperate
model_climate3 <- update(model_climate, . ~ . + cb_climate1 + cb_climate2 ) # reference group: Tropical

anova(model_climate, model_climate1, test = "LRT")

red_climate1 <- crossreduce(cb21_cz, model_climate1, at = seq(0, 1, by = .01), cen = medianTpc)
red_climate2 <- crossreduce(cb21_cz, model_climate2, at = seq(0, 1, by = .01), cen = medianTpc)
red_climate3 <- crossreduce(cb21_cz, model_climate3, at = seq(0, 1, by = .01), cen = medianTpc)

red_climate1 <- crossreduce(cb21_cz, model_climate1, at = seq(0, 1, by = .01), cen = get_cen(red_climate1))
red_climate2 <- crossreduce(cb21_cz, model_climate2, at = seq(0, 1, by = .01), cen = get_cen(red_climate2))
red_climate3 <- crossreduce(cb21_cz, model_climate3, at = seq(0, 1, by = .01), cen = get_cen(red_climate3))


get_cen(red_climate1)
#0.83

get_cen(red_climate2)
#0.82

get_cen(red_climate3)
#0.31

#update
colores <- brewer.pal(3, "Set1")
plot(red_climate1, xlab = "Temperature percentiles", ylab = "RR",  xaxt = "n", cex.lab = 1.5, cex.axis = 1.5, 
     col = colores[1], ci.arg = list(col=alpha(colores[1], 0.2)))
lines(red_climate2, ci = "area", col = colores[2], ci.arg = list(col = alpha(colores[2], 0.2)))
lines(red_climate3, ci = "area", col = colores[3], ci.arg = list(col = alpha(colores[3], 0.2)))
for (p in perc_graph) {
  abline(v = p, lty = 2, col = "#666666", lwd = 2.0)
}
pred_values <- pretty(c(red_climate1$predvar, red_climate2$predvar, red_climate3$predvar))
axis(1, at = pred_values, labels = pred_values * 100, cex.axis = 1.5)
legend("topright", c("Arid", "Temperate", "Tropical"), col = c(colores[1], colores[2], colores[3]), lty = 1, lwd=2.5, inset = c(0.11, 0.05), cex = 1.1, x.intersp = 0.2, y.intersp = 0.9, adj=0, text.width=0.08, bg = "white" )

##EXPORT RR
rr_est_arid <- data.frame(temp_perc=red_climate1$predvar,rr=red_climate1$RRfit,lim_inf=red_climate1$RRlow,lim_sup=red_climate1$RRhigh)
rr_est_arid <- round(rr_est_arid,2)
rr_est_arid
write.csv(rr_est_arid,"C:/Users/karla.rangel/Documents/tesis_karla/rr_est_arid_kdFINAL.csv")

rr_est_temp <- data.frame(temp_perc=red_climate2$predvar,rr=red_climate2$RRfit,lim_inf=red_climate2$RRlow,lim_sup=red_climate2$RRhigh)
rr_est_temp <- round(rr_est_temp,2)
rr_est_temp
write.csv(rr_est_temp,"C:/Users/karla.rangel/Documents/tesis_karla/rr_est_templado_kdFINAL.csv")

rr_est_trop <- data.frame(temp_perc=red_climate3$predvar,rr=red_climate3$RRfit,lim_inf=red_climate3$RRlow,lim_sup=red_climate3$RRhigh)
rr_est_trop <- round(rr_est_trop,2)
rr_est_trop
write.csv(rr_est_trop,"C:/Users/karla.rangel/Documents/tesis_karla/rr_est_tropical_kdFINAL.csv")

# EXCESS DEATH FRACTION ---------------------------------------------------

# global backward attributable risk of temperature (number and fraction)
attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82)
[1] 0.05735912

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82,range=c(0.82,1.00))
[1]  0.01446153
sim_afsimheat <- attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82,range=c(0.82,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.01446153  0.01225483  0.01661208 
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5% 1.446153    1.225483    1.661208 


af_extrheat <- attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82,range=c(0.95,1.00))
[1] 0.009175109
afsim_extrheat <- attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.009175109     0.007752771      0.01063875 
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.9175109       0.7752771        1.063875 

afsimcold <- attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82,range=c(0.00,0.82))
[1] 0.0430488
af_simcold <- attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82,range=c(0.00,0.82) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.0430488  0.03032814   0.0542932
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 4.30488    3.032814     5.42932  

af_extrcold <- attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82,range=c(0.00,0.05))
[1] 0.0109364
afsim_extrcold <- attrdl(df3$t_percent,cb21,df3$kidney_d,model21,dir="back",cen=0.82,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.0109364      0.00961687      0.01224563
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5%  1.09364        0.961687        1.224563


# EDF PER AGE GROUP: <65 ---------------------------------------------------

#database
df4 <- datos_df |> select(date,thisage,salid1,kidney,dow,year_month,t_percent, doy, dow,year_month_dow)|> 
  filter(thisage %in% c("20-34", "35-49", "50-64", "65+")) |> 
  mutate(thisage = thisage |> 
           fct_collapse(`<65` = c("20-34", "35-49", "50-64"),
                        `65+` = c("65+"))) |> 
  dplyr::summarize(across(c(kidney), sum),
                   across(c(t_percent), first), .by = c(date, thisage,salid1)) |> 
  mutate(strata = paste(thisage,
                        year(date),
                        month(date),
                        wday(date), sep = ":") |> factor(),
         under_65      = ifelse(thisage == "<65", 1, 0),    
         over_65       = ifelse(thisage == "65+", 1, 0))

setDT(df4) 

df_u65 <- df4[thisage == "<65"]


cb21_u65 <- crossbasis(df_u65$t_percent,
                       lag = n_lag,
                       argvar = list(fun = "ns", knots = pred_knots),
                       arglag = list(fun = "ns", knots = lag_knots),
                       group = paste(df_u65$salid1, df_u65$thisage, sep = ":") |> as_factor())


# As before, we fit our model. This time we are incorporating data from all cities.
df_u65[,  keep:=sum(kidney)>0, by=strata] 
model21_u65 <- gnm(kidney ~ cb21_u65, 
                   family = quasipoisson(),
                   eliminate = strata,
                   data = df_u65)
summary(model21_u65)


red21_u65 <- crossreduce(cb21_u65, model21_u65, at = seq(0, 1, by = .01), cen = medianTpc)
red21_u65 <- crossreduce(cb21_u65, model21_u65, at = seq(0, 1, by = .01), cen = get_cen(red21_u65))

get_cen(red21_u65)
#0.86

# global backard attributable fraction
attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86)
#0.06073555


set.seed(1234)
afsim <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.03450114 0.08561691 
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
# 3.450114 8.561691

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,range=c(0.86,1.00))
sim_afsimheat <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,range=c(0.86,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.197261  -0.2076944   0.5758202 

af_extrheat <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,range=c(0.95,1.00))
afsim_extrheat <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#   af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.001388276     -0.00129388     0.004102484
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5%   0.1388276       -0.129388       0.4102484

afsimcold <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,range=c(0.00,0.86))
af_simcold <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,range=c(0.00,0.86) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#      afsimcold af.low.cold af.upp.cold
#2.5% 0.0587783  0.03646377  0.08141721
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5%  5.87783    3.646377    8.141721

af_extrcold <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,range=c(0.00,0.05))
afsim_extrcold <- attrdl(df_u65$t_percent,cb21_u65,df_u65$kidney,model21_u65,dir="back",cen=0.86,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#af_extrcold af.low.extrcold af.upp.extrcold
#2.5%  0.01130014     0.008675257      0.01384684
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#af_extrcold af.low.extrcold af.upp.extrcold
#2.5%    1.130014       0.8675257        1.384684


# EDF PER AGE GROUP:  >=65 ---------------------------------------------------
setDT(df4)
df_65more <- df4[thisage == "65+"]

cb21_65more <- crossbasis(df_65more$t_percent,
                          lag = n_lag,
                          argvar = list(fun = "ns", knots = pred_knots),
                          arglag = list(fun = "ns", knots = lag_knots),
                          group = paste(df_65more$salid1, df_65more$thisage, sep = ":") |> as_factor())


# As before, we fit our model. This time we are incorporating data from all cities.
df_65more[,  keep:=sum(kidney)>0, by=strata] 
model21_65more <- gnm(kidney ~ cb21_65more, 
                      family = quasipoisson(),
                      eliminate = strata,
                      data = df_65more)
summary(model21_65more)


red21_65more <- crossreduce(cb21_65more, model21_65more, at = seq(0, 1, by = .01), cen = 0.5)
red21_65more <- crossreduce(cb21_65more, model21_65more, at = seq(0, 1, by = .01), cen = get_cen(red21_65more))

get_cen(red21_65more)
###MMTP=0.83


# global backward attributable fraction
attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83)
[1]  0.122705  ***
  
set.seed(1234)
afsim <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.1040351 0.1401540  
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
#   10.40351 14.01540    

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,range=c(0.83,1.00))
[1] 0.0187178
sim_afsimheat <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,range=c(0.83,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.02246493   0.0194346  0.02544877
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5%  2.246493     1.94346    2.544877


af_extrheat <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,range=c(0.95,1.00))
[1] 0.01474899
afsim_extrheat <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.01474899      0.01278654      0.01684835
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 1.474899        1.278654        1.684835

afsimcold <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,range=c(0.00,0.81))
[1]0.1008197
af_simcold <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,range=c(0.00,0.81) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.1008197  0.08503705   0.1170792
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 10.08197    8.503705    11.70792 

af_extrcold <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,range=c(0.00,0.05))
[1] 0.01838771
afsim_extrcold <- attrdl(df_65more$t_percent,cb21_65more,df_65more$kidney,model21_65more,dir="back",cen=0.83,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.01694467      0.01501144      0.01876902
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5%  1.694467        1.501144        1.876902 

# EDF PER CLIMATE ZONE- ARID ---------------------------------------------------

BEC_L1AD_08162023 <- read.csv("C:/Users/karla.rangel/Downloads/BEC_L1AD_08162023.csv")
View(BEC_L1AD_08162023)

BEC_L1AD_08162023 <- BEC_L1AD_08162023 %>%
  mutate(clima_rec = case_when(
    BECCZL1AD %in% c("1", "2", "3", "4") ~ "Tropical",
    BECCZL1AD %in% c("5", "6", "7", "8") ~ "Arid",
    BECCZL1AD %in% c("9", "10", "11", "12", "13", "14", "15", "16", "17") ~ "Temperate",
    BECCZL1AD %in% c("18", "19", "20", "21", "22", "23", "24", "25", "26", "27", "28", "29") ~ "Continental",
    BECCZL1AD %in% c("30", "31") ~ "Polar",
    TRUE ~ "Otros"  # Para valores fuera de las categorías
  ))

table(BEC_L1AD_08162023$clima_rec)

BEC_L1AD_08162023 <- dplyr::rename(BEC_L1AD_08162023, salid1 = SALID1)

climate_zone <- BEC_L1AD_08162023 %>%
  select(salid1, clima_rec)

table(climate_zone$clima_rec)
datos_df_corr3 <- datos_df_corr2 %>%
  left_join(climate_zone, by = "salid1")

any(is.na(datos_df_corr3$clima_rec))
sum(is.na(datos_df_corr3$clima_rec))
table(datos_df_corr3$clima_rec)

#analysis
setDT(datos_df_corr3) 
head(datos_df_corr3, 14)
datos_df_corr3 <- datos_df_corr3 |> 
  mutate(t_percent = tmp_pw_percentile/100)

df9 <- datos_df_corr3 |> 
  select(date, salid1, kidney_d, dow, year_month, t_percent, doy, 
         year_month_dow, clima_rec) |> 
  dplyr::summarize(
    across(kidney_d, sum),
    across(t_percent, first), 
    .by = c(date, salid1, clima_rec)  
  ) |> 
  mutate(
    strata = paste(salid1, clima_rec, year(date), month(date), wday(date), sep = ":") |> factor(),
    Arid      = ifelse(clima_rec == "Arid", 1, 0),    
    Polar     = ifelse(clima_rec == "Polar", 1, 0),
    Temperate = ifelse(clima_rec == "Temperate", 1, 0),
    Tropical  = ifelse(clima_rec == "Tropical", 1, 0)
  )

df9<-df9[df9$clima_rec !="Polar",]

setDT(df9) 
df9 <-df9 |>
  mutate(year_month=format(as.Date(date),"%Y-%m"),
         doy=yday(date),
         dow=wday(date),
         year_month_dow=paste(year_month,"-",dow))

df9[, strata:=factor(paste(salid1, clima_rec, year_month, dow, sep=":"))] #creating 'strata' variable, making salid1 also part of stratification
head(df9, 14)

setDT(df9)
df_arid <- df9[clima_rec == "Arid"]

cb21_arid <- crossbasis(df_arid$t_percent,
                        lag = n_lag,
                        argvar = list(fun = "ns", knots = pred_knots),
                        arglag = list(fun = "ns", knots = lag_knots),
                        group = paste(df_arid$salid1, df_arid$country, sep = ":") |> as_factor())


# As before, we fit our model. This time we are incorporating data from all cities.
df_arid[,  keep:=sum(kidney_d)>0, by=strata] 
model21_arid <- gnm(kidney_d ~ cb21_arid, 
                    family = quasipoisson(),
                    eliminate = strata,
                    data = df_arid)
summary(model21_arid)


red21_arid <- crossreduce(cb21_arid, model21_arid, at = seq(0, 1, by = .01), cen = 0.5)
red21_arid <- crossreduce(cb21_arid, model21_arid, at = seq(0, 1, by = .01), cen = get_cen(red21_arid))

get_cen(red21_arid)
###MMTP=0.83


# global forward attributable fraction
attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.83)
[1]  0.09977574  ***
  
  set.seed(1234)
afsim <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.06326043 0.12996711 
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
#   6.326043 12.996711    


# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,range=c(0.81,1.00))
[1]  0.01743284
sim_afsimheat <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,range=c(0.81,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5%  0.01743284  0.01213857  0.02230841
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5% 1.743284    1.213857    2.230841

af_extrheat <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,range=c(0.95,1.00))
[1]  0.01168661
afsim_extrheat <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5%  0.01168661     0.008221077      0.01492555
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 1.168661       0.8221077        1.492555 

afsimcold <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,range=c(0.00,0.81))
[1] 0.07985036
af_simcold <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,range=c(0.00,0.81) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.07985036  0.04600762   0.1131256  
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 7.985036   4.600762   11.31256  

af_extrcold <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,range=c(0.00,0.05))
[1]  0.01985672
afsim_extrcold <- attrdl(df_arid$t_percent,cb21_arid,df_arid$kidney_d,model21_arid,dir="back",cen=0.81,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.01985672      0.01585309      0.02345743 
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 1.985672        1.585309        2.345743 

# EDF PER CLIMATE ZONE- TEMPERATE ---------------------------------------------------
setDT(df9)
df_temp <- df9[clima_rec == "Temperate"]

cb21_temp <- crossbasis(df_temp$t_percent,
                        lag = n_lag,
                        argvar = list(fun = "ns", knots = pred_knots),
                        arglag = list(fun = "ns", knots = lag_knots),
                        group = paste(df_temp$salid1, df_temp$country, sep = ":") |> as_factor())


# As before, we fit our model. This time we are incorporating data from all cities.
df_temp[,  keep:=sum(kidney_d)>0, by=strata] 
model21_temp <- gnm(kidney_d ~ cb21_temp, 
                    family = quasipoisson(),
                    eliminate = strata,
                    data = df_temp)
summary(model21_temp)


red21_temp <- crossreduce(cb21_temp, model21_temp, at = seq(0, 1, by = .01), cen = 0.5)
red21_temp <- crossreduce(cb21_temp, model21_temp, at = seq(0, 1, by = .01), cen = get_cen(red21_temp))

get_cen(red21_temp)
###MMTP=0.82


# global backard attributable fraction
attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82)
[1]   0.07024746  ***
  
  set.seed(1234)
afsim <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.05008657 0.08981940
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
#   5.008657 8.98194

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,range=c(0.82,1.00))
[1]  0.01044612
sim_afsimheat <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,range=c(0.82,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5%  0.01044612 0.007040715  0.01371067 
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5%  1.044612   0.7040715    1.371067 

af_extrheat <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,range=c(0.95,1.00))
[1] 0.00654241
afsim_extrheat <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.00654241     0.004465508     0.008452285
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.654241       0.4465508       0.8452285 

afsimcold <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,range=c(0.00,0.82))
[1] 0.05998289
af_simcold <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,range=c(0.00,0.82) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.05998289  0.04096555   0.0790363
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 5.998289    4.096555     7.90363  

af_extrcold <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,range=c(0.00,0.05))
[1] 0.0141916
afsim_extrcold <- attrdl(df_temp$t_percent,cb21_temp,df_temp$kidney_d,model21_temp,dir="back",cen=0.82,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.0141916      0.01210878      0.01632557
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5%  1.41916        1.210878        1.632557 



# EDF PER CLIMATE ZONE- TROPICAL ---------------------------------------------------
setDT(df9)
df_trop <- df9[clima_rec == "Tropical"]

cb21_trop <- crossbasis(df_trop$t_percent,
                        lag = n_lag,
                        argvar = list(fun = "ns", knots = pred_knots),
                        arglag = list(fun = "ns", knots = lag_knots),
                        group = paste(df_trop$salid1, df_trop$country, sep = ":") |> as_factor())


# As before, we fit our model. This time we are incorporating data from all cities.
df_trop[,  keep:=sum(kidney_d)>0, by=strata] 
model21_trop <- gnm(kidney_d ~ cb21_trop, 
                    family = quasipoisson(),
                    eliminate = strata,
                    data = df_trop)
summary(model21_trop)


red21_trop <- crossreduce(cb21_trop, model21_trop, at = seq(0, 1, by = .01), cen = 0.5)
red21_trop <- crossreduce(cb21_trop, model21_trop, at = seq(0, 1, by = .01), cen = get_cen(red21_trop))

get_cen(red21_trop)
###MMTP=0.31


# global backard attributable fraction
attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.31)
[1]  0.03984721  ***
  
  set.seed(1234)
afsim <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.01030953 0.05105043  
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
#   1.030953   5.105043

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,range=c(0.84,1.00))
[1] 0.01635154
sim_afsimheat <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,range=c(0.84,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5%  0.01635154  0.01277422  0.01953201 
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5%  1.635154    1.277422    1.953201 

af_extrheat <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,range=c(0.95,1.00))
[1]  0.0105004
afsim_extrheat <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.0105004     0.008370179      0.01270615 
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 1.05004       0.8370179        1.270615 

afsimcold <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,range=c(0.00,0.84))
[1]0.0141989
af_simcold <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,range=c(0.00,0.84) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.0141989 -0.00687057  0.03262697 
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 1.41989   -0.687057    3.262697 

af_extrcold <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,range=c(0.00,0.05))
[1] 0.005214357
afsim_extrcold <- attrdl(df_trop$t_percent,cb21_trop,df_trop$kidney_d,model21_trop,dir="back",cen=0.84,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.005214357      0.00305493     0.007356736  
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.5214357        0.305493       0.7356736  



# Figure 1 ----------------------------------------------------------------
L1coords <- read.csv("C:/Users/karla.rangel/Downloads/L1coords.csv")
View(L1coords)
L1coords <- dplyr::rename(L1coords, salid1 = SALID1)
cities_map <- inner_join(L1coords, salid1[, .(salid1)], by = "salid1")
cities_map2 <- inner_join(cities_map, climate_zone[, .(salid1, clima_rec)], by = "salid1")

# Install if necessary
install.packages(c("ggplot2", "sf", "rnaturalearth", "rnaturalearthdata"))
install.packages("ggspatial")
# Load the packages
library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggspatial)

# Load the world map
world <- ne_countries(scale = "medium", returnclass = "sf")

ggplot(data = world) +
  geom_sf(fill = "lightgrey") +
  geom_point(data = cities_map, aes(x = BEC_CityCenterLong, y = BEC_CityCenterLat), color = "#0072B2", size = 1.5) +
  coord_sf(
    xlim = c(-120, -30),
    ylim = c(-60, 33),
    expand = FALSE
  ) +
  annotation_scale(
    location = "bl",     # esquina inferior izquierda
    width_hint = 0.3,    # tamaño relativo
    bar_cols = c("black", "white"),
    text_cex = 0.8,
    line_width = 0.7
  ) +
  annotation_north_arrow(
    location = "tr",
    which_north = "true",
    style = north_arrow_fancy_orienteering) +
  theme_minimal() +
  labs(x = " ", y = " ")


# map with climate zone with figures -------------------------------------------------
geom_point(
  data = cities_map2,
  aes(x = BEC_CityCenterLong, y = BEC_CityCenterLat, shape = ClimateZone),
  color = "#0072B2",
  size = 2
)

scale_shape_manual(values = c(
  "Arid" = 15,        # cuadrado
  "Tropical" = 17,    # triángulo
  "Temperate" = 16    # círculo
))

#  temperature +climate zone map ---------------------------------------------------------

ggplot(data = world) +
  geom_sf(fill = "grey90", color = "white") +
  geom_point(
    data = cities_map_temp,
    aes(
      x = BEC_CityCenterLong,
      y = BEC_CityCenterLat,
      shape = clima_rec,
      fill = tmean_overall
    ),
    size = 2,
    color = "black",  # borde
    stroke = 0.2
  ) +
  scale_shape_manual(
    name = "Climate Zone",
    values = c(
      "Arid" = 21,        # círculo
      "Temperate" = 22,   # cuadrado
      "Tropical" = 24     # triángulo
    )
  ) +
  scale_fill_viridis_c(
    name = "Temp. (°C)",
    option = "plasma",
    direction = -1
  ) +
  coord_sf(
    xlim = c(-120, -30),
    ylim = c(-55, 35),
    expand = FALSE
  ) +
  annotation_scale(location = "bl", width_hint = 0.3,
                   bar_cols = c("black", "white"),
                   text_cex = 0.8, line_width = 0.7) +
  annotation_north_arrow(location = "tr", which_north = "true",
                         style = north_arrow_fancy_orienteering) +
  theme_minimal() +
  labs(x = "Longitude", y = "Latitude")
