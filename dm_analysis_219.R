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
  select(all_date, diabetes, l1a_dtemp_pw, thisage, country, salid1, deaths, l1a_dtemp_x, tmp_pw_percentile, tmp_x_percentile, year_month, doy, dow, year_month_dow) %>% 
  mutate(all_date = as.Date(all_date)) %>%
  filter(thisage %in% c("20-34", "35-49", "50-64", "65+")) %>% 
  dplyr::rename(date = all_date) %>% 
  select(-thisage) 

setDT(datos_df_corr) 

gc()

#summarize deaths per day
datos_df_corr2 <- datos_df_corr[, 
                                .(diabetes_d = sum(diabetes, na.rm = TRUE), 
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
  deaths = sum(diabetes_d, na.rm = TRUE),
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
df3[,  keep:=sum(diabetes_d)>0, by=strata] 
model21 <- gnm(diabetes_d ~ cb21, 
               family = quasipoisson(),
               eliminate = strata,
               data = df3)
summary(model21)

# Cumulative curve in 1D space (temperature)
perc_graph <- c(0.01, 0.25, 0.50, 0.75, 0.99)


red21 <- crossreduce(cb21, model21, at = seq(0, 1, by = .01), cen = 0.5)
red21 <- crossreduce(cb21, model21, at = seq(0, 1, by = .01), cen = get_cen(red21))

get_cen(red21)
###MMTP=0.83

#Mortality-temperature curve
plot(red21,
     xlab = "Temperature percentile",
     ylab = "RR",
     xaxt = "n",
     type = "n",
     cex.lab = 1.5,
     cex.axis = 1.5
)

mtext("MMTp: 0.83", side = 3, line = 0.5, cex = 1)

split_point <- which.min(abs(red21$predvar - 0.83))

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
rr_est21_c <- round(rr_est21_c,3)
rr_est21_c

write.csv(rr_est21_c,"C:/Users/karla.rangel/Documents/tesis_karla/rr_lag21_dmFINAL_.csv")

# ###AGE GROUPS -------------------------------------------------------
setDT(datos_df) 
datos_df <- dplyr::rename(datos_df, date = allDate)
datos_df <- datos_df |> 
  mutate(t_percent = tmp_pw_percentile/100)
head(datos_df, 14)

#database
df4 <- datos_df |> select(date,thisage,salid1,diabetes,dow,year_month,t_percent, doy, dow,year_month_dow)|> 
  filter(thisage %in% c("20-34", "35-49", "50-64", "65+")) |> 
  mutate(thisage = thisage |> 
           fct_collapse(`<65` = c("20-34", "35-49", "50-64"),
                        `65+` = c("65+"))) |> 
  dplyr::summarize(across(c(diabetes), sum),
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
df4[,  keep:=sum(diabetes)>0, by=strata] 
model2a <- gnm(diabetes ~ cb21a,
               family = quasipoisson(),
               eliminate = strata, 
               data = df4)

# We define a interaction cross-basis for the young and older 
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
#0.82

# Plot showing the exposure-response curves overlaid for all groups.
plot_col <- RColorBrewer::brewer.pal(8, "Dark2")
colores <- brewer.pal(3, "Set1")

plot(red_age1,
     xlab = "Temperature percentiles",
     ylab = "RR",
     xaxt = "n",
     col = colores[1],
     ci.arg = list(col = alpha(colores[1], 0.2)),
     cex.lab = 1.5,    # tamaño etiquetas de ejes
     cex.axis = 1.5    # tamaño valores de ejes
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
       cex = 1.1,            # tamaño de texto de la leyenda
       x.intersp = 1.1,
       y.intersp = 0.9,
       adj = 0,
       text.width = 0.06,
       bg = "white")


##EXPORT RR
rr_est_u65 <- data.frame(temp_perc=red_age1$predvar,rr=red_age1$RRfit,lim_inf=red_age1$RRlow,lim_sup=red_age1$RRhigh)
rr_est_u65 <- round(rr_est_u65,2)
rr_est_u65
write.csv(rr_est_u65,"C:/Users/karla.rangel/Documents/tesis_karla/rr_u65_dmFINAL.csv")

rr_est_65more <- data.frame(temp_perc=red_age2$predvar,rr=red_age2$RRfit,lim_inf=red_age2$RRlow,lim_sup=red_age2$RRhigh)
rr_est_65more <- round(rr_est_65more,2)
rr_est_65more
write.csv(rr_est_65more,"C:/Users/karla.rangel/Documents/tesis_karla/rr_65more_dmFINAL.csv")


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
  select(date, salid1, diabetes_d, dow, year_month, t_percent, doy, 
         year_month_dow, clima_rec) |> 
  dplyr::summarize(
    across(diabetes_d, sum),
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
df9[,  keep:=sum(diabetes_d)>0, by=strata] 
model_climate <- gnm(diabetes_d ~ cb21_cz,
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
#0.81

get_cen(red_climate2)
#0.84

get_cen(red_climate3)
#0.84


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


legend("topright",
       lty = 1,
       lwd = 2.5,
       inset = c(0.11, 0.05),
       x.intersp = 1.1,
       y.intersp = 0.9,
       adj = 0,
       text.width = 0.06,
       bg = "white")


##EXPORTAR
rr_est_arid <- data.frame(temp_perc=red_climate1$predvar,rr=red_climate1$RRfit,lim_inf=red_climate1$RRlow,lim_sup=red_climate1$RRhigh)
rr_est_arid <- round(rr_est_arid,2)
rr_est_arid
write.csv(rr_est_arid,"C:/Users/karla.rangel/Documents/tesis_karla/rr_est_arid_dmFINAL_julio.csv")

rr_est_temp <- data.frame(temp_perc=red_climate2$predvar,rr=red_climate2$RRfit,lim_inf=red_climate2$RRlow,lim_sup=red_climate2$RRhigh)
rr_est_temp <- round(rr_est_temp,2)
rr_est_temp
write.csv(rr_est_temp,"C:/Users/karla.rangel/Documents/tesis_karla/rr_est_templado_dmFINAL_julio.csv")

rr_est_trop <- data.frame(temp_perc=red_climate3$predvar,rr=red_climate3$RRfit,lim_inf=red_climate3$RRlow,lim_sup=red_climate3$RRhigh)
rr_est_trop <- round(rr_est_trop,2)
rr_est_trop
write.csv(rr_est_trop,"C:/Users/karla.rangel/Documents/tesis_karla/rr_est_tropical_dmFINAL_julio.csv")

# EXCESS DEATH FRACTION ---------------------------------------------------
attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83)
[1] 0.08748043

set.seed(1234)
afsim <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,dir="back",cen=0.83,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.07738525 0.09773373 
#   7.738525   9.773373

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83,range=c(0.83,1.00))
[1] 0.004807936
sim_afsimheat <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83,range=c(0.83,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.004807936 0.003255365 0.006239731 
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.4807936  0.3255365  0.6239731

af_extrheat <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83,range=c(0.95,1.00))
[1] 0.003077653
afsim_extrheat <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.003077653      0.00217492     0.003951553
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5%  0.3077653   0.217492        0.3951553

afsimcold <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83,range=c(0.00,0.83))
[1] 0.08275214
af_simcold <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83,range=c(0.00,0.83) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.08275214   0.0739337  0.09200352
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 8.275214  7.39337    9.200352


af_extrcold <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83,range=c(0.00,0.05))
[1] 0.01918491
afsim_extrcold <- attrdl(df3$t_percent,cb21,df3$diabetes_d,model21,cen=0.83,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.01918491      0.01812959      0.02018929
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 1.918491      1.812959        2.018929


# EDF POR GRUPO DE EDAD <65 ---------------------------------------------------
df4 <- datos_df |> select(date,thisage,salid1,diabetes,dow,year_month,t_percent, doy, dow,year_month_dow)|> 
  filter(thisage %in% c("20-34", "35-49", "50-64", "65+")) |> 
  mutate(thisage = thisage |> 
           fct_collapse(`<65` = c("20-34", "35-49", "50-64"),
                        `65+` = c("65+"))) |> 
  dplyr::summarize(across(c(diabetes), sum),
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
df_u65[,  keep:=sum(diabetes)>0, by=strata] 
model21_u65 <- gnm(diabetes ~ cb21_u65, 
                   family = quasipoisson(),
                   eliminate = strata,
                   data = df_u65)
summary(model21_u65)


red21_u65 <- crossreduce(cb21_u65, model21_u65, at = seq(0, 1, by = .01), cen = medianTpc)
red21_u65 <- crossreduce(cb21_u65, model21_u65, at = seq(0, 1, by = .01), cen = get_cen(red21_u65))

get_cen(red21_u65)

# global backard attributable fraction
attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86)
#0.09855038
#9.855038

set.seed(1234)
afsim <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.08512447 0.11173422 
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
# 8.512447 11.173422


# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,range=c(0.86,1.00))
sim_afsimheat <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,range=c(0.86,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.2099458  0.03657855   0.3897345


af_extrheat <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,range=c(0.95,1.00))
afsim_extrheat <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#   af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.001451855    0.0002845659     0.002688519
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5%   0.1451855      0.02845659       0.2688519


afsimcold <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,range=c(0.00,0.86))
af_simcold <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,range=c(0.00,0.86) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#      afsimcold af.low.cold af.upp.cold
#2.5% 0.09648312   0.0834779   0.1080334
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5%  9.648312     8.34779    10.80334


af_extrcold <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,range=c(0.00,0.05))
afsim_extrcold <- attrdl(df_u65$t_percent,cb21_u65,df_u65$diabetes,model21_u65,dir="back",cen=0.86,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#af_extrcold af.low.extrcold af.upp.extrcold
#2.5%  0.02078867      0.01938722       0.0221809
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#af_extrcold af.low.extrcold af.upp.extrcold
#2.5%    2.078867        1.938722         2.21809


# EDF POR GRUPO DE EDAD >=65 ---------------------------------------------------
setDT(df4)
df_65more <- df4[thisage == "65+"]

cb21_65more <- crossbasis(df_65more$t_percent,
                          lag = n_lag,
                          argvar = list(fun = "ns", knots = pred_knots),
                          arglag = list(fun = "ns", knots = lag_knots),
                          group = df_65more$salid1)


# As before, we fit our model. This time we are incorporating data from all cities.
df_65more[,  keep:=sum(diabetes)>0, by=strata] 
model21_65more <- gnm(diabetes ~ cb21_65more, 
                      family = quasipoisson(),
                      eliminate = strata,
                      data = df_65more)
summary(model21_65more)

red21_65more <- crossreduce(cb21_65more, model21_65more, at = seq(0, 1, by = .01), cen = 0.5)
red21_65more <- crossreduce(cb21_65more, model21_65more, at = seq(0, 1, by = .01), cen = get_cen(red21_65more))

get_cen(red21_65more)


# global backward attributable fraction
attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82)
[1]  0.08032281
  
set.seed(1234)
afsim <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.07160104 0.09265359   
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
#   7.160104 9.265359  


# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,range=c(0.82,1.00))
[1] 0.006413713
sim_afsimheat <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,range=c(0.82,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.006413713 0.004646331 0.008144701
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.6413713   0.4646331   0.8144701


af_extrheat <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,range=c(0.95,1.00))
[1] 0.004011207
afsim_extrheat <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.004011207      0.00286672     0.005162388
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.4011207        0.286672       0.5162388 


afsimcold <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,range=c(0.00,0.82))
[1]0.07613188
af_simcold <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,range=c(0.00,0.82) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.07613188  0.06597979  0.08558244
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 7.613188    6.597979    8.558244 

af_extrcold <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,range=c(0.00,0.05))
[1] 0.01838771
afsim_extrcold <- attrdl(df_65more$t_percent,cb21_65more,df_65more$diabetes,model21_65more,dir="back",cen=0.82,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.01838771      0.01714172      0.01962942 
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 1.838771        1.714172        1.962942 

# EDF POR ZONA CLIMATICA- ARID ---------------------------------------------------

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

#analisis
setDT(datos_df_corr3) 
head(datos_df_corr3, 14)
datos_df_corr3 <- datos_df_corr3 |> 
  mutate(t_percent = tmp_pw_percentile/100)

df9 <- datos_df_corr3 |> 
  select(date, salid1, diabetes_d, dow, year_month, t_percent, doy, 
         year_month_dow, clima_rec) |> 
  dplyr::summarize(
    across(diabetes_d, sum),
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
df_arid[,  keep:=sum(diabetes_d)>0, by=strata] 
model21_arid <- gnm(diabetes_d ~ cb21_arid, 
                    family = quasipoisson(),
                    eliminate = strata,
                    data = df_arid)
summary(model21_arid)


red21_arid <- crossreduce(cb21_arid, model21_arid, at = seq(0, 1, by = .01), cen = 0.5)
red21_arid <- crossreduce(cb21_arid, model21_arid, at = seq(0, 1, by = .01), cen = get_cen(red21_arid))

get_cen(red21_arid)

# global forward attributable fraction
attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81)
[1]  0.1246209
[1]  12.46209

set.seed(1234)
afsim <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.1030218 0.1450690  
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
#   10.30218 14.50690  

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,range=c(0.81,1.00))
[1]  0.005588651
sim_afsimheat <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,range=c(0.81,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.005588651 0.001957689 0.008911791
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5% 0.5588651   0.1957689   0.8911791

af_extrheat <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,range=c(0.95,1.00))
[1] 0.003354175
afsim_extrheat <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.003354175     0.001137761     0.005275167
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.3354175       0.1137761       0.5275167


afsimcold <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,range=c(0.00,0.81))
[1] 0.1190804
af_simcold <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,range=c(0.00,0.81) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.1190804  0.09854917   0.1383929  
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 11.90804    9.854917    13.83929  


af_extrcold <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,range=c(0.00,0.05))
[1] 0.02930494
afsim_extrcold <- attrdl(df_arid$t_percent,cb21_arid,df_arid$diabetes_d,model21_arid,dir="back",cen=0.81,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.02930494      0.02680087      0.03166657 
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 2.930494        2.680087        3.166657


# EDF POR ZONA CLIMATICA- TEMPERATE ---------------------------------------------------
setDT(df9)
df_temp <- df9[clima_rec == "Temperate"]

cb21_temp <- crossbasis(df_temp$t_percent,
                        lag = n_lag,
                        argvar = list(fun = "ns", knots = pred_knots),
                        arglag = list(fun = "ns", knots = lag_knots),
                        group = paste(df_temp$salid1, df_temp$country, sep = ":") |> as_factor())


# As before, we fit our model. This time we are incorporating data from all cities.
df_temp[,  keep:=sum(diabetes_d)>0, by=strata] 
model21_temp <- gnm(diabetes_d ~ cb21_temp, 
                    family = quasipoisson(),
                    eliminate = strata,
                    data = df_temp)
summary(model21_temp)


red21_temp <- crossreduce(cb21_temp, model21_temp, at = seq(0, 1, by = .01), cen = 0.5)
red21_temp <- crossreduce(cb21_temp, model21_temp, at = seq(0, 1, by = .01), cen = get_cen(red21_temp))

get_cen(red21_temp)

# global backard attributable fraction
attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84)
[1]   0.1023761  ***
  10.23761

set.seed(1234)
afsim <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.08804338 0.11623165
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
#   8.804338  11.62317

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,range=c(0.84,1.00))
[1] 0.002956839
sim_afsimheat <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,range=c(0.84,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5%  0.002956839 0.0008173324 0.005007949 
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5%  0.2956839  0.08173324   0.5007949 


af_extrheat <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,range=c(0.95,1.00))
[1] 0.001932053
afsim_extrheat <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.001932053    0.0005910733     0.003219303
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.1932053      0.05910733       0.3219303 


afsimcold <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,range=c(0.00,0.84))
[1]0.09948787
af_simcold <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,range=c(0.00,0.84) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.09948787  0.08620141   0.1119997
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 9.948787    8.620141    11.19997


af_extrcold <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,range=c(0.00,0.05))
[1] 0.02170128
afsim_extrcold <- attrdl(df_temp$t_percent,cb21_temp,df_temp$diabetes_d,model21_temp,dir="back",cen=0.84,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.02170128      0.02016407      0.02333823
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 2.170128        2.016407        2.333823


# EDF POR ZONA CLIMATICA- TROPICAL ---------------------------------------------------
setDT(df9)
df_trop <- df9[clima_rec == "Tropical"]

cb21_trop <- crossbasis(df_trop$t_percent,
                        lag = n_lag,
                        argvar = list(fun = "ns", knots = pred_knots),
                        arglag = list(fun = "ns", knots = lag_knots),
                        group = paste(df_trop$salid1, df_trop$country, sep = ":") |> as_factor())


# As before, we fit our model. This time we are incorporating data from all cities.
df_trop[,  keep:=sum(diabetes_d)>0, by=strata] 
model21_trop <- gnm(diabetes_d ~ cb21_trop, 
                    family = quasipoisson(),
                    eliminate = strata,
                    data = df_trop)
summary(model21_trop)


red21_trop <- crossreduce(cb21_trop, model21_trop, at = seq(0, 1, by = .01), cen = 0.5)
red21_trop <- crossreduce(cb21_trop, model21_trop, at = seq(0, 1, by = .01), cen = get_cen(red21_trop))

get_cen(red21_trop)

# global backard attributable fraction
attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84)
[1]  0.05335997
    5.3359977   
  
set.seed(1234)
afsim <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,
                sim=TRUE,nsim=1000)
quantile(afsim,c(2.5,97.5)/100)
#   2.5%      97.5% 
#   0.03578794 0.07116237    
quantile(afsim,c(2.5,97.5)/100)*100
#   2.5%      97.5% 
#   3.578794  7.116237

# attributable fraction component due to heat and cold
afsimheat <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,range=c(0.84,1.00))
[1] 0.006834054
sim_afsimheat <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,range=c(0.84,1.00),sim=TRUE,nsim=1000)
an.low.heat <- quantile(sim_afsimheat, c(2.5)/100)
an.upp.heat <- quantile(sim_afsimheat, c(97.5)/100)
cbind(afsimheat, an.low.heat, an.upp.heat)
#     afsimheat an.low.heat an.upp.heat
#2.5%  0.006834054 0.004411159 0.009527927 
cbind(afsimheat, an.low.heat, an.upp.heat)*100
#     afsimheat an.low.heat an.upp.heat
#2.5%  0.6834054   0.4411159   0.9527927 

af_extrheat <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,range=c(0.95,1.00))
[1]  0.004496246
afsim_extrheat <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,range=c(0.95,1.00) ,sim=TRUE,nsim=1000)
an.low.extrheat <- quantile(afsim_extrheat, c(2.5)/100)
an.upp.extrheat <- quantile(afsim_extrheat, c(97.5)/100)
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.004496246     0.002809578     0.006304689 
cbind(af_extrheat, an.low.extrheat, an.upp.extrheat)*100
#     af_extrheat an.low.extrheat an.upp.extrheat
#2.5% 0.4496246       0.2809578       0.6304689 

afsimcold <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,range=c(0.00,0.84))
[1]0.04662797
af_simcold <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,range=c(0.00,0.84) ,sim=TRUE,nsim=1000)
af.low.cold <- quantile(af_simcold, c(2.5)/100)
af.upp.cold <- quantile(af_simcold, c(97.5)/100)
cbind(afsimcold, af.low.cold, af.upp.cold)
#     afsimcold af.low.cold af.upp.cold
#2.5% 0.04662797  0.03084789  0.06163958 
cbind(afsimcold, af.low.cold, af.upp.cold)*100
#     afsimcold af.low.cold af.upp.cold
#2.5% 4.662797    3.084789    6.163958  

af_extrcold <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,range=c(0.00,0.05))
[1] 0.01061414
afsim_extrcold <- attrdl(df_trop$t_percent,cb21_trop,df_trop$diabetes_d,model21_trop,dir="back",cen=0.84,range=c(0.00,0.05) ,sim=TRUE,nsim=1000)
af.low.extrcold <- quantile(afsim_extrcold, c(2.5)/100)
af.upp.extrcold <- quantile(afsim_extrcold, c(97.5)/100)
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 0.01061414     0.008856769      0.01244855  
cbind(af_extrcold, af.low.extrcold, af.upp.extrcold)*100
#     af_extrcold af.low.extrcold af.upp.extrcold
#2.5% 1.061414       0.8856769        1.244855 










