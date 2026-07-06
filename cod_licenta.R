setwd("C:/Users/mosne/OneDrive/Desktop/licenta")

library(readxl)
merged_prices <-read.csv("C:/Users/mosne/OneDrive/Desktop/licenta/merged_prices.csv", header=TRUE,stringsAsFactors = FALSE)
merged_prices$Date <- as.Date(merged_prices$Date, format = "%Y-%m-%d")
library(xts)
preturi <- xts(merged_prices[, -1], order.by = merged_prices$Date)
head(preturi)
# View(preturi)
nrow(preturi)

library(ggplot2)
library(reshape2)
library(zoo)


#############################################################################
# Extragem firmele si indicele 
preturi_firme <- preturi[, c("Philips", "Resmed")]
preturi_indici<- preturi[,4]
summary(preturi_firme)
summary(preturi_indici)


# Convertim în data.frame pentru ggplot     -FIRME
preturi_firme_df <- data.frame(Date = index(preturi_firme), coredata(preturi_firme))
preturi_firme_long <- melt(preturi_firme_df, id.vars = "Date", 
                           variable.name = "Company", value.name = "Price")

# Graficul evoluției brute în timp
graf_brut<-ggplot(preturi_firme_long, aes(x = Date, y = Price, color = Company)) +
  geom_line(size = 1) +
  labs(title = "Evoluția brută a prețurilor firmelor",
       x = "Data", y = "Preț de închidere (USD)") +
  theme_minimal() +
  theme(legend.position = "right")

# Convertim în data.frame pentru ggplot   - INDICI
preturi_indici_df <- data.frame(Date = index(preturi_indici), coredata(preturi_indici))

# Transformăm în format lung pentru ggplot
preturi_indici_long <- melt(preturi_indici_df, id.vars = "Date", 
                            variable.name = "Index", value.name = "Price")

# Graficul evoluției brute a indicilor
graf_brut_indici <- ggplot(preturi_indici_long, aes(x = Date, y = Price, color = Index)) +
  geom_line(size = 1) +
  labs(title = "Evoluția brută a indicelui bursier",
       x = "Data", y = "Valoare index (puncte)") +
  theme_minimal() +
  theme(legend.position = "right")

# Afișare
graf_brut
graf_brut_indici
#############################################################################



#############################################################################
# Logaritmăm separat firmele și indicii
log_preturi_firme <- log(preturi_firme)
log_preturi_indici <- log(preturi_indici)
# Combinați seriile într-un singur xts
log_preturi_combinate <- merge(log_preturi_firme, log_preturi_indici)
log_preturi_df <- data.frame(Date = index(log_preturi_combinate), coredata(log_preturi_combinate))
# View(log_preturi_df)

# install.packages("urca")  # dacă nu este deja instalat
library(urca)
library(tseries)
#   ADF
# print(adf.test(na.omit(preturi_firme$Teladoc), alternative = "stationary")) #p-val >0,05 NESTAT
# print(adf.test(na.omit(preturi_firme$Resmed), alternative = "stationary")) #p-val >0,05 NESTAT
# print(adf.test(na.omit(preturi_indici$NASDAQ.100), alternative = "stationary")) #p-val >0,05 NESTAT

print(adf.test(na.omit(log_preturi_df$Philips), alternative = "stationary")) #p-val >0,05 NESTAT
print(adf.test(na.omit(log_preturi_df$Resmed), alternative = "stationary")) #p-val >0,05 NESTAT
print(adf.test(na.omit(log_preturi_df$NASDAQ.100), alternative = "stationary")) #p-val >0,05 NESTAT

#   KPSS 
# print(summary(ur.kpss(na.omit(preturi_firme$Teladoc)))) #test-statistic > praguri NESTAT
# print(summary(ur.kpss(na.omit(preturi_firme$Resmed)))) #test-statistic > praguri NESTAT
# print(summary(ur.kpss(na.omit(preturi_indici$NASDAQ.100)))) #test-statistic > praguri NESTAT


print(summary(ur.kpss(na.omit(log_preturi_df$Philips)))) #test-statistic > praguri NESTAT
print(summary(ur.kpss(na.omit(log_preturi_df$Resmed)))) #test-statistic > praguri NESTAT
print(summary(ur.kpss(na.omit(log_preturi_df$NASDAQ.100)))) #test-statistic > praguri NESTAT

#NESTATIONARE IN NIVEL, DECI CANDIDATE LA i(1)
# Refacem obiectul xts corect din log_preturi_df
log_preturi_xts <- xts(log_preturi_df[, -1], order.by = log_preturi_df$Date)

# Acum aplicăm diferențierea
diff_log_prices <- diff(log_preturi_xts)
head(diff_log_prices)
#acum aplicam iar testele de 
# stationaritate pe datele diferentiate!
print(adf.test(na.omit(diff_log_prices$Philips), alternative = "stationary")) #p-val < 0,05 STAT
print(adf.test(na.omit(diff_log_prices$Resmed), alternative = "stationary")) #p-val < 0,05 STAT
print(adf.test(na.omit(diff_log_prices$NASDAQ.100), alternative = "stationary")) #p-val < 0,05 STAT
print(summary(ur.kpss(na.omit(diff_log_prices$Philips)))) #test-statistic < 2 praguri posibil STAT
print(summary(ur.kpss(na.omit(diff_log_prices$Resmed)))) #test-statistic < praguri STAT
print(summary(ur.kpss(na.omit(diff_log_prices$NASDAQ.100)))) #test-statistic < praguri STAT
#acum sunt stationare toate, deci seriile mele sunt I(1) -  nestationare în nivel, dar staționare în prima diferență
#  serii I(1)

#aplicam testul de cointegrare Johansen 

# Extragem datele logaritmate (fără data) pentru test
johansen_data <- na.omit(coredata(log_preturi_xts))  # folosește seriile în nivel (log), NU cele diferențiate

# Aplicăm testul Johansen cu intercept (const) și lag=2 (poate fi ajustat)
johansen_test <- ca.jo(johansen_data, type = "trace", ecdet = "const", K = 2)

# Rezumatul testului
summary(johansen_test)    #nu exista cointegrare -> facem var pe seriile diferentiate
#############################################################################





#############################################################################
                #VAR pe seriile diferențiate
# Eliminăm primele NA
diff_log_prices <- na.omit(diff_log_prices)
library(vars)

# install.packages("seastests")
library(zoo)
library(seastests)
                    ts_data_philips <- ts(coredata(diff_log_prices$Philips), frequency = 52)
                    isSeasonal(ts_data_philips)          #false->nu exista sezonalitate
                    qs_result_philips <- qs(ts_data_philips)
                    summary(qs_result_philips)          #p val > 0,05->nu exista sezonalitate
                    ts_data_resmed <- ts(coredata(diff_log_prices$Resmed), frequency = 52)
                    isSeasonal(ts_data_resmed)          #false->nu exista sezonalitate
                    qs_result_resmed<- qs(ts_data_resmed)
                    summary(qs_result_resmed)          #p val > 0,05->nu exista sezonalitate
                    ts_data_nasdaq <- ts(coredata(diff_log_prices$NASDAQ.100), frequency = 52)
                    isSeasonal(ts_data_nasdaq)          #false->nu exista sezonalitate
                    qs_result_nasdaq<- qs(ts_data_nasdaq)
                    summary(qs_result_nasdaq)          #p val > 0,05->nu exista sezonalitate


# Definim variabila exogenă (pandemie)
pandemie <- ifelse(index(diff_log_prices) >= as.Date("2020-03-01") &
                     index(diff_log_prices) <= as.Date("2021-06-30"), 1, 0)
# faza de șoc primar și incertitudine maximă.

pandemie_xts <- xts(pandemie, order.by = index(diff_log_prices))

# Eliminăm S&P 500 din datele diferențiate
diff_log_prices_reduced <- diff_log_prices[, !colnames(diff_log_prices) %in% "S.P.500"]

# Redefinim pandemie_xts pentru subsetul de date
pandemie_xts_reduced <- xts(pandemie, order.by = index(diff_log_prices_reduced))


# Lungimea totală
n_total <- nrow(diff_log_prices_reduced)

# Număr observații în training
n_train <- 450

# Seturi de date
train_data <- diff_log_prices_reduced[1:n_train, ]
test_data <- diff_log_prices_reduced[(n_train + 1):n_total, ]
# Variabila exogenă corespunzătoare
train_pandemie <- as.matrix(pandemie_xts_reduced[1:n_train])
test_pandemie <- as.matrix(pandemie_xts_reduced[(n_train + 1):n_total])
colnames(train_pandemie) <- "pandemie"
colnames(test_pandemie) <- "pandemie"

# În etapa de modelare VAR, am testat dacă includerea unei variabile exogene binare — care marchează perioada pandemiei COVID-19 (martie 2020 – iunie 2021) — contribuie semnificativ la explicarea randamentelor logaritmice ale seriilor Philips, Resmed și NASDAQ.100. Deși justificarea teoretică pentru includerea pandemiei era validă (având în vedere potențialul impact sistemic), analiza empirică a indicat contrariul.
# Mai precis, coeficientul asociat variabilei pandemie s-a dovedit a fi nesemnificativ statistic în ecuațiile individuale ale modelului, cu valori ale t-statisticii sub pragul convențional (|t| < 2) și p-value peste 0.05. Acest lucru sugerează că pandemia, așa cum a fost modelată, nu are un efect direct relevant asupra randamentelor condiționate în acest cadru VAR.
# În plus, compararea criteriilor informaționale oferă o dovadă suplimentară. Modelul VAR fără exogenă a înregistrat valori mai scăzute atât pentru AIC (−5339.30 vs. −5336.16), cât și pentru BIC (−5290.02 vs. −5274.56). Aceste rezultate confirmă că modelul fără pandemie este mai parcimonios, având un echilibru mai bun între fidelitatea ajustării și complexitate.
# Prin urmare, în absența unui efect semnificativ al pandemiei și în prezența unor indicatori de performanță superiori, eliminarea acesteia este justificată statistic și metodologic. Modelul fără pandemie este astfel preferat în continuare, întrucât oferă estimări robuste, mai simple și mai predictive în contextul analizat.






lag_select <- VARselect (diff_log_prices_reduced, type = "const")
lag_select$selection
var_without_exo <- VAR(train_data, p = 1, type = "const")
summary(var_without_exo)

#VAR VECHI, CU PANDEMIE CARE NU ERA LA FEL DE BUN
# lag_select_exo_reduced <- VARselect(diff_log_prices_reduced, 
#                                     type = "const", exogen = as.matrix(pandemie_xts_reduced))
# lag_select_exo_reduced$selection
# var_train_lag1 <- VAR(train_data, p = 1, type = "const", exogen = train_pandemie)
# summary (var_train_lag1)
# AIC(var_train_lag1)
                                AIC(var_without_exo)
# BIC(var_train_lag1)
                                BIC(var_without_exo)

serial_test_reduced <- serial.test(var_without_exo, lags.pt = 12, type = "PT.asymptotic")
serial_test_reduced     #p-value > 0.05 -> reziduurile nu sunt autocorelate → modelul e bine specificat. 

arch_test_reduced <- arch.test(var_without_exo, lags.multi = 12, multivariate.only = TRUE)
arch_test_reduced     #heteroscedasticitate → datele au volatilitate neregulată → GARCH e o opțiune bună.
# Reziduurile modelului prezintă heteroscedasticitate, ceea ce afectează validitatea intervalelor de 
# încredere. Totuși, modelul este stabil, fără autocorelare, astfel încât interpretările rămân informative.


normality_test_reduced <- normality.test(var_without_exo, multivariate.only = TRUE)
normality_test_reduced    #nu sunt normale → comun în date financiare → nu e neapărat o problemă gravă.

stability_check_reduced <- stability(var_without_exo, type = "OLS-CUSUM")
plot(stability_check_reduced)     #linia CUSUM stă în limitele benzii roșii → model stabil.
#############################################################################




#############################################################################
                                              #IRF
library(vars)

# număr de perioade înainte
n_ahead <- 10  
# nivelul de încredere
ci_level <- 0.95  
plot_irf <- function(impulse, response) {
  irf_result <- irf(var_without_exo,
                    impulse = impulse,
                    response = response,
                    n.ahead = n_ahead,
                    boot = TRUE,
                    ci = ci_level)
  plot(irf_result, main = paste("IRF:", impulse, "➜", response))
}
plot_irf("NASDAQ.100", "Resmed")
plot_irf("Philips", "Resmed")#ok
plot_irf("Philips", "NASDAQ.100") #ok

#############################################################################



#############################################################################  
                                            # fevd---- decompoziția varianței erorii de prognoză
# Calculează FEVD pe un orizont de 10 perioade
fevd_result <- fevd(var_without_exo, n.ahead = 10)
# FEVD pentru fiecare variabilă
print(fevd_result$Philips)
print(fevd_result$Resmed)
print(fevd_result$NASDAQ.100)
# Plot direct din obiectul FEVD
plot(fevd_result)
#############################################################################




#############################################################################
# $Granger- Evaluează dacă trecutul unei variabile ajută la prezicerea altei variabile.
# $Instant- Verifică dacă două variabile sunt corelate contemporan, în același timp.
causality(var_without_exo, cause = "Philips") # Philips Granger-cauzează cel puțin una dintre celelalte serii. Istoricul Philips are valoare predictivă pentru Resmed și/sau NASDAQ.100.
                                             # Philips are o relație contemporană puternică cu Resmed și NASDAQ.100. Schimbările din Philips sunt simultan corelate cu schimbările din celelalte serii.
causality(var_without_exo, cause = "Resmed")   #Resmed nu are efect predictiv (Granger) pe termen scurt asupra celorlalte.
                                              # Dar reacționează simultan, probabil la șocuri comune sau factori globali, în aceeași săptămână.
causality(var_without_exo, cause = "NASDAQ.100")   # ca la philips(p val<0.05)
causality(var_without_exo, cause = "Philips")$Granger  #există o relație slabă, dar nesemnificativă la 5%, ceea ce sugerează un posibil efect predictiv
causality(var_without_exo, cause = "Resmed")$Granger
causality(var_without_exo, cause = "NASDAQ.100")$Granger
#############################################################################





#############################################################################
                                  # prognoza
# Forecast pe setul de test
forecast_lag1 <- predict(var_without_exo, n.ahead = nrow(test_data))

#resmed
pred_resmed_lag1 <- forecast_lag1$fcst$Resmed[, "fcst"]
real_resmed <- coredata(test_data$Resmed)

errors_resmed_lag1 <- real_resmed - pred_resmed_lag1

rmse_resmed_lag1 <- sqrt(mean(errors_resmed_lag1^2))
mae_resmed_lag1 <- mean(abs(errors_resmed_lag1))

cat("RMSE lag1:", rmse_resmed_lag1, "\nMAE lag1:", mae_resmed_lag1, "\n")

# RMSE lag1: 0.04913051 
# MAE lag1: 0.03483253 

#philips
pred_philips_lag1 <- forecast_lag1$fcst$Philips[, "fcst"]
real_philips <- coredata(test_data$Philips)

errors_philips_lag1 <- real_philips - pred_philips_lag1

rmse_philips_lag1 <- sqrt(mean(errors_philips_lag1^2))
mae_philips_lag1 <- mean(abs(errors_philips_lag1))

cat("RMSE lag1:", rmse_philips_lag1, "\nMAE lag1:", mae_philips_lag1, "\n")

# RMSE lag1: 0.05414665 
# MAE lag1: 0.03119952 


#nasdaq
pred_nasdaq_lag1 <- forecast_lag1$fcst$NASDAQ.100[, "fcst"]
real_nasdaq <- coredata(test_data$NASDAQ.100)

errors_nasdaq_lag1 <- real_nasdaq - pred_nasdaq_lag1

rmse_nasdaq_lag1 <- sqrt(mean(errors_nasdaq_lag1^2))
mae_nasdaq_lag1 <- mean(abs(errors_nasdaq_lag1))

cat("RMSE lag1:", rmse_nasdaq_lag1, "\nMAE lag1:", mae_nasdaq_lag1, "\n")

# RMSE lag1: 0.02590121 
# MAE lag1: 0.01978323 

# Serii reale din test
real_nasdaq <- coredata(test_data$NASDAQ.100)
real_resmed<- coredata(test_data$Resmed)
real_philips <- coredata(test_data$Philips)
time_index <- 1:length(real_nasdaq)

# Prognoze
pred_lag1_nasdaq <- forecast_lag1$fcst$NASDAQ.100[, "fcst"]
pred_lag1_resmed <- forecast_lag1$fcst$Resmed[, "fcst"]
pred_lag1_philips <- forecast_lag1$fcst$Philips[, "fcst"]



plot(time_index, real_nasdaq, type = "l", col = "black", lwd = 2,
     ylim = range(c(real_nasdaq, pred_lag1_nasdaq)),
     main = "Forecast NASDAQ.100: VAR lag 1",
     xlab = "Pas", ylab = "Valoare log-rendament")
lines(time_index, pred_lag1_nasdaq, col = "blue", lwd = 2)
legend("topleft", legend = c("Real", "VAR lag 1"),
       col = c("black", "blue"), lwd = 2)

plot(time_index, real_resmed, type = "l", col = "black", lwd = 2,
     ylim = range(c(real_resmed, pred_lag1_resmed)),
     main = "Forecast NASDAQ.100: VAR lag 1",
     xlab = "Pas", ylab = "Valoare log-rendament")
lines(time_index, pred_lag1_resmed, col = "blue", lwd = 2)
legend("topleft", legend = c("Real", "VAR lag 1"),
       col = c("black", "red"), lwd = 2)

plot(time_index, real_philips, type = "l", col = "black", lwd = 2,
     ylim = range(c(real_philips, pred_lag1_philips)),
     main = "Forecast NASDAQ.100: VAR lag 1",
     xlab = "Pas", ylab = "Valoare log-rendament")
lines(time_index, pred_lag1_philips, col = "blue", lwd = 2)
legend("topleft", legend = c("Real", "VAR lag 1"),
       col = c("black", "red"), lwd = 2)


            #reconstructia la preturile brute
#philips
# Ultimul preț real din training
last_price_philips <- as.numeric(tail(preturi$Philips[1:n_train], 1))

# Aplicăm prognozele log-rendament
reconst_philips <- numeric(length(pred_lag1_philips))
reconst_philips[1] <- last_price_philips * exp(pred_lag1_philips[1])
for (i in 2:length(reconst_philips)) {
  reconst_philips[i] <- reconst_philips[i-1] * exp(pred_lag1_philips[i])
}

# Prețuri reale din test
real_prices_philips <- as.numeric(preturi$Philips[(n_train + 1):(n_train + length(pred_lag1_philips))])

# Plot
plot(real_prices_philips, type = "l", col = "black", lwd = 2,
     ylim = range(c(real_prices_philips, reconst_philips), na.rm = TRUE),
     main = "Prețuri reale vs prognozate - Philips",
     xlab = "Pas", ylab = "Preț")
lines(reconst_philips, col = "red", lwd = 2)
legend("topleft", legend = c("Real", "Forecast"), col = c("black", "red"), lwd = 2)


#resmed
last_price_resmed <- as.numeric(tail(preturi$Resmed[1:n_train], 1))

reconst_resmed <- numeric(length(pred_lag1_resmed))
reconst_resmed[1] <- last_price_resmed * exp(pred_lag1_resmed[1])
for (i in 2:length(reconst_resmed)) {
  reconst_resmed[i] <- reconst_resmed[i-1] * exp(pred_lag1_resmed[i])
}

real_prices_resmed <- as.numeric(preturi$Resmed[(n_train + 1):(n_train + length(pred_lag1_resmed))])

plot(real_prices_resmed, type = "l", col = "black", lwd = 2,
     ylim = range(c(real_prices_resmed, reconst_resmed), na.rm = TRUE),
     main = "Prețuri reale vs prognozate - Resmed",
     xlab = "Pas", ylab = "Preț")
lines(reconst_resmed, col = "red", lwd = 2)
legend("topleft", legend = c("Real", "Forecast"), col = c("black", "red"), lwd = 2)



#nasdaq
last_price_nasdaq <- as.numeric(tail(preturi$NASDAQ.100[1:n_train], 1))

reconst_nasdaq <- numeric(length(pred_lag1_nasdaq))
reconst_nasdaq[1] <- last_price_nasdaq * exp(pred_lag1_nasdaq[1])
for (i in 2:length(reconst_nasdaq)) {
  reconst_nasdaq[i] <- reconst_nasdaq[i-1] * exp(pred_lag1_nasdaq[i])
}

real_prices_nasdaq <- as.numeric(preturi$NASDAQ.100[(n_train + 1):(n_train + length(pred_lag1_nasdaq))])

plot(real_prices_nasdaq, type = "l", col = "black", lwd = 2,
     ylim = range(c(real_prices_nasdaq, reconst_nasdaq), na.rm = TRUE),
     main = "Prețuri reale vs prognozate - NASDAQ.100",
     xlab = "Pas", ylab = "Preț")
lines(reconst_nasdaq, col = "red", lwd = 2)
legend("topleft", legend = c("Real", "Forecast"), col = c("black", "red"), lwd = 2)

#############################################################################







#############################################################################
            # GARCH ------ prognoza volatilitatilor
# install.packages("rugarch")
library(rugarch)
library(forecast)


# Selectarea modelului optim ARIMA pentru seria Philips
auto.arima(diff_log_prices$Philips, max.p = 5, max.q = 5, seasonal = FALSE)

# La fel pentru Resmed
auto.arima(diff_log_prices$Resmed, max.p = 5, max.q = 5, seasonal = FALSE)

# La fel pentru Nasdaq
auto.arima(diff_log_prices$NASDAQ.100, max.p = 5, max.q = 5, seasonal = FALSE)

garch_spec_philips <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)

garch_fit_philips <- ugarchfit(spec = garch_spec_philips, data = diff_log_prices$Philips)
show(garch_fit_philips)
# Un alpha1 mic (~2.6%) înseamnă că volatilitatea curentă nu este foarte influențată de șocuri recente.
# Un beta1 apropiat de 1 înseamnă că volatilitatea este extrem de persistentă, adică dacă a fost ridicată în trecut, va continua să fie ridicată și în prezent.
# sumă este foarte apropiată de 1, ceea ce indică un proces GARCH aproape integrat.
# Asta înseamnă că volatilitatea este foarte persistentă și revine foarte lent la medie. Este tipic pentru date financiare (ex: randamente zilnice sau săptămânale).
plot(garch_fit_philips, which = "all")
# Forecast GARCH(1,1) pentru Philips pe 10 perioade
garch_forecast_philips <- ugarchforecast(garch_fit_philips, n.ahead = 10)

# Extragem volatilitatea condiționată (standard deviation)
volatility_philips <- sigma(garch_forecast_philips)

# Plot
plot(volatility_philips, type = "l", col = "blue", lwd = 2,
     main = "Forecasted Conditional Volatility - Philips (10 săptămâni)",
     xlab = "Săptămână", ylab = "Volatilitate")



garch_spec_resmed <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 1), include.mean = TRUE),
  distribution.model = "norm"
)

garch_fit_resmed <- ugarchfit(spec = garch_spec_resmed, data = diff_log_prices$Resmed)
show(garch_fit_resmed)
# șocurile recente (evenimente neașteptate) au un impact semnificativ asupra volatilității actuale.
# Este o valoare relativ mare → indică un comportament reactiv la știri/piețe.
# beta1 = 0.0414
# Arată că persistența volatilității este foarte scăzută.
# Deci: volatilitatea nu durează mult — se estompează rapid după un șoc.
# alpha1 + beta1 = 0.2757
# Această sumă este mult sub 1 → indică un proces rapid reactiv, cu volatilitate tranzitorie.
# Asta e opusul Philips, unde beta1 ≈ 0.97.
plot(garch_fit_resmed, which = "all")
# Forecast pe 10 săptămâni pentru Resmed folosind modelul deja estimat
garch_forecast_resmed <- ugarchforecast(garch_fit_resmed, n.ahead = 10)

# Extragem valorile prognozate ale volatilității condiționate
volatility_resmed <- sigma(garch_forecast_resmed)

# Plotul evoluției volatilității prognozate
plot(volatility_resmed, type = "l", col = "blue", lwd = 2,
     main = "Forecasted Conditional Volatility - Resmed (10 săptămâni)",
     xlab = "Săptămână", ylab = "Volatilitate")



# Specificarea modelului GARCH(1,1) cu ARIMA(1,0,1)
garch_spec_nasdaq <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(1, 1), include.mean = TRUE),
  distribution.model = "norm"
)

# Estimarea modelului
garch_fit_nasdaq <- ugarchfit(spec = garch_spec_nasdaq, data = diff_log_prices$NASDAQ.100)

# Afișarea parametrilor
show(garch_fit_nasdaq)

# Plotul de diagnostic
plot(garch_fit_nasdaq, which = "all")

# Forecast pe 10 săptămâni
garch_forecast_nasdaq <- ugarchforecast(garch_fit_nasdaq, n.ahead = 10)

# Extragem volatilitățile prognozate
volatility_nasdaq <- sigma(garch_forecast_nasdaq)

# Plotul volatilității prognozate
plot(volatility_nasdaq, type = "l", col = "blue", lwd = 2,
     main = "Forecasted Conditional Volatility - NASDAQ.100 (10 săptămâni)",
     xlab = "Săptămână", ylab = "Volatilitate")


# RMSE și MAE pentru Philips
vol_real_philips <- sqrt((diff_log_prices$Philips[(n_train + 1):(n_train + 10)])^2)
vol_forecast_philips <- as.numeric(volatility_philips)
rmse_philips_garch <- sqrt(mean((vol_real_philips - vol_forecast_philips)^2, na.rm = TRUE))
mae_philips_garch <- mean(abs(vol_real_philips - vol_forecast_philips), na.rm = TRUE)

# RMSE și MAE pentru Resmed
vol_real_resmed <- sqrt((diff_log_prices$Resmed[(n_train + 1):(n_train + 10)])^2)
vol_forecast_resmed <- as.numeric(volatility_resmed)
rmse_resmed_garch <- sqrt(mean((vol_real_resmed - vol_forecast_resmed)^2, na.rm = TRUE))
mae_resmed_garch <- mean(abs(vol_real_resmed - vol_forecast_resmed), na.rm = TRUE)

# RMSE și MAE pentru Nasdaq
vol_real_nasdaq <- sqrt((diff_log_prices$NASDAQ.100[(n_train + 1):(n_train + 10)])^2)
vol_forecast_nasdaq <- as.numeric(volatility_nasdaq)
rmse_nasdaq_garch <- sqrt(mean((vol_real_nasdaq - vol_forecast_nasdaq)^2, na.rm = TRUE))
mae_nasdaq_garch <- mean(abs(vol_real_nasdaq - vol_forecast_nasdaq), na.rm = TRUE)

# Afișare rezultate
cat("Philips GARCH - RMSE:", rmse_philips_garch, " MAE:", mae_philips_garch, "\n")
cat("Resmed GARCH  - RMSE:", rmse_resmed_garch, " MAE:", mae_resmed_garch, "\n")
cat("Nasdaq100 GARCH  - RMSE:", rmse_nasdaq_garch, " MAE:", mae_nasdaq_garch, "\n")


#############################################################################



#############################################################################
                #DCC GARCH
library(rmgarch)
library(reshape2)
library(ggplot2)

# Definim seturile de training si test
n_train <- 450
train_data_vargarch <- diff_log_prices_reduced[1:n_train, c("Philips", "Resmed", "NASDAQ.100")]
test_data_vargarch <- diff_log_prices_reduced[(n_train + 1):nrow(diff_log_prices_reduced), c("Philips", "Resmed", "NASDAQ.100")]
n_test <- nrow(test_data_vargarch)

# Specificatii GARCH univariat pentru fiecare serie
iuspec <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "norm"
)
multispecs <- multispec(replicate(ncol(train_data_vargarch), iuspec))

      
colnames(train_data_vargarch) <- c("Philips", "Resmed", "NASDAQ.100")
dccspec <- dccspec(uspec = multispecs, dccOrder = c(1, 1), distribution = "mvnorm")
dccfit <- dccfit(dccspec, data = diff_log_prices_reduced[, c("Philips", "Resmed", "NASDAQ.100")], out.sample = n_test)

# Rolling forecast
dcc_forecast <- dccforecast(dccfit, n.ahead = 1, n.roll = n_test - 1)
dcc_cor_list <- rcor(dcc_forecast, type = "R")

# Extragem volatilitati: array [3, 1, n_test]
vol_array <- array(unlist(sigma(dcc_forecast)), dim = c(3, 1, n_test))

# Transformam in data.frame pentru ggplot
vol_df <- data.frame(
  Time = 1:n_test,
  Philips = vol_array[1, 1, ],
  Resmed  = vol_array[2, 1, ],
  NASDAQ.100 = vol_array[3, 1, ]
)

# Reshape pt plot
vol_melt <- melt(vol_df, id.vars = "Time", variable.name = "Serie", value.name = "Volatilitate")

# Plot volatilități prognozate
ggplot(vol_melt, aes(x = Time, y = Volatilitate, color = Serie)) +
  geom_line(size = 1) +
  labs(title = "Volatilități prognozate - DCC-GARCH (rolling forecast)",
       x = "Perioada (pasi de timp)", y = "Volatilitate condiționată") +
  theme_minimal()

# Volatilitatea realizată (sqrt din pătratul randamentului)
real_test_data <- diff_log_prices_reduced[(n_train + 1):nrow(diff_log_prices_reduced), c("Philips", "Resmed", "NASDAQ.100")]
real_vol_df <- sqrt(real_test_data^2)

# Plot comparativ pentru fiecare variabilă
# Grafic 1: Philips
df_philips <- data.frame(
  Time = 1:n_test,
  Real = real_vol_df$Philips,
  Forecast = vol_df$Philips
)
df_philips_melt <- melt(df_philips, id.vars = "Time")
ggplot(df_philips_melt, aes(x = Time, y = value, color = variable)) +
  geom_line(size = 1) +
  labs(title = "Volatilitate realizată vs prognozată - Philips",
       x = "Timp", y = "Volatilitate") +
  theme_minimal()


# Grafic 2: Resmed
df_resmed <- data.frame(
  Time = 1:n_test,
  Real = real_vol_df$Resmed,
  Forecast = vol_df$Resmed
)
df_resmed_melt <- melt(df_resmed, id.vars = "Time")
ggplot(df_resmed_melt, aes(x = Time, y = value, color = variable)) +
  geom_line(size = 1) +
  labs(title = "Volatilitate realizată vs prognozată - Resmed",
       x = "Timp", y = "Volatilitate") +
  theme_minimal()

# Grafic 3: NASDAQ.100
df_nasdaq <- data.frame(
  Time = 1:n_test,
  Real = real_vol_df$NASDAQ.100,
  Forecast = vol_df$NASDAQ.100
)
df_nasdaq_melt <- melt(df_nasdaq, id.vars = "Time")
ggplot(df_nasdaq_melt, aes(x = Time, y = value, color = variable)) +
  geom_line(size = 1) +
  labs(title = "Volatilitate realizată vs prognozată - NASDAQ.100",
       x = "Timp", y = "Volatilitate") +
  theme_minimal()



# Calculează RMSE și MAE între volatilitatea realizată și cea prognozată

# Philips
vol_real_philips <- real_vol_df$Philips
vol_forecast_philips <- vol_df$Philips
error_philips <- vol_real_philips - vol_forecast_philips
rmse_philips <- sqrt(mean(error_philips^2, na.rm = TRUE))
mae_philips <- mean(abs(error_philips), na.rm = TRUE)

# Resmed
vol_real_resmed <- real_vol_df$Resmed
vol_forecast_resmed <- vol_df$Resmed
error_resmed <- vol_real_resmed - vol_forecast_resmed
rmse_resmed <- sqrt(mean(error_resmed^2, na.rm = TRUE))
mae_resmed <- mean(abs(error_resmed), na.rm = TRUE)

# NASDAQ.100
vol_real_nasdaq <- real_vol_df$NASDAQ.100
vol_forecast_nasdaq <- vol_df$NASDAQ.100
error_nasdaq <- vol_real_nasdaq - vol_forecast_nasdaq
rmse_nasdaq <- sqrt(mean(error_nasdaq^2, na.rm = TRUE))
mae_nasdaq <- mean(abs(error_nasdaq), na.rm = TRUE)

# Afișează rezultatele
cat("Philips    - RMSE:", rmse_philips, " MAE:", mae_philips, "\n")
cat("Resmed     - RMSE:", rmse_resmed,  " MAE:", mae_resmed, "\n")
cat("NASDAQ.100 - RMSE:", rmse_nasdaq,  " MAE:", mae_nasdaq, "\n")

# Philips are cele mai mari erori, ceea ce poate indica o volatilitate mai imprevizibilă sau un model care captează mai puțin bine dinamica sa.
# NASDAQ.100 are cele mai mici erori, semnalând o previzibilitate mai mare sau o potrivire mai bună a modelului.
# Resmed se situează undeva între celelalte două.

        #previziune pe urmatoarele 10 saptamani
library(rmgarch)

# Folosești toate datele disponibile
full_data <- diff_log_prices_reduced[, c("Philips", "Resmed", "NASDAQ.100")]

# Specificație univariată pentru fiecare serie
iuspec <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1,1)),
  mean.model = list(armaOrder = c(0,0), include.mean = TRUE),
  distribution.model = "norm"
)
multispecs <- multispec(replicate(ncol(full_data), iuspec))

# Specificație DCC
dccspec <- dccspec(uspec = multispecs, dccOrder = c(1,1), distribution = "mvnorm")

# Estimează pe toate datele
dccfit_full <- dccfit(dccspec, data = full_data)

# Prognoză pe 10 săptămâni înainte (fără rolling)
dcc_forecast_10 <- dccforecast(dccfit_full, n.ahead = 5)

# Extragem și reorganizăm datele
vol_array <- sigma(dcc_forecast_10)  # [10, 3, 1]

# Îl convertim în data.frame
vol_df_10 <- data.frame(
  Time = 1:5,
  Philips = vol_array[ , "Philips", 1],
  Resmed = vol_array[ , "Resmed", 1],
  NASDAQ.100 = vol_array[ , "NASDAQ.100", 1]
)

# Facem reshape pentru plot
library(reshape2)
vol_melt <- melt(vol_df_10, id.vars = "Time", variable.name = "Serie", value.name = "Volatilitate")

# Plotul
library(ggplot2)
ggplot(vol_melt, aes(x = Time, y = Volatilitate, color = Serie)) +
  geom_line(size = 1.2) +
  labs(title = "Prognoză pe 5 săptămâni - Volatilități DCC-GARCH",
       x = "Orizont de prognoză (săptămâni)", y = "Volatilitate condiționată") +
  theme_minimal()





            #SOC real- cel maxim
# Inițializează vectorii
cor_nasdaq_philips <- numeric(length(dcc_cor_list))
cor_nasdaq_resmed  <- numeric(length(dcc_cor_list))

# Completează vectorii cu corelațiile din array-ul [3x3x1] din fiecare list entry
for (i in seq_along(dcc_cor_list)) {
  cor_nasdaq_philips[i] <- dcc_cor_list[[i]][3, 1, 1]
  cor_nasdaq_resmed[i]  <- dcc_cor_list[[i]][3, 2, 1]
}

# Identifică momentul cu șoc maxim de volatilitate pe NASDAQ
shock_index <- which.max(vol_df$NASDAQ.100)
# Vectorul cu datele reale ale setului de test
test_dates <- index(diff_log_prices_reduced)[(n_train + 1):nrow(diff_log_prices_reduced)]

# Data corespondentă punctului de șoc maxim
shock_date <- test_dates[shock_index]
shock_date
# https://www.nasdaq.com/articles/week-was-week-ahead-macro-markets-september-15-2024  

# Graficul
plot(cor_nasdaq_philips, type = "l", col = "darkgreen", lwd = 2,
     ylim = c(-1, 1), ylab = "Corelație condiționată", xlab = "Timp",
     main = "Evoluția corelației cu NASDAQ.100")
lines(cor_nasdaq_resmed, col = "orange", lwd = 2)
abline(v = shock_index, col = "red", lty = 2, lwd = 1.5)

legend("topright", legend = c("NASDAQ vs Philips", "NASDAQ vs Resmed", "Șoc NASDAQ"),
       col = c("darkgreen", "orange", "red"), lty = c(1, 1, 2), lwd = 2)


plot(test_dates, cor_nasdaq_philips, type = "l", col = "darkgreen", lwd = 2,
     ylim = c(-1, 1), ylab = "Corelație condiționată", xlab = "Data",
     main = "Evoluția corelației cu NASDAQ.100")
lines(test_dates, cor_nasdaq_resmed, col = "orange", lwd = 2)
abline(v = shock_date, col = "red", lty = 2, lwd = 1.5)
legend("topright", legend = c("NASDAQ vs Philips", "NASDAQ vs Resmed", "Șoc NASDAQ"),
       col = c("darkgreen", "orange", "red"), lty = c(1, 1, 2), lwd = 2)


# Medii înainte și după șoc
mean_philips_before <- mean(cor_nasdaq_philips[1:(shock_index - 1)])
mean_philips_after  <- mean(cor_nasdaq_philips[shock_index:length(cor_nasdaq_philips)])

mean_resmed_before <- mean(cor_nasdaq_resmed[1:(shock_index - 1)])
mean_resmed_after  <- mean(cor_nasdaq_resmed[shock_index:length(cor_nasdaq_resmed)])

# Afișare
cat("NASDAQ–Philips\n",
    "Înainte de șoc: ", round(mean_philips_before, 3), 
    "\nDupă șoc:     ", round(mean_philips_after, 3), "\n\n")

cat("NASDAQ–Resmed\n",
    "Înainte de șoc: ", round(mean_resmed_before, 3), 
    "\nDupă șoc:     ", round(mean_resmed_after, 3), "\n")

# După șocul de volatilitate pe NASDAQ.100, corelațiile condiționate cu Philips și Resmed 
# au crescut ușor, dar nesemnificativ. Nu există dovezi clare de transmitere a șocului 
# sau deteriorare a diversificării.

#############################################################################



















#############################################################################
# Nivelul de încredere
alpha <- 0.95

# Randamente logaritmice pentru întreaga perioadă
returns_philips <- coredata(diff_log_prices$Philips)
returns_resmed  <- coredata(diff_log_prices$Resmed)

# Eliminăm NA-uri
returns_philips <- na.omit(returns_philips)
returns_resmed <- na.omit(returns_resmed)

# VaR istoric (percentilul inferior 5%)
VaR_philips <- -quantile(returns_philips, probs = 1 - alpha)
VaR_resmed  <- -quantile(returns_resmed, probs = 1 - alpha)

cat("VaR istoric (95%) - Philips:", round(VaR_philips, 4), "\n")
cat("VaR istoric (95%) - Resmed: ", round(VaR_resmed, 4), "\n")
#############################################################################




#############################################################################
            #GARCH CU ROLLING FORECAST
# Rolling forecast GARCH(1,1) cu prognoză pe 10 săptămâni

if (!require(rugarch)) install.packages("rugarch")
library(rugarch)

# Serii log-return
series_philips <- na.omit(diff(log(preturi$Philips)))
series_resmed <- na.omit(diff(log(preturi$Resmed)))
series_nasdaq <- na.omit(diff(log(preturi$NASDAQ.100)))

# Funcție generalizată
garch_rolling_forecast_multi <- function(series, spec, window_size = 150, h = 10) {
  n_forecasts <- length(series) - window_size
  forecast_matrix <- matrix(NA, nrow = n_forecasts, ncol = h)
  
  for (i in 1:n_forecasts) {
    data_window <- series[i:(i + window_size - 1)]
    fit <- tryCatch({
      ugarchfit(spec = spec, data = data_window, solver = "hybrid", silent = TRUE)
    }, error = function(e) NULL)
    
    if (!is.null(fit)) {
      forecast <- ugarchforecast(fit, n.ahead = h)
      forecast_matrix[i, ] <- sigma(forecast)
    }
  }
  
  return(forecast_matrix)
}

# Specificații GARCH pentru fiecare serie conform ARIMA
spec_philips <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)

spec_resmed <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 1), include.mean = TRUE),
  distribution.model = "norm"
)

spec_nasdaq <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(1, 1), include.mean = TRUE),
  distribution.model = "norm"
)

# Rulare forecast pentru fiecare serie
forecast_philips_10 <- garch_rolling_forecast_multi(series_philips, spec_philips, window_size = 150, h = 10)
forecast_resmed_10  <- garch_rolling_forecast_multi(series_resmed, spec_resmed, window_size = 150, h = 10)
forecast_nasdaq_10  <- garch_rolling_forecast_multi(series_nasdaq, spec_nasdaq, window_size = 150, h = 10)

# Extragem ultimele 10 săptămâni previzionate
vol_10weeks_philips <- forecast_philips_10[nrow(forecast_philips_10), ]
vol_10weeks_resmed  <- forecast_resmed_10[nrow(forecast_resmed_10), ]
vol_10weeks_nasdaq  <- forecast_nasdaq_10[nrow(forecast_nasdaq_10), ]

# Ploturi
par(mfrow = c(3, 1))

plot(vol_10weeks_philips, type = "l", col = "blue", lwd = 2,
     main = "Rolling GARCH Forecast (ultimele 10 saptamani) - Philips",
     xlab = "Saptamana viitoare", ylab = "Volatilitate estimata")

plot(vol_10weeks_resmed, type = "l", col = "green", lwd = 2,
     main = "Rolling GARCH Forecast (ultimele 10 saptamani) - Resmed",
     xlab = "Saptamana viitoare", ylab = "Volatilitate estimata")

plot(vol_10weeks_nasdaq, type = "l", col = "purple", lwd = 2,
     main = "Rolling GARCH Forecast (ultimele 10 saptamani) - NASDAQ.100",
     xlab = "Saptamana viitoare", ylab = "Volatilitate estimata")

par(mfrow = c(1, 1))
#############################################################################

