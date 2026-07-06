# Econometric Analysis of Financial Volatility and Interdependencies: Philips, Resmed, and NASDAQ-100

The study investigates short-term relationships, shock transmission dynamics, and conditional volatility behaviors between the equities of **Philips** and **Resmed**, using the **NASDAQ-100** index as the market benchmark.

---

## Structure and Methodological Workflow

### 1. Data Processing and Exploratory Analysis
* **Import and Formatting:** Historical CSV data loading and conversion of raw price series into indexed time-series objects using the `xts` package.
* **Visualization:** Generation of raw price development charts using `ggplot2` and `reshape2`.
* **Transformation:** Log-transformation of price series to obtain log-returns.

### 2. Stationarity and Cointegration Testing
* **Unit Root Tests:** Application of the **Augmented Dickey-Fuller (ADF)** and **KPSS** tests on both level series (log-prices) and first differences (log-returns).
* **Order of Integration:** Results confirm that all series are non-stationary in levels but stationary in their first differences, indicating they are integrated of order one, or $I(1)$.
* **Johansen Cointegration Test:** Evaluation of long-term equilibrium relationships using the Trace statistic with a constant intercept. The test indicates an **absence of cointegration**, methodologically justifying the use of a **Vector Autoregressive (VAR)** model on the first-differenced series (log-returns).

### 3. VAR (Vector Autoregressive) Modeling
* **Lag Selection:** Selection of the optimal lag order ($p=1$) based on the **AIC** and **BIC** information criteria.
* **Evaluation of the Exogenous Variable (COVID-19 Pandemic):** A binary dummy variable capturing the primary shock phase (March 2020 - June 2021) was tested. Empirical analysis showed that this variable was **not statistically significant** ($|t| < 2$ and $p > 0.05$). Additionally, the model excluding the exogenous dummy recorded superior information criteria (AIC: -5339.30 vs. -5336.16; BIC: -5290.02 vs. -5274.56), justifying the choice of the parsimonious model (without the pandemic variable).
* **Residual Diagnostic Tests:**
  * `serial.test`: Confirms the absence of residual autocorrelation (indicating a well-specified model, $p > 0.05$).
  * `arch.test`: Detects strong ARCH effects (heteroscedasticity), validating the transition to conditional volatility modeling using GARCH frameworks.
  * `normality.test` & `stability`: Evaluation of residual normality (confirming heavy tails typical of financial data) and structural stability via **OLS-CUSUM** graphical analysis (the process remaining within critical boundaries).

### 4. Granger Causality, IRF, and FEVD
* **Causality:** Evaluation of predictive short-term relationships. Philips and NASDAQ-100 historical returns display predictive value (Granger-cause the other series), while Resmed exhibits a primarily contemporary reaction to global market shocks.
* **Impulse Response Functions (IRF):** Simulation of how an isolated shock to a specific variable (e.g., NASDAQ-100) transmits through the system over a 10-period horizon.
* **Forecast Error Variance Decomposition (FEVD):** Quantification of the relative contribution of idiosyncratic vs. external shocks to the forecast error variance of each series over short and medium-term horizons.

### 5. Volatility Modeling: Univariate GARCH and DCC-GARCH
* **Univariate GARCH(1,1):** Estimation of conditional volatility (with ARMA mean specifications determined automatically via `auto.arima`). Key structural differences are revealed:
  * **Philips:** Characterized by very high volatility persistence ($\beta_1 \approx 0.97$), implying slow mean-reversion.
  * **Resmed:** Exhibits high short-term reactivity to news shocks ($\alpha_1$) but exceptionally low persistence ($\beta_1 = 0.0414$), causing volatility shocks to decay quickly.
* **DCC-GARCH (Dynamic Conditional Correlation):** Capturing time-varying conditional correlations across assets. The script isolates a peak macro-market volatility shock on the NASDAQ-100 (historically matching **September 2024**) to evaluate portfolio diversification stability under stress. **RMSE** and **MAE** metrics confirm predictive performance (NASDAQ-100 being the most predictable, Philips displaying higher errors).

### 6. Risk Management (Value at Risk - VaR)
* **Historical VaR:** Calculation of the 95% Value at Risk ($\alpha = 0.95$) based on the empirical distribution of asset returns.
* **GARCH Rolling Forecast:** Implementation of a custom rolling-window loop (`window_size = 150`) to generate out-of-sample conditional volatility forecasts across a 10-week horizon for dynamic risk measurement.

