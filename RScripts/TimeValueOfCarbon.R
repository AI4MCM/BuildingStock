# ================================================
# PV of Avoided Emissions WITH Climate Weighting
# ================================================

# 1) Time horizon
years <- 1980:2020

# 2) Two simple “avoided emissions” scenarios
avoid_early <- ifelse(years <= 2000, 1, 0)
avoid_late  <- ifelse(years >= 2001, 1, 0)

# 3) Discount parameters
r     <- 0.02    # 2% per annum
t_ref <- 1980    # discount everything back to 1980
t     <- years - t_ref

# 4) IPCC AR5 CO₂ impulse‐response integral function
#    ∫₀ᵀ IRF(τ) dτ = a₁⋅T 
#               + a₂ τ₂ (1 − e^{−T/τ₂})
#               + a₃ τ₃ (1 − e^{−T/τ₃})
#               + a₄ τ₄ (1 − e^{−T/τ₄})
co2_irf_int <- function(T) {
  a1 <- 0.2173; a2 <- 0.2240; a3 <- 0.2824; a4 <- 0.2763
  tau2 <- 394.4;  tau3 <- 36.54;   tau4 <- 4.304
  term1 <- a1 * T
  term2 <- a2 * tau2 * (1 - exp(-T/tau2))
  term3 <- a3 * tau3 * (1 - exp(-T/tau3))
  term4 <- a4 * tau4 * (1 - exp(-T/tau4))
  term1 + term2 + term3 + term4
}

# 5) Compute climate‐weight W(y) for each emission year y
#    (integrated IRF from emission year up to 2020)
W <- sapply(2020 - years, co2_irf_int)

# 6) Compute two series:
#    a) purely PV of avoided emissions (Mt CO2e discounted)
#    b) climate‐weighted PV (Mt CO2e × integrated IRF, then discounted)
PV_avoid_early   <- avoid_early / (1 + r)^t
PV_avoid_late    <- avoid_late  / (1 + r)^t

PV_clim_early    <- avoid_early * W / (1 + r)^t
PV_clim_late     <- avoid_late  * W / (1 + r)^t

# 7) Summaries
total_avoid  <- c(sum(PV_avoid_early),  sum(PV_avoid_late))
total_clim   <- c(sum(PV_clim_early),   sum(PV_clim_late))

df <- data.frame(
  Scenario     = c("Early (1980–2000)","Late (2001–2020)"),
  PV_avoided   = total_avoid,
  PV_climate   = total_clim
)

print(df)

# 8) Visualize
if (!requireNamespace("ggplot2", quietly=TRUE)) install.packages("ggplot2")
library(ggplot2)

# reshape for plotting
library(reshape2)
df_melt <- melt(df, id.vars="Scenario",
                measure.vars=c("PV_avoided","PV_climate"),
                variable.name="Type", value.name="PV")

ggplot(df_melt, aes(x=Scenario, y=PV, fill=Type)) +
  geom_col(position="dodge") +
  labs(
    title    = "Early vs. Late GHG Reductions: PV with Climate Weighting",
    subtitle = "Discounted to 1980; climate weight = ∫IRF dτ to 2020",
    y        = "Present‐Value (Mt CO₂e‐years)",
    x        = NULL,
    fill     = ""
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle=15, hjust=1))




 

# ================================================
# Time‐Series Plot of Avoided vs. Climate‐Weighted PV
# ================================================

# (Assumes you’ve already defined:)
# years, avoid_early, PV_clim_early, avoid_late, PV_clim_late

library(ggplot2)

# 1. Build a long‐format data frame
df_ts <- data.frame(
  year     = rep(years, times = 4),
  value    = c(avoid_early, PV_clim_early, avoid_late, PV_clim_late),
  series   = rep(c("Avoided Emissions", "Climate‑weighted PV"),
                 each = length(years) * 2),
  scenario = rep(rep(c("Early (1980–2000)", "Late (2001–2020)"),
                     each = length(years)),
                 times = 2)
)

# 2. Plot with facets for each scenario
ggplot(df_ts, aes(x = year, y = value, color = series)) +
  geom_line(size = 1) +
  facet_wrap(~ scenario, ncol = 1, scales = "free_y") +
  labs(
    title = "Avoided Emissions vs. Climate‑weighted PV Over Time",
    x     = "Year",
    y     = "Value",
    color = ""
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 15, hjust = 1),
    strip.text  = element_text(face = "bold")
  )




# ================================================
# Compute & Plot Avoided vs. Climate‐Weighted PV (1980–2020)
# ================================================

# 1) Define the time horizon
years <- 1980:2020

# 2) Two simple “avoided‐emissions” scenarios
avoid_early <- ifelse(years <= 2000, 1, 0)
avoid_late  <- ifelse(years >= 2001, 1, 0)

# 3) Discount parameters
r  <- 0.02           # 2% per annum
t0 <- 1980           # reference (present) year
t  <- years - t0

# 4) IPCC AR5 CO₂ impulse‐response integral function
co2_irf_int <- function(T) {
  a1 <- 0.2173; a2 <- 0.2240; a3 <- 0.2824; a4 <- 0.2763
  tau2 <- 394.4;   tau3 <- 36.54;   tau4 <- 4.304
  term1 <- a1 * T
  term2 <- a2 * tau2 * (1 - exp(-T/tau2))
  term3 <- a3 * tau3 * (1 - exp(-T/tau3))
  term4 <- a4 * tau4 * (1 - exp(-T/tau4))
  term1 + term2 + term3 + term4
}

# 5) Compute climate‐weight W(y) = ∫₀^(2020–y) IRF(τ) dτ
W <- sapply(2020 - years, co2_irf_int)

# 6) Compute the climate‐weighted PV series
PV_clim_early <- avoid_early * W / (1 + r)^t
PV_clim_late  <- avoid_late  * W / (1 + r)^t

# 7) Plot in base R: two panels, early vs. late
par(mfrow = c(2, 1), mar = c(4, 4, 3, 1))

# --- Early reductions panel ---
plot(
  years, avoid_early,
  type = "l", lwd = 2, col = "goldenrod",
  ylim = c(0, max(c(avoid_early, PV_clim_early))),
  xlab = "Year", ylab = "Value",
  main = "Early Reductions (1980–2000): Raw vs. Climate‐weighted PV"
)
lines(years, PV_clim_early, lwd = 2, col = "darkorange")
legend(
  "topright",
  legend = c("Avoided Emissions", "Climate‐weighted PV"),
  col    = c("goldenrod", "darkorange"),
  lwd    = 2,
  bty    = "n"
)

# --- Late reductions panel ---
plot(
  years, avoid_late,
  type = "l", lwd = 2, col = "goldenrod",
  ylim = c(0, max(c(avoid_late, PV_clim_late))),
  xlab = "Year", ylab = "Value",
  main = "Late Reductions (2001–2020): Raw vs. Climate‐weighted PV"
)
lines(years, PV_clim_late, lwd = 2, col = "darkorange")
legend(
  "topright",
  legend = c("Avoided Emissions", "Climate‐weighted PV"),
  col    = c("goldenrod", "darkorange"),
  lwd    = 2,
  bty    = "n"
)





# ================================================
# Bioenergy Crop: Carbon Debt then Steady Mitigation
# ================================================

# 1) Time horizon
years <- 0:30       # e.g. Year 0 (planting) through Year 30

# 2) Define your net‐avoided‐emissions series:
#    - Carbon debt: +D tCO2e/year for first 10 years  
#    - Mitigation:  -M tCO2e/year thereafter
D <- 1              # debt rate (MtCO2e/year)
M <- 1              # mitigation rate (MtCO2e/year)

net_avoided <- ifelse(years <= 10,  -D,  # negative “avoided” = net emission
                      +M)                # positive “avoided” = net mitigation

# 3) Discount parameters
r     <- 0.02       # 2% per annum
t_ref <- 0         # discount back to year 0
t     <- years     # since reference is 0

# 4) IPCC AR5 IRF‐integral (as before)
co2_irf_int <- function(T) {
  a1 <- 0.2173; a2 <- 0.2240; a3 <- 0.2824; a4 <- 0.2763
  tau2 <- 394.4;   tau3 <- 36.54;   tau4 <- 4.304
  a1 * T +
    a2 * tau2 * (1 - exp(-T/tau2)) +
    a3 * tau3 * (1 - exp(-T/tau3)) +
    a4 * tau4 * (1 - exp(-T/tau4))
}

# 5) Compute climate‐weight W(y) for each planting year y:
#    integrated IRF from emission/abatement moment up to horizon (here 30)
horizon <- max(years)
W <- sapply(horizon - years, co2_irf_int)

# 6) Compute:
#   - plain PV series 
#   - climate‑weighted PV series
PV_plain   <- net_avoided / (1 + r)^t
PV_climate <- net_avoided * W / (1 + r)^t

# 7) Summaries
total_plain   <- sum(PV_plain)
total_climate <- sum(PV_climate)

cat("Total PV (plain)         =", round(total_plain,3), "MtCO2eq\n")
cat("Total PV (climate‑wt)    =", round(total_climate,3), "MtCO2e‑years\n")

# 8) (Optional) Plot time‐series
if (!requireNamespace("ggplot2", quietly=TRUE)) install.packages("ggplot2")
library(ggplot2)
df <- data.frame(
  year = years,
  net  = net_avoided,
  PVp  = PV_plain,
  PVc  = PV_climate
)
ggplot(df, aes(x = year)) +
  geom_col(aes(y = net), fill = "grey70", alpha = 0.5) +
  geom_line(aes(y = PVp), color = "steelblue", size = 1) +
  geom_line(aes(y = PVc), color = "darkorange", size = 1) +
  labs(
    title = "Bioenergy Crop: Debt (0–10 yr) then Mitigation",
    y     = "Net Avoided / PV",
    caption = "Columns = net avoided; lines = PV (plain / climate‑weighted)"
  ) +
  theme_minimal()










# ================================================
# Bioenergy Crop over 100‑Year Horizon:
# Carbon Debt then Steady Mitigation
# ================================================

# 1) Time horizon: Year 0 through Year 100
years <- 0:100

# 2) Net‐avoided‐emissions series:
#    - Carbon debt: +D tCO2e/year for first 10 years  
#    - Mitigation:  -M tCO2e/year for years 11–100
D <- 1   # debt rate (Mt CO2e/year)
M <- 1   # mitigation rate (Mt CO2e/year)

net_avoided <- ifelse(years <= 10,  -D,  # net emission
                      +M)                # net mitigation

# 3) Discount parameters
r     <- 0.02   # 2% per annum
t_ref <- 0     # reference year = 0
t     <- years # since reference is 0

# 4) IPCC AR5 IRF‐integral function
co2_irf_int <- function(T) {
  a1 <- 0.2173; a2 <- 0.2240; a3 <- 0.2824; a4 <- 0.2763
  tau2 <- 394.4;   tau3 <- 36.54;   tau4 <- 4.304
  a1 * T +
    a2 * tau2 * (1 - exp(-T/tau2)) +
    a3 * tau3 * (1 - exp(-T/tau3)) +
    a4 * tau4 * (1 - exp(-T/tau4))
}

# 5) Compute climate‐weight W(y) integrated to the 100‑year horizon
horizon <- max(years)
W <- sapply(horizon - years, co2_irf_int)

# 6) Compute:
#   - plain PV series 
#   - climate‑weighted PV series
PV_plain   <- net_avoided / (1 + r)^t
PV_climate <- net_avoided * W / (1 + r)^t

# 7) Summaries
total_plain   <- sum(PV_plain)
total_climate <- sum(PV_climate)

cat("100‑yr Total PV (plain)      =", round(total_plain,3), "MtCO2eq\n")
cat("100‑yr Total PV (climate‑wt) =", round(total_climate,3), "MtCO2e‑years\n")

# 8) (Optional) Plot time‐series
if (!requireNamespace("ggplot2", quietly=TRUE)) install.packages("ggplot2")
library(ggplot2)
df <- data.frame(
  year = years,
  net  = net_avoided,
  PVp  = PV_plain,
  PVc  = PV_climate
)
ggplot(df, aes(x = year)) +
  geom_col(aes(y = net), fill = "grey70", alpha = 0.5) +
  geom_line(aes(y = PVp), color = "steelblue", size = 1) +
  geom_line(aes(y = PVc), color = "darkorange", size = 1) +
  labs(
    title = "Bioenergy Crop (0–100 yr): Carbon Debt then Mitigation",
    x     = "Year",
    y     = "Net Avoided / PV",
    caption = "Columns = net avoided; lines = PV (plain / climate‑weighted)"
  ) +
  theme_minimal()






# assume PV_climate_A and PV_climate_B are two vectors already computed
NPV_A <- sum(PV_climate_A)
NPV_B <- sum(PV_climate_B)

cat("NPV of avoided emissions, A =", round(NPV_A,3), "\n")
cat("NPV of avoided emissions, B =", round(NPV_B,3), "\n")

# if you have costs series cost_A, cost_B:
PV_cost_A <- sum(cost_A / (1+r)^(years - y0))
PV_cost_B <- sum(cost_B / (1+r)^(years - y0))

cat("Cost‐effectiveness A =", NPV_A / PV_cost_A, "\n")
cat("Cost‐effectiveness B =", NPV_B / PV_cost_B, "\n")