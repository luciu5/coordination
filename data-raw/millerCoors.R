# Mansley et al. (2023), Tables 1 and 2. FY2007.
millerCoors <- data.frame(
  brewer = c("ABI", "SABMiller", "Molson Coors", "Modelo", "Heineken"),
  post = c("ABI", "MillerCoors", "MillerCoors", "Modelo", "Heineken"),
  price = c(9.11, 8.38, 8.82, 14.87, 14.41),
  share = c(.444, .258, .138, .100, .060),
  cost = c(3.61, 3.93, 4.81, 11.41, 11.46)
)
save(millerCoors, file = "data/millerCoors.rda", version = 2)
