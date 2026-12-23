# Taragin, Wallace and Watkins (2025), FEDS 2025-080, Tables 4 and 5.
casinos <- data.frame(
  property = c("Borgata", "Harrahs", "Tropicana", "Hard Rock", "Caesars",
               "Oceans", "Golden Nugget", "Resorts", "Ballys"),
  ownerPre = c("MGM", "Caesars", "Eldorado", "Hard Rock", "Caesars",
               "Luxor", "Landrys", "DGMB", "Ballys"),
  debtPre = c(0, .2, 143.8, 112.4, 154.8, 69.7, 8, 7.6, 37.3),
  debtPost = c(0, 186.7, 183.8, 149.6, 217.4, 88.2, 19.5, 7.1, 14.8),
  slotShare = c(26.6,13.6,11.8,10.7,9.5,7.5,7.5,6.8,6.2)/100,
  slotPrice = c(8.6,8.3,9.6,9.4,9.1,9.8,9.4,9.3,9.3)/100,
  slotMargin = c(NA,1,1,NA,1,NA,NA,NA,NA),
  tableShare = c(26.5,8.1,8,15.9,11.9,10.5,6.1,6.3,6.8)/100,
  tablePrice = c(17.5,19.9,16.8,15.2,16,13.6,18.6,15.1,15.7)/100,
  tableMargin = c(51.1,40.7,62,48.9,38.5,30.1,37,33.9,NA)/100,
  stringsAsFactors = FALSE)
casinos$ownerPost <- with(casinos, ifelse(ownerPre == "Eldorado", "Caesars", ownerPre))
attr(casinos, "marketSize") <- structure(c(slots = 25000, tables = 5000),
  units = "millions of US dollars wagered")
# Rows in Table 5 follow the same property order in both markets.
effects <- rbind(
  c(.63,.91,1.20,2.46,4.09,5.40), c(8.66,9.26,13.02,-5.95,-5.79,-8.47),
  c(15.71,15.78,19.32,-15.15,-13.88,-16.33), c(.21,.34,.81,2.91,4.81,5.89),
  c(7.87,9.26,13.02,-5.95,-5.79,-8.47), c(.14,.23,.45,2.99,4.94,6.34),
  c(.14,.25,.33,2.99,4.93,6.52), c(.13,.23,.30,3.01,4.96,6.56),
  c(.12,.20,.23,3.02,4.99,6.66), c(.01,.24,.25,.22,2.21,2.30),
  c(.76,2.13,2.24,-1.94,-3.58,-3.78), c(2.31,6.68,6.80,-5.28,-13.34,-13.52),
  c(0,.15,.20,.23,2.50,2.51), c(.94,2.65,2.78,-1.94,-3.58,-3.78),
  c(0,.11,.13,.23,2.63,2.70), c(0,.05,.05,.23,2.73,2.83),
  c(0,.06,.06,.23,2.72,2.83), c(0,.06,.05,.23,2.71,2.86)) / 100
colnames(effects) <- c("priceBase","priceFixed","priceObserved",
                       "outputBase","outputFixed","outputObserved")
attr(casinos, "effects") <- data.frame(property = rep(casinos$property, 2),
  market = rep(c("slots", "tables"), each = 9), effects, stringsAsFactors = FALSE)
save(casinos, file = "data/casinos.rda", version = 2)
