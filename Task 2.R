library(data.table)
library(ggplot2)
library(tidyr)
data <- fread("QVI_data.csv")
library(lubridate)
data[,DATE := dmy(DATE)]
data[, YEARMONTH := year(DATE)*100 + month(DATE)]
measureOverTime <- data[, .(
  totSales = sum(TOT_SALES),
  nCustomers = uniqueN(LYLTY_CARD_NBR),
  nTxnPerCust = uniqueN(TXN_ID) / uniqueN(LYLTY_CARD_NBR),
  nChipsPerTxn = sum(PROD_QTY) / uniqueN(TXN_ID),
  avgPricePerUnit = sum(TOT_SALES) / sum(PROD_QTY)
), by = .(STORE_NBR, YEARMONTH)][order(STORE_NBR, YEARMONTH)]
storesWithFullObs <- unique(
  measureOverTime[, .N, STORE_NBR][N == 12, STORE_NBR]
)
preTrialMeasures <- measureOverTime[
  YEARMONTH < 201902 &
    STORE_NBR %in% storesWithFullObs
]
calculateCorrelation <- function(inputTable, metricCol, storeComparison) {
  
  calcCorrTable = data.table(
    Store1 = numeric(),
    Store2 = numeric(),
    corr_measure = numeric()
  )
  
  storeNumbers <- unique(inputTable[, STORE_NBR])
  
  for (i in storeNumbers) {
    
    calculatedMeasure = data.table(
      "Store1" = storeComparison,
      "Store2" = i,
      "corr_measure" =
        cor(
          inputTable[STORE_NBR == storeComparison, eval(metricCol)],
          inputTable[STORE_NBR == i, eval(metricCol)]
        )
    )
    
    calcCorrTable <- rbind(calcCorrTable, calculatedMeasure)
  }
  
  return(calcCorrTable)
}
calculateMagnitudeDistance <- function(inputTable, metricCol, storeComparison) {
  
  calcDistTable = data.table(
    Store1 = numeric(),
    Store2 = numeric(),
    YEARMONTH = numeric(),
    measure = numeric()
  )
  
  storeNumbers <- unique(inputTable[, STORE_NBR])
  
  for (i in storeNumbers) {
    
    calculatedMeasure = data.table(
      "Store1" = storeComparison,
      "Store2" = i,
      "YEARMONTH" = inputTable[STORE_NBR == storeComparison, YEARMONTH],
      "measure" = abs(
        inputTable[STORE_NBR == storeComparison, eval(metricCol)] -
          inputTable[STORE_NBR == i, eval(metricCol)]
      )
    )
    
    calcDistTable <- rbind(calcDistTable, calculatedMeasure)
  }
  
  minMaxDist <- calcDistTable[
    , .(
      minDist = min(measure),
      maxDist = max(measure)
    ),
    by = c("Store1", "YEARMONTH")
  ]
  
  distTable <- merge(
    calcDistTable,
    minMaxDist,
    by = c("Store1", "YEARMONTH")
  )
  
  distTable[
    ,
    magnitudeMeasure := 1 -
      (measure - minDist) / (maxDist - minDist)
  ]
  
  finalDistTable <- distTable[
    ,
    .(mag_measure = mean(magnitudeMeasure)),
    by = .(Store1, Store2)
  ]
  
  return(finalDistTable)
}
trial_store <- 77
corr_nSales <- calculateCorrelation(
  preTrialMeasures,
  quote(totSales),
  trial_store
)
magnitude_nSales <- calculateMagnitudeDistance(
  preTrialMeasures,
  quote(totSales),
  trial_store
)
magnitude_nCustomers <- calculateMagnitudeDistance(
  preTrialMeasures,
  quote(nCustomers),
  trial_store
)
corr_weight <- 0.5

score_nSales <- merge(
  corr_nSales,
  magnitude_nSales,
  by = c("Store1","Store2")
)

score_nSales[, scoreNSales :=
               corr_measure * corr_weight +
               mag_measure * (1 - corr_weight)]
corr_nCustomers <- calculateCorrelation(
  preTrialMeasures,
  quote(nCustomers),
  trial_store
)
score_nCustomers <- merge(
  corr_nCustomers,
  magnitude_nCustomers,
  by = c("Store1","Store2")
)

score_nCustomers[, scoreNCust :=
                   corr_measure * 0.5 +
                   mag_measure * 0.5]
score_Control <- merge(
  score_nSales,
  score_nCustomers,
  by = c("Store1","Store2")
)
score_Control[, finalControlScore :=
                scoreNSales * 0.5 +
                scoreNCust * 0.5]
measureOverTimeSales <- measureOverTime

pastSales <- measureOverTimeSales[
  , Store_type := ifelse(
    STORE_NBR == trial_store,
    "Trial",
    ifelse(STORE_NBR == control_store,
           "Control",
           "Other stores")
  )
][
  , totSales := mean(totSales),
  by = c("YEARMONTH","Store_type")
][
  , TransactionMonth :=
    as.Date(
      paste(YEARMONTH %/% 100,
            YEARMONTH %% 100,
            1,
            sep = "-"),
      "%Y-%m-%d"
    )
][
  YEARMONTH < 201903
]
ggplot(
  pastSales,
  aes(TransactionMonth, totSales, color = Store_type)
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Total sales",
    title = "Total sales by month"
  )
measureOverTimeCusts <- measureOverTime

pastCustomers <- measureOverTimeCusts[
  , Store_type := ifelse(
    STORE_NBR == trial_store,
    "Trial",
    ifelse(STORE_NBR == control_store,
           "Control",
           "Other stores")
  )
][
  , nCustomers := mean(nCustomers),
  by = c("YEARMONTH","Store_type")
][
  , TransactionMonth :=
    as.Date(
      paste(YEARMONTH %/% 100,
            YEARMONTH %% 100,
            1,
            sep = "-"),
      "%Y-%m-%d"
    )
][
  YEARMONTH < 201903
]
ggplot(
  pastCustomers,
  aes(TransactionMonth, nCustomers, color = Store_type)
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Number of customers",
    title = "Customers by month"
  )
scalingFactorForControlSales <-
  preTrialMeasures[
    STORE_NBR == trial_store & YEARMONTH < 201902,
    sum(totSales)
  ] /
  preTrialMeasures[
    STORE_NBR == control_store & YEARMONTH < 201902,
    sum(totSales)
  ]
measureOverTimeSales <- measureOverTime

scaledControlSales <-
  measureOverTimeSales[
    STORE_NBR == control_store
  ][,
    controlSales := totSales * scalingFactorForControlSales
  ]
percentageDiff <- merge(
  scaledControlSales[, .(YEARMONTH, controlSales)],
  measureOverTimeSales[
    STORE_NBR == trial_store,
    .(YEARMONTH, totSales)
  ],
  by = "YEARMONTH"
)[,
  percentageDiff := (totSales - controlSales) / controlSales
]
stdDev <- sd(
  percentageDiff[
    YEARMONTH < 201902,
    percentageDiff
  ]
)
degreesOfFreedom <- 7
percentageDiff[,tValue := percentageDiff/stdDev]
scalingFactorForControlCust <-
  preTrialMeasures[
    STORE_NBR == trial_store & YEARMONTH < 201902,
    sum(nCustomers)
  ] /
  preTrialMeasures[
    STORE_NBR == control_store & YEARMONTH < 201902,
    sum(nCustomers)
  ]
measureOverTimeCusts <- measureOverTime

scaledControlCustomers <-
  measureOverTimeCusts[
    STORE_NBR == control_store
  ][,
    controlCustomers := nCustomers * scalingFactorForControlCust
  ]
scaledControlCustomers[, Store_type := "Control"]
percentageDiffCust <- merge(
  scaledControlCustomers[, .(YEARMONTH, controlCustomers)],
  measureOverTimeCusts[
    STORE_NBR == trial_store,
    .(YEARMONTH, nCustomers)
  ],
  by = "YEARMONTH"
)[,
  percentageDiff := (nCustomers - controlCustomers) / controlCustomers
]
stdDevCust <- sd(
  percentageDiffCust[
    YEARMONTH < 201902,
    percentageDiff
  ]
)
percentageDiffCust[
  , tValue := percentageDiff / stdDevCust
]  
measureOverTimeSales <- measureOverTime

scalingFactorForControlSales <- 
  preTrialMeasures[STORE_NBR == 77, sum(totSales)] /
  preTrialMeasures[STORE_NBR == 233, sum(totSales)]
scaledControlSales <- measureOverTimeSales[
  STORE_NBR == 233
][,
  controlSales := totSales * scalingFactorForControlSales
]
percentageDiff <- merge(
  scaledControlSales[, .(YEARMONTH, controlSales)],
  measureOverTimeSales[
    STORE_NBR == 77,
    .(YEARMONTH, totSales)
  ],
  by = "YEARMONTH"
)

percentageDiff[, percentageDiff :=
                 (totSales - controlSales) / controlSales]
stdDev <- sd(
  percentageDiff[
    YEARMONTH < 201902,
    percentageDiff
  ]
)

percentageDiff[, tValue := percentageDiff / stdDev]
pastSales <- measureOverTime[, Store_type :=
                               ifelse(STORE_NBR == 77, "Trial",
                                      ifelse(STORE_NBR == 233, "Control", "Other stores"))]
pastSales <- pastSales[
  , totSales := mean(totSales),
  by = c("YEARMONTH","Store_type")]
pastSales <- pastSales[
  , TransactionMonth :=
    as.Date(
      paste(YEARMONTH %/% 100,
            YEARMONTH %% 100,
            1,
            sep = "-"),
      "%Y-%m-%d"
    )]
pastSales <- pastSales[
  YEARMONTH < 201903
]
ggplot(
  pastSales,
  aes(TransactionMonth,
      totSales,
      color = Store_type)
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Total sales",
    title = "Total sales by month"
  )
measureOverTimeCusts <- measureOverTime
pastCustomers <- measureOverTimeCusts[
  , Store_type := ifelse(
    STORE_NBR == trial_store,
    "Trial",
    ifelse(STORE_NBR == control_store,
           "Control",
           "Other stores"))
]
pastCustomers <- pastCustomers[
  , nCusts := mean(nCustomers),
  by = c("YEARMONTH","Store_type")
]
pastCustomers <- pastCustomers[
  , TransactionMonth :=
    as.Date(
      paste(
        YEARMONTH %/% 100,
        YEARMONTH %% 100,
        1,
        sep = "-"
      ),
      "%Y-%m-%d"
    )
]
ggplot(
  pastCustomers[YEARMONTH < 201903],
  aes(
    TransactionMonth,
    nCusts,
    color = Store_type
  )
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Customers",
    title = "Customers by month"
  )
ggplot(
  pastCustomers[YEARMONTH < 201903],
  aes(TransactionMonth, nCusts, color = Store_type)
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Customers",
    title = "Customers by month"
  )
trial_store <- 86
corr_nSales <- calculateCorrelation(preTrialMeasures, quote(totSales), trial_store)
corr_nCustomers <- calculateCorrelation(preTrialMeasures, quote(nCustomers), trial_store)
magnitude_nSales <- calculateMagnitudeDistance(preTrialMeasures, quote(totSales), trial_store)
magnitude_nCustomers <- calculateMagnitudeDistance(preTrialMeasures, quote(nCustomers), trial_store)
corr_weight <- 0.5

score_nSales <- merge(
  corr_nSales,
  magnitude_nSales,
  by = c("Store1","Store2")
)

score_nSales[, scoreNSales :=
               corr_weight * corr_measure +
               (1 - corr_weight) * mag_measure]
score_nCustomers <- merge(
  corr_nCustomers,
  magnitude_nCustomers,
  by = c("Store1","Store2")
)

score_nCustomers[, scoreNCust :=
                   corr_weight * corr_measure +
                   (1 - corr_weight) * mag_measure]
score_Control <- merge(
  score_nSales,
  score_nCustomers,
  by = c("Store1","Store2")
)

score_Control[, finalControlScore :=
                scoreNSales * 0.5 +
                scoreNCust * 0.5]

control_store <- score_Control[
  Store1 == trial_store
][order(-finalControlScore)][2, Store2]

control_store
trial_store <- 86
corr_nSales <- calculateCorrelation(
  preTrialMeasures,
  quote(totSales),
  trial_store
)
corr_nCustomers <- calculateCorrelation(
  preTrialMeasures,
  quote(nCustomers),
  trial_store
)
magnitude_nSales <- calculateMagnitudeDistance(
  preTrialMeasures,
  quote(totSales),
  trial_store
)
magnitude_nCustomers <- calculateMagnitudeDistance(
  preTrialMeasures,
  quote(nCustomers),
  trial_store
)
corr_weight <- 0.5

score_nSales <- merge(
  corr_nSales,
  magnitude_nSales,
  by = c("Store1","Store2")
)

score_nSales[, scoreNSales :=
               corr_weight * corr_measure +
               (1 - corr_weight) * mag_measure]
score_nCustomers <- merge(
  corr_nCustomers,
  magnitude_nCustomers,
  by = c("Store1","Store2")
)

score_nCustomers[, scoreNCust :=
                   corr_weight * corr_measure +
                   (1 - corr_weight) * mag_measure]
score_Control <- merge(
  score_nSales,
  score_nCustomers,
  by = c("Store1","Store2")
)

score_Control[, finalControlScore :=
                scoreNSales * 0.5 +
                scoreNCust * 0.5]

control_store <- score_Control[
  Store1 == trial_store
][order(-finalControlScore)][2, Store2]

control_store
pastSales <- measureOverTime[
  , Store_type := ifelse(
    STORE_NBR == 86,
    "Trial",
    ifelse(
      STORE_NBR == 155,
      "Control",
      "Other stores"))
]
pastSales <- pastSales[
  , totSales := mean(totSales),
  by = c("YEARMONTH","Store_type")
]
pastSales <- pastSales[
  , TransactionMonth :=
    as.Date(
      paste(
        YEARMONTH %/% 100,
        YEARMONTH %% 100,
        1,
        sep = "-"
      ),
      "%Y-%m-%d"
    )
]
pastSales <- pastSales[
  YEARMONTH < 201903
]
ggplot(
  pastSales,
  aes(
    TransactionMonth,
    totSales,
    color = Store_type
  )
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Total sales",
    title = "Store 86 Sales Comparison"
  )
trial_store <- 88
corr_nSales <- calculateCorrelation(preTrialMeasures, quote(totSales), trial_store)
corr_nCustomers <- calculateCorrelation(preTrialMeasures, quote(nCustomers), trial_store)
magnitude_nSales <- calculateMagnitudeDistance(preTrialMeasures, quote(totSales), trial_store)
magnitude_nCustomers <- calculateMagnitudeDistance(preTrialMeasures, quote(nCustomers), trial_store)
trial_store = 86
control_store = 155
measureOverTimeSales <- measureOverTime
pastSales <- measureOverTimeSales[,Store_type := ifelse(STORE_NBR == 86, "Trial", ifelse(STORE_NBR == 155, "Control", "other stores"))]
pastSales <- pastSales[,totSales := mean(totSales), by = c("YEARMONTH","Store_type")]
pastSales <- pastSales[, TransactionMonth := as.Date(paste(YEARMONTH %/% 100, YEARMONTH %% 100, 1, sep="-"), "%Y-%m-%d")]
pastSales <- pastSales[YEARMONTH < 201903]
ggplot(pastSales, aes(TransactionMonth, totSales, color = Store_type)) + geom_line() + labs(x = "Month of operation", y = "Total sales", title = "Store 86 Sales Comparison")
measureOverTimeCusts <- measureOverTime
pastCustomers <- measureOverTimeCusts[
  , Store_type := ifelse(
    STORE_NBR == 86,
    "Trial",
    ifelse(STORE_NBR == 155,
           "Control",
           "Other stores"))
]
pastCustomers <- pastCustomers[
  , nCusts := mean(nCustomers),
  by = c("YEARMONTH","Store_type")
]
pastCustomers <- pastCustomers[
  , TransactionMonth :=
    as.Date(
      paste(
        YEARMONTH %/% 100,
        YEARMONTH %% 100,
        1,
        sep="-"),
      "%Y-%m-%d"
    )
]
ggplot(
  pastCustomers[YEARMONTH < 201903],
  aes(TransactionMonth, nCusts, color = Store_type)
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Customers",
    title = "Store 86 Customer Comparison"
  )
trial_store <- 88
corr_nSales <- calculateCorrelation(
  preTrialMeasures,
  quote(totSales),
  trial_store
)

corr_nCustomers <- calculateCorrelation(
  preTrialMeasures,
  quote(nCustomers),
  trial_store
)
magnitude_nSales <- calculateMagnitudeDistance(
  preTrialMeasures,
  quote(totSales),
  trial_store
)

magnitude_nCustomers <- calculateMagnitudeDistance(
  preTrialMeasures,
  quote(nCustomers),
  trial_store
)
corr_weight <- 0.5

score_nSales <- merge(
  corr_nSales,
  magnitude_nSales,
  by = c("Store1","Store2")
)

score_nSales[, scoreNSales :=
               corr_weight * corr_measure +
               (1 - corr_weight) * mag_measure]
score_nCustomers <- merge(
  corr_nCustomers,
  magnitude_nCustomers,
  by = c("Store1","Store2")
)

score_nCustomers[, scoreNCust :=
                   corr_weight * corr_measure +
                   (1 - corr_weight) * mag_measure]
score_Control <- merge(
  score_nSales,
  score_nCustomers,
  by = c("Store1","Store2")
)

score_Control[, finalControlScore :=
                scoreNSales * 0.5 +
                scoreNCust * 0.5]
score_Control[, scoreNSales := 0.5 * corr_measure.x + 0.5 * mag_measure.x]
score_Control[, finalControlScore := 0.5 * scoreNSales + 0.5 * scoreNCust]
trial_store <- 88
score_Control_trial <- score_Control[
  score_Control$Store1 == trial_store & score_Control$Store2 != trial_store,
]
control_store <- score_Control_trial[
  order(-score_Control_trial$finalControlScore),
][1, "Store2"]
names(data)
measureOverTimeSales <- measureOverTime

pastSales <- measureOverTimeSales[
  , Store_type := ifelse(
    STORE_NBR == trial_store,
    "Trial",
    ifelse(STORE_NBR == control_store,
           "Control",
           "Other Stores")
  )
][
  , totSales := mean(totSales),
  by = c("YEARMONTH","Store_type")
][
  , TransactionMonth := as.Date(
    paste(YEARMONTH %/% 100,
          YEARMONTH %% 100,
          1,
          sep = "-")
  )
][YEARMONTH < 201903]
ggplot(
  pastSales,
  aes(TransactionMonth,
      totSales,
      color = Store_type)
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Total Sales",
    title = "Store 88 Sales Comparison"
  )
measureOverTimeCusts <- measureOverTime

pastCustomers <- measureOverTimeCusts[
  , Store_type := ifelse(
    STORE_NBR == trial_store,
    "Trial",
    ifelse(STORE_NBR == control_store,
           "Control",
           "Other Stores")
  )
][
  , nCustomers := mean(nCustomers),
  by = c("YEARMONTH","Store_type")
][
  , TransactionMonth := as.Date(
    paste(YEARMONTH %/% 100,
          YEARMONTH %% 100,
          1,
          sep="-")
  )
][YEARMONTH < 201903]
ggplot(
  pastCustomers,
  aes(TransactionMonth,
      nCustomers,
      color = Store_type)
) +
  geom_line() +
  labs(
    x = "Month of operation",
    y = "Customers",
    title = "Store 88 Customer Comparison"
  )
trial_store <- 88
control_store <- 237
scalingFactorForControlSales <-
  preTrialMeasures[
    STORE_NBR == trial_store &
      YEARMONTH < 201902,
    sum(totSales)
  ] /
  preTrialMeasures[
    STORE_NBR == control_store &
      YEARMONTH < 201902,
    sum(totSales)
measureOverTimeSales <- measureOverTime
    
scaledControlSales <-
measureOverTimeSales[
STORE_NBR == control_store
][,
controlSales := totSales *
          scalingFactorForControlSales
      ]
percentageDiff <- merge(
  measureOverTimeSales[STORE_NBR == trial_store,
                       .(YEARMONTH, totSales)],
  scaledControlSales[,
                     .(YEARMONTH, controlSales)],
  by = "YEARMONTH"
)
percentageDiff[, percentageDiff :=
                 (totSales - controlSales) /
                 controlSales]
stdDev <- sd(percentageDiff[YEARMONTH < 201902, percentageDiff])
degreesOfFreedom <- 7
percentageDiff[, tValue := (percentageDiff - 0)/stdDev]
percentageDiff[, TransactionMonth :=
                 as.Date(
                   paste(
                     YEARMONTH %/% 100,
                     YEARMONTH %% 100,
                     1,
                     sep = "-"
                   ),
                   "%Y-%m-%d"
                 )]

