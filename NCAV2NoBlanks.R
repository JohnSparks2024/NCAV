# ==============================================================================
# PART 1 OF 3: DATA LOADING, POINT-IN-TIME NCAV & ROLLING METRICS (FIXED)
# ==============================================================================
library(data.table);library(dplyr)
library(lubridate) ;library(quantmod);library(xts)
library(slider)    ;library(qs2)     ;library(PerformanceAnalytics)
rm(list = ls());try(dev.off(dev.list()["RStudioGD"]), silent = TRUE); try(dev.off(), silent = TRUE); cat("\014")
dataDir <- "C:/StockData/Sharadar/Download20251231Full"
# 1. Domestic Common Stock filter
tickersMeta <- as.data.table(qd_read(file.path(dataDir, "Tickers.qdata")))[
  table == "SF1", .(category = dplyr::first(category)), by = ticker
]
domesticTickers <- tickersMeta[category == "Domestic Common Stock", ticker]
Reports <- qd_read(file.path(dataDir, "Reports.qdata"))
Prices  <- qd_read(file.path(dataDir, "Prices.qdata"))
# 2. Fetch S&P 500 TR & Treasury Benchmarks
getSymbols(c("^SP500TR", "IEF", "SHY", "^IRX"), from = "1998-01-01", to = "2025-12-31", auto.assign = TRUE)
spDt  <- data.table(date = as.Date(index(SP500TR)), spClose   = as.numeric(Ad(SP500TR)))
iefDt <- data.table(date = as.Date(index(IEF)),     iefClose  = as.numeric(Ad(IEF)))
shyDt <- data.table(date = as.Date(index(SHY)),     shyClose  = as.numeric(Ad(SHY)))
irxDt <- data.table(date = as.Date(index(IRX)),     tbillRate = as.numeric(Cl(IRX)) / 100)
irxDt[, tbillRate := nafill(tbillRate, type = "locf")]
setkey(spDt, date); setkey(iefDt, date); setkey(shyDt, date); setkey(irxDt, date)
validBomDates <- sort(spDt[, .(firstDay = min(date)), by = .(year(date), month(date))]$firstDay)
bomCalendar <- data.table(
  monthStart = validBomDates[-length(validBomDates)],
  monthEnd   = validBomDates[-1]
)
# 3. Point-in-Time Fundamentals & NCAV (ART) — NO 2099-12-31 carry-over on stale filings
ARTs <- Reports %>%
  filter(dimension == "ART", ticker %in% domesticTickers) %>%
  arrange(ticker, datekey) %>%
  group_by(ticker) %>%
  mutate(
    datekey     = as.Date(datekey),
    Nextdatekey = lead(datekey, n = 1)
  ) %>%
  ungroup()
ncavDt <- ARTs %>%
  select(ticker, datekey, Nextdatekey, assetsc, liabilitiesc, liabilities, equity,
         bvps, sharesbas, sharefactor, marketcap, netinc, ncfo, fcf, debt) %>%
  mutate(
    commonEquity     = bvps * sharesbas * sharefactor,
    impliedPrefstock = coalesce(pmax(equity - commonEquity, 0), 0),
    ncav             = assetsc - liabilities - impliedPrefstock,
    ncavps           = ncav / sharesbas
  ) %>%
  as.data.table()
setkey(ncavDt, ticker, datekey)
# 4. Per-Ticker Daily Rolling Metrics (ATH, 52W Low, 100-Day SMA)
candidateTickers <- unique(ncavDt[!is.na(ncavps) & ncavps > 0, ticker])
domPrices <- Prices %>%
  filter(ticker %in% candidateTickers, !is.na(date), !is.na(high), !is.na(low), !is.na(closeunadj)) %>%
  mutate(date = as.Date(date)) %>%
  arrange(ticker, date) %>%
  group_by(ticker) %>%
  mutate(
    HighAT = cummax(high),
    Low52W = slide_index_dbl(low, date, min, na.rm = TRUE, .before = 365),
    sma100 = slide_dbl(closeunadj, mean, na.rm = TRUE, .before = 99, .complete = TRUE)
  ) %>%
  ungroup() %>%
  as.data.table()

domBom <- domPrices[date %in% validBomDates]
cat("Part 1 complete. domBom rows:", nrow(domBom), "\n")
# ==============================================================================
# PART 2 OF 3: BOM VALUATION PANEL, ENTRY FLAGS & EXIT ENGINE (SPLIT-CONSISTENT)
# Save as: C:/StockData/Sharadar/Part2_BacktestEngine.R
# ==============================================================================
# 1. Monthly Valuation Panel for Exit Checks (uses split-adjusted 'close' to match 'ncavps')
domBomPanel <- domBom[, .(ticker, evalDate = date, closeadj, close)]
setkey(domBomPanel, ticker, evalDate)

domNcavLookup <- ncavDt[
  domBomPanel[, .(ticker, evalDate)],
  on = .(ticker, datekey <= evalDate, Nextdatekey > evalDate),
  .(ticker, evalDate = i.evalDate, evalNcavps = x.ncavps)
]
domNcavLookup <- unique(domNcavLookup, by = c("ticker", "evalDate"))
setkey(domNcavLookup, ticker, evalDate)
domBomPanel <- domNcavLookup[domBomPanel, on = .(ticker, evalDate)]
domBomPanel[, evalNcavps := nafill(evalNcavps, type = "locf"), by = ticker]
domBomPanel[, spEval     := spDt[.SD, on = .(date = evalDate), roll = TRUE, x.spClose]]
domLastBom <- domBomPanel[, .(lastBomDate = max(evalDate)), by = ticker]
domBomReturns <- domBomPanel[, .(ticker, date = evalDate, closeadj)]
setorder(domBomReturns, ticker, date)
domBomReturns[, nextCloseAdj := shift(closeadj, n = 1, type = "lead"), by = ticker]
setkey(domBomReturns, ticker, date)
# 2. Merge BOM Entries with Point-in-Time Financials & Split-Consistent Entry Flags
domMerged <- ncavDt[
  domBom,
  on = .(ticker, datekey <= date, Nextdatekey > date),
  .(
    ticker, buyDate = i.date, buyCloseAdj = i.closeadj, buyClose = i.close,
    buyCloseUnadj = i.closeunadj, entryDollarVol = i.closeunadj * i.volume,
    HighAT = i.HighAT, Low52W = i.Low52W, sma100 = i.sma100,
    buyNcavps = x.ncavps, assetsc = x.assetsc, liabilitiesc = x.liabilitiesc,
    equity = x.equity, netinc = x.netinc, ncfo = x.ncfo, fcf = x.fcf, debt = x.debt
  ),
  nomatch = NULL
]
domMerged <- unique(domMerged, by = c("ticker", "buyDate"))
# Note: Compare split-adjusted 'buyClose' against split-adjusted 'buyNcavps', 'HighAT', 'Low52W', 'sma100'
# While using unadjusted 'buyCloseUnadj >= 1' and 'entryDollarVol >= 100000' for actual historical tradability
domMerged[, `:=`(
  isGraham067        = !is.na(buyNcavps) & buyNcavps > 0 & (buyClose < 0.67 * buyNcavps),
  isDd90             = !is.na(HighAT) & ((HighAT - buyClose) / HighAT >= 0.90),
  isLiquid           = buyCloseUnadj >= 1 & entryDollarVol >= 100000,
  isQuality          = (!is.na(netinc) & netinc > 0) | (!is.na(ncfo) & ncfo > 0),
  isNearLow10        = !is.na(Low52W) & ((buyClose - Low52W) / Low52W <= 0.10),
  isAboveSma100      = !is.na(sma100) & (buyClose > sma100),
  isSafeBalanceSheet = (!is.na(debt) & !is.na(equity) & equity > 0 & (debt / equity <= 0.50)) &
    (!is.na(assetsc) & !is.na(liabilitiesc) & liabilitiesc > 0 & (assetsc / liabilitiesc >= 2.0)),
  isPositiveFcf      = !is.na(fcf) & fcf > 0
)]
# 3. Non-Overlapping Filter & BOM Exit Engine (with 24-Month Time Stop)
keepNonOverlapping <- function(buyDates, sellDates) {
  n <- length(buyDates)
  if (n <= 1L) return(rep(TRUE, n))
  keep <- logical(n)
  keep[1L] <- TRUE
  currentSellDate <- sellDates[1L]
  for (i in 2:n) {
    if (!is.na(buyDates[i]) && !is.na(currentSellDate) && buyDates[i] > currentSellDate) {
      keep[i] <- TRUE
      currentSellDate <- sellDates[i]
    }
  }
  keep
}
buildTradeLedger <- function(subsetDt) {
  sig <- copy(subsetDt)[, .(ticker, buyDate, buyCloseAdj, buyClose, buyNcavps, entryDollarVol)]
  setorder(sig, ticker, buyDate)
  paths <- domBomPanel[
    sig,
    on = .(ticker, evalDate > buyDate),
    .(ticker, buyDate = i.buyDate, buyCloseAdj = i.buyCloseAdj, entryDollarVol = i.entryDollarVol,
      evalDate = x.evalDate, evalCloseAdj = x.closeadj, evalClose = x.close,
      evalNcavps = x.evalNcavps, spEval = x.spEval),
    nomatch = NULL
  ]
  paths[, lookbackDate := pmax(buyDate, evalDate - 365L)]
  paths[, `:=`(
    stockStartAdj = domBomPanel[.SD, on = .(ticker, evalDate = lookbackDate), roll = TRUE, x.closeadj],
    spStart       = spDt[.SD, on = .(date = lookbackDate), roll = TRUE, x.spClose]
  )]
  paths[, isExit := !is.na(evalNcavps) & evalNcavps > 0 & (evalClose > evalNcavps) &
          (((evalCloseAdj / stockStartAdj) - 1) < pmax((spEval / spStart) - 1, 0))]
  exits <- paths[isExit == TRUE, .(
    sellDate = min(evalDate), sellPriceAdj = evalCloseAdj[which.min(evalDate)],
    exitReason = "BOM Above NCAV & Trailed Hurdle"
  ), by = .(ticker, buyDate)]
  ledger <- exits[sig, on = .(ticker, buyDate)]
  ledger <- domLastBom[ledger, on = .(ticker)]
  miss <- is.na(ledger$sellDate)
  ledger[miss, `:=`(sellDate = lastBomDate, exitReason = fifelse(lastBomDate < as.Date("2025-12-01"), "Delisted / Final BOM", "Still Open at End"))]
  ledger[miss, sellPriceAdj := domBomPanel[.SD, on = .(ticker, evalDate = sellDate), x.closeadj]]
  ledger[, `:=`(maxExit = buyDate + 730L, capBom = validBomDates[findInterval(buyDate + 730L, validBomDates) + 1L])]
  capMask <- !is.na(ledger$capBom) & ledger$sellDate > ledger$capBom
  ledger[capMask, `:=`(sellDate = capBom, exitReason = "24-Month Time Stop")]
  ledger[capMask, sellPriceAdj := domBomReturns[.SD, on = .(ticker, date = sellDate), x.closeadj]]
  ledger <- ledger[!is.na(sellDate) & !is.na(sellPriceAdj)]
  ledger[, `:=`(totalReturn = (sellPriceAdj / buyCloseAdj) - 1, holdingDays = as.integer(sellDate - buyDate), maxExit = NULL, capBom = NULL)]
  setorder(ledger, ticker, buyDate)
  ledger[ledger[, keepNonOverlapping(buyDate, sellDate), by = ticker]$V1]
}
cat("Part 2 complete (split-consistent). domMerged rows:", nrow(domMerged), "\n")
# ==============================================================================
# PART 3 OF 3: PORTFOLIO SIMULATOR & 6-VARIANT SAFETY COMPARISON
# Save as: C:/StockData/Sharadar/Part3_Evaluation.R
# ==============================================================================
simulatePortfolio <- function(tradesDt, calendarDt, returnsDt, spTable, maxSlots = 20L, reserveType = "SP500") {
  nMonths <- nrow(calendarDt)
  reserveVal <- 1.0
  holdings <- data.table(
    ticker = character(), buyDate = as.Date(character()), sellDate = as.Date(character()),
    sellPriceAdj = numeric(), currentValue = numeric()
  )
  results <- vector("list", nMonths)
  for (m in seq_len(nMonths)) {
    mStart <- calendarDt$monthStart[m]
    mEnd   <- calendarDt$monthEnd[m]
    openSlots <- maxSlots - nrow(holdings)
    if (openSlots > 0L && reserveVal > 0) {
      newSignals <- tradesDt[buyDate == mStart]
      if (nrow(newSignals) > 0L) {
        if (nrow(newSignals) > openSlots) {
          setorder(newSignals, -entryDollarVol)
          newSignals <- newSignals[1:openSlots]
        }
        allocPerTrade <- reserveVal / openSlots
        reserveVal <- reserveVal - allocPerTrade * nrow(newSignals)
        holdings <- rbind(holdings, newSignals[, .(
          ticker, buyDate, sellDate, sellPriceAdj, currentValue = allocPerTrade
        )])
      }
    }
    resRet <- 0
    if (reserveType == "SP500") {
      s0 <- spTable[.(mStart), roll = TRUE, spClose][1]
      s1 <- spTable[.(mEnd),   roll = TRUE, spClose][1]
      if (!is.na(s0) && !is.na(s1) && s0 > 0) resRet <- (s1 / s0) - 1
    } else if (reserveType == "TBILL") {
      if (mStart >= as.Date("2002-08-01")) {
        b0 <- shyDt[.(mStart), roll = TRUE, shyClose][1]
        b1 <- shyDt[.(mEnd),   roll = TRUE, shyClose][1]
        if (!is.na(b0) && !is.na(b1) && b0 > 0) resRet <- (b1 / b0) - 1
      } else {
        rAnn <- irxDt[.(mStart), roll = TRUE, tbillRate][1]
        if (!is.na(rAnn)) resRet <- (1 + rAnn)^(1/12) - 1
      }
    } else if (reserveType == "BOND_IEF") {
      if (mStart >= as.Date("2002-08-01")) {
        b0 <- iefDt[.(mStart), roll = TRUE, iefClose][1]
        b1 <- iefDt[.(mEnd),   roll = TRUE, iefClose][1]
        if (!is.na(b0) && !is.na(b1) && b0 > 0) resRet <- (b1 / b0) - 1
      } else {
        rAnn <- irxDt[.(mStart), roll = TRUE, tbillRate][1]
        if (!is.na(rAnn)) resRet <- (1 + rAnn)^(1/12) - 1
      }
    }
    reserveVal <- reserveVal * (1 + resRet)
    if (nrow(holdings) > 0L) {
      holdings[, evalDate := mStart]
      holdings[, startAdj := returnsDt[.SD, on = .(ticker, date = evalDate), x.closeadj]]
      holdings[, nextAdj  := returnsDt[.SD, on = .(ticker, date = evalDate), x.nextCloseAdj]]
      holdings[, endAdj   := fifelse(sellDate <= mEnd | is.na(nextAdj), sellPriceAdj, nextAdj)]
      holdings[, mRet     := fifelse(!is.na(startAdj) & startAdj > 0, (endAdj / startAdj) - 1, 0)]
      holdings[, currentValue := currentValue * (1 + mRet)]
      holdings[, `:=`(evalDate = NULL, startAdj = NULL, nextAdj = NULL, endAdj = NULL, mRet = NULL)]
      exiting <- holdings[sellDate <= mEnd]
      if (nrow(exiting) > 0L) {
        reserveVal <- reserveVal + sum(exiting$currentValue)
        holdings   <- holdings[sellDate > mEnd]
      }
    }
    totalEquity <- reserveVal + sum(holdings$currentValue)
    results[[m]] <- data.table(
      monthStart = mStart, monthEnd = mEnd, activePositions = nrow(holdings),
      reserveWeight = round(reserveVal / totalEquity, 3), portEquity = totalEquity
    )
  }
  out <- rbindlist(results)
  out[, `:=`(
    spStart = spTable[.SD, on = .(date = monthStart), roll = TRUE, x.spClose],
    spEnd   = spTable[.SD, on = .(date = monthEnd),   roll = TRUE, x.spClose]
  )]
  out[, `:=`(
    portMonthRet = (portEquity / shift(portEquity, 1, fill = 1)) - 1,
    spMonthRet   = (spEnd / spStart) - 1,
    spEquity     = cumprod(1 + ((spEnd / spStart) - 1))
  )]
  out
}
evalVariant <- function(variantName, subsetDt, slots = 20L, reserveType = "SP500") {
  ledger <- buildTradeLedger(subsetDt)
  cf <- rbind(ledger[, .(date = buyDate, cf = -1.0)], ledger[, .(date = sellDate, cf = 1.0 + totalReturn)])
  t0 <- min(cf$date)
  cf[, yrs := as.numeric(date - t0) / 365.25]
  irr <- tryCatch(uniroot(function(r) sum(cf$cf / ((1 + r)^cf$yrs)), c(-0.99, 5.0))$root, error = function(e) NA_real_)
  sim <- simulatePortfolio(ledger, bomCalendar, domBomReturns, spDt, maxSlots = slots, reserveType = reserveType)
  yrsTotal <- as.numeric(max(sim$monthEnd) - min(sim$monthStart)) / 365.25
  data.table(
    variant       = variantName,
    trades        = nrow(ledger),
    winRatePct    = round(100 * mean(ledger$totalReturn > 0, na.rm = TRUE), 1),
    meanRetPct    = round(100 * mean(ledger$totalReturn, na.rm = TRUE), 1),
    directIrrPct  = round(100 * irr, 2),
    portCagrPct   = round(100 * (dplyr::last(sim$portEquity)^(1 / yrsTotal) - 1), 2),
    spCagrPct     = round(100 * (dplyr::last(sim$spEquity)^(1 / yrsTotal) - 1), 2),
    portMaxDD     = round(100 * min(sim$portEquity / cummax(sim$portEquity) - 1), 1),
    corrWithSp500 = round(cor(sim$portMonthRet, sim$spMonthRet, use = "complete.obs"), 3)
  )
}
variantResults <- rbind(
  evalVariant("1. Baseline (Near 52W Low <= 10%)",                domMerged[isGraham067 & isDd90 & isLiquid & isQuality & isNearLow10]),
  evalVariant("2. Drop 52W Low Rule (Any Price < 0.67x NCAV)",     domMerged[isGraham067 & isDd90 & isLiquid & isQuality]),
  evalVariant("3. Trend Filter (Close > 100-Day SMA)",             domMerged[isGraham067 & isDd90 & isLiquid & isQuality & isAboveSma100]),
  evalVariant("4. Near 52W Low + Balance Sheet (D/E<=0.5, CR>=2)", domMerged[isGraham067 & isDd90 & isLiquid & isQuality & isNearLow10 & isSafeBalanceSheet]),
  evalVariant("5. Drop 52W Low + Balance Sheet (D/E<=0.5, CR>=2)", domMerged[isGraham067 & isDd90 & isLiquid & isQuality & isSafeBalanceSheet]),
  evalVariant("6. Drop 52W Low + Positive Free Cash Flow (FCF>0)", domMerged[isGraham067 & isDd90 & isLiquid & isQuality & isPositiveFcf])
)
print(as.data.frame(variantResults), row.names = FALSE)
# 1. Build finalized 69-trade ledger (if not already in memory as baselineLedger)
baselineLedger <- buildTradeLedger(domMerged[isGraham067 & isDd90 & isLiquid & isQuality & isNearLow10])
# 2. Matched-Window Comparison on All 69 Trades (Exact [buyDate, sellDate] S&P 500 TR Return)
matched69 <- copy(baselineLedger)
matched69[, `:=`(
  spBuyClose  = spDt[.(buyDate),  roll = TRUE, spClose],
  spSellClose = spDt[.(sellDate), roll = TRUE, spClose]
)]
matched69[, `:=`(
  spMatchedReturn  = (spSellClose / spBuyClose) - 1,
  excessReturnVsSp = totalReturn - ((spSellClose / spBuyClose) - 1),
  beatSp500        = totalReturn > ((spSellClose / spBuyClose) - 1)
)]
# 3. Direct Money-Weighted IRR Comparison (Zero Cash-Parking Distortion)
t0 <- min(matched69$buyDate)
cfStock <- rbind(
  matched69[, .(date = buyDate,  cf = -1.0)],
  matched69[, .(date = sellDate, cf = 1.0 + totalReturn)]
)[, yrs := as.numeric(date - t0) / 365.25]
cfSp <- rbind(
  matched69[, .(date = buyDate,  cf = -1.0)],
  matched69[, .(date = sellDate, cf = 1.0 + spMatchedReturn)]
)[, yrs := as.numeric(date - t0) / 365.25]
irrStock <- uniroot(function(r) sum(cfStock$cf / ((1 + r)^cfStock$yrs)), c(-0.99, 5.0))$root
irrSp    <- uniroot(function(r) sum(cfSp$cf    / ((1 + r)^cfSp$yrs)),    c(-0.99, 5.0))$root
# 4. Single-Row Summary Table Combining Matched-Window Stats & Direct IRR
irrAndMatchedSummary <- matched69 %>%
  dplyr::summarise(
    trades                = dplyr::n(),
    medianHoldingDays     = median(holdingDays, na.rm = TRUE),
    winRatePct            = round(100 * mean(totalReturn > 0, na.rm = TRUE), 1),
    pctBeatSp500          = round(100 * mean(beatSp500, na.rm = TRUE), 1),
    meanStockReturnPct    = round(100 * mean(totalReturn, na.rm = TRUE), 2),
    meanSpMatchedRetPct   = round(100 * mean(spMatchedReturn, na.rm = TRUE), 2),
    meanAlphaPerTradePct  = round(100 * mean(excessReturnVsSp, na.rm = TRUE), 2),
    medianStockReturnPct  = round(100 * median(totalReturn, na.rm = TRUE), 2),
    medianSpMatchedRetPct = round(100 * median(spMatchedReturn, na.rm = TRUE), 2),
    directStockIrrPct     = round(100 * irrStock, 2),
    matchedSpIrrPct       = round(100 * irrSp, 2),
    netIrrAlphaPct        = round(100 * (irrStock - irrSp), 2)
  )
print(as.data.frame(irrAndMatchedSummary), row.names = FALSE)
graham69Table <- baselineLedger %>%
  dplyr::mutate(
    priceToNcav     = round(buyClose / buyNcavps, 3),
    returnPct       = round(100 * totalReturn, 1),
    entryDollarVolK = round(entryDollarVol / 1000, 1)
  ) %>%
  dplyr::select(
    ticker, buyDate, sellDate, holdingDays, exitReason,
    buyClose, buyNcavps, priceToNcav, entryDollarVolK, returnPct
  ) %>%
  dplyr::arrange(buyDate, ticker)
print(as.data.frame(graham69Table), row.names = FALSE)
# Ensure baselineLedger (69 trades) is in memory
baselineLedger <- buildTradeLedger(domMerged[isGraham067 & isDd90 & isLiquid & isQuality & isNearLow10])
# Sweep slot counts from concentrated (5 slots = 20%/pos) to wide (30 slots = 3.3%/pos)
slotSensitivity69 <- lapply(c(5L, 8L, 10L, 12L, 15L, 20L, 25L, 30L), function(s) {
  sim <- simulatePortfolio(baselineLedger, bomCalendar, domBomReturns, spDt, maxSlots = s, reserveType = "SP500")
  yrs <- as.numeric(max(sim$monthEnd) - min(sim$monthStart)) / 365.25
  cagr   <- dplyr::last(sim$portEquity)^(1 / yrs) - 1
  annVol <- sd(sim$portMonthRet, na.rm = TRUE) * sqrt(12)
  data.table(
    maxSlots      = s,
    initWeightPct = round(100 / s, 1),
    avgPosHeld    = round(mean(sim$activePositions), 1),
    maxPosHeld    = max(sim$activePositions),
    avgSpResPct   = round(100 * mean(sim$reserveWeight), 1),
    portGrowth    = round(dplyr::last(sim$portEquity), 2),
    spGrowth      = round(dplyr::last(sim$spEquity), 2),
    portCagrPct   = round(100 * cagr, 2),
    spCagrPct     = round(100 * (dplyr::last(sim$spEquity)^(1 / yrs) - 1), 2),
    annVolPct     = round(100 * annVol, 1),
    returnToVol   = round(cagr / annVol, 2),
    portMaxDD     = round(100 * min(sim$portEquity / cummax(sim$portEquity) - 1), 1),
    spMaxDD       = round(100 * min(sim$spEquity / cummax(sim$spEquity) - 1), 1)
  )
}) %>% rbindlist()
print(as.data.frame(slotSensitivity69), row.names = FALSE)
# ==============================================================================
# PART 4 OF 4: PERFORMANCEANALYTICS TEAR SHEET (20-SLOT SP500 RESERVE)
# ==============================================================================
# 1. Run 20-Slot Simulation on Finalized 69-Trade Ledger
baselineLedger <- buildTradeLedger(domMerged[isGraham067 & isDd90 & isLiquid & isQuality & isNearLow10])
sim20Sp <- simulatePortfolio(baselineLedger, bomCalendar, domBomReturns, spDt, maxSlots = 20L, reserveType = "SP500")
# 2. Compute Monthly Risk-Free Rate (Rf) from SHY (2002+) / ^IRX (1998-2002)
rfMonthly <- sapply(seq_len(nrow(sim20Sp)), function(i) {
  m0 <- sim20Sp$monthStart[i]; m1 <- sim20Sp$monthEnd[i]
  if (m0 >= as.Date("2002-08-01")) {
    b0 <- shyDt[.(m0), roll = TRUE, shyClose][1]
    b1 <- shyDt[.(m1), roll = TRUE, shyClose][1]
    if (!is.na(b0) && !is.na(b1) && b0 > 0) return((b1 / b0) - 1)
  }
  rAnn <- irxDt[.(m0), roll = TRUE, tbillRate][1]
  ifelse(!is.na(rAnn), (1 + rAnn)^(1/12) - 1, 0)
})
# 3. Assemble xts Return Matrix Indexed by monthEnd
returnsXts <- xts(
  x = cbind(
    Graham_20Slot_SP500 = sim20Sp$portMonthRet,
    SP500_TR            = sim20Sp$spMonthRet,
    RiskFree_TBill      = rfMonthly
  ),
  order.by = as.Date(sim20Sp$monthEnd)
)
strategyCols <- c("Graham_20Slot_SP500", "SP500_TR")
# 4. Generate 3-Panel PerformanceAnalytics Tear Sheet Plot (Top panel starts at $1.00)
charts.PerformanceSummary(
  returnsXts[, strategyCols],
  wealth.index = TRUE,
  main         = "Graham 0.67x Net-Net (20-Slot) vs. S&P 500 TR (1998 - 2025)",
  colorset     = c("#1f77b4", "#7f7f7f"),
  lwd          = 2
)
charts.PerformanceSummary(
  returnsXts[, c("Graham_20Slot_SP500", "SP500_TR")],
  wealth.index = TRUE,
  ylog         = TRUE,
  main         = "Graham 0.67x Net-Net (20-Slot) vs. S&P 500 TR — Log Scale (1998 - 2025)",
  colorset     = c("#1f77b4", "#7f7f7f"),
  lwd          = 2
)
# 5. Print Key PerformanceAnalytics Tables
cat("\n=== 1. ANNUALIZED RETURN, VOLATILITY & SHARPE RATIO ===\n")
print(table.AnnualizedReturns(returnsXts[, strategyCols], Rf = returnsXts[, "RiskFree_TBill"]))
cat("\n=== 2. DOWNSIDE RISK, SORTINO & MAX DRAWDOWN ===\n")
print(table.DownsideRisk(returnsXts[, strategyCols], Rf = returnsXts[, "RiskFree_TBill"]))
cat("\n=== 3. CAPM ALPHA, BETA & INFORMATION RATIO VS. S&P 500 TR ===\n")
print(table.CAPM(
  Ra = returnsXts[, "Graham_20Slot_SP500"],
  Rb = returnsXts[, "SP500_TR"],
  Rf = returnsXts[, "RiskFree_TBill"]
))
cat("\n=== 4. CALENDAR YEAR RETURNS (%) ===\n")
print(table.CalendarReturns(returnsXts[, strategyCols]))
# 1. Portfolio Simulator with Round-Trip Slippage / Spread Cost Parameter
simulateWithCosts <- function(tradesDt, calendarDt, returnsDt, spTable, maxSlots = 20L, roundTripCost = 0.0) {
  halfCost <- roundTripCost / 2
  nMonths <- nrow(calendarDt)
  reserveVal <- 1.0
  holdings <- data.table(
    ticker = character(), buyDate = as.Date(character()), sellDate = as.Date(character()),
    sellPriceAdj = numeric(), currentValue = numeric()
  )
  results <- vector("list", nMonths)
  for (m in seq_len(nMonths)) {
    mStart <- calendarDt$monthStart[m]
    mEnd   <- calendarDt$monthEnd[m]
    openSlots <- maxSlots - nrow(holdings)
    if (openSlots > 0L && reserveVal > 0) {
      newSignals <- tradesDt[buyDate == mStart]
      if (nrow(newSignals) > 0L) {
        if (nrow(newSignals) > openSlots) {
          setorder(newSignals, -entryDollarVol)
          newSignals <- newSignals[1:openSlots]
        }
        allocPerTrade <- reserveVal / openSlots
        reserveVal <- reserveVal - allocPerTrade * nrow(newSignals)
        # Deduct entry half-spread immediately upon purchase
        holdings <- rbind(holdings, newSignals[, .(
          ticker, buyDate, sellDate, sellPriceAdj,
          currentValue = allocPerTrade * (1 - halfCost)
        )])
      }
    }
    s0 <- spTable[.(mStart), roll = TRUE, spClose][1]
    s1 <- spTable[.(mEnd),   roll = TRUE, spClose][1]
    if (!is.na(s0) && !is.na(s1) && s0 > 0) {
      reserveVal <- reserveVal * (s1 / s0)
    }
    if (nrow(holdings) > 0L) {
      holdings[, evalDate := mStart]
      holdings[, startAdj := returnsDt[.SD, on = .(ticker, date = evalDate), x.closeadj]]
      holdings[, nextAdj  := returnsDt[.SD, on = .(ticker, date = evalDate), x.nextCloseAdj]]
      holdings[, endAdj   := fifelse(sellDate <= mEnd | is.na(nextAdj), sellPriceAdj, nextAdj)]
      holdings[, mRet     := fifelse(!is.na(startAdj) & startAdj > 0, (endAdj / startAdj) - 1, 0)]
      holdings[, currentValue := currentValue * (1 + mRet)]
      holdings[, `:=`(evalDate = NULL, startAdj = NULL, nextAdj = NULL, endAdj = NULL, mRet = NULL)]
      exiting <- holdings[sellDate <= mEnd]
      if (nrow(exiting) > 0L) {
        # Deduct exit half-spread upon sale before rolling back into ^SP500TR reserve
        reserveVal <- reserveVal + sum(exiting$currentValue) * (1 - halfCost)
        holdings   <- holdings[sellDate > mEnd]
      }
    }
    totalEquity <- reserveVal + sum(holdings$currentValue)
    results[[m]] <- data.table(
      monthStart = mStart, monthEnd = mEnd, portEquity = totalEquity
    )
  }
  out <- rbindlist(results)
  out[, `:=`(
    spStart = spTable[.SD, on = .(date = monthStart), roll = TRUE, x.spClose],
    spEnd   = spTable[.SD, on = .(date = monthEnd),   roll = TRUE, x.spClose]
  )]
  out[, `:=`(
    portMonthRet = (portEquity / shift(portEquity, 1, fill = 1)) - 1,
    spMonthRet   = (spEnd / spStart) - 1
  )]
  out
}
# 2. Run 0%, 0.5%, and 1.0% Round-Trip Slippage Scenarios
simCost00 <- simulateWithCosts(baselineLedger, bomCalendar, domBomReturns, spDt, maxSlots = 20L, roundTripCost = 0.000)
simCost05 <- simulateWithCosts(baselineLedger, bomCalendar, domBomReturns, spDt, maxSlots = 20L, roundTripCost = 0.005)
simCost10 <- simulateWithCosts(baselineLedger, bomCalendar, domBomReturns, spDt, maxSlots = 20L, roundTripCost = 0.010)
costXts <- xts(
  x = cbind(
    Slippage_0.0pct = simCost00$portMonthRet,
    Slippage_0.5pct = simCost05$portMonthRet,
    Slippage_1.0pct = simCost10$portMonthRet,
    SP500_TR        = simCost00$spMonthRet,
    RiskFree_TBill  = rfMonthly
  ),
  order.by = as.Date(simCost00$monthEnd)
)
costCols <- c("Slippage_0.0pct", "Slippage_0.5pct", "Slippage_1.0pct", "SP500_TR")
# 3. Print PerformanceAnalytics Comparison Tables
cat("\n=== 1. ANNUALIZED RETURN, VOLATILITY & SHARPE RATIO BY SLIPPAGE TIER ===\n")
print(table.AnnualizedReturns(costXts[, costCols], Rf = costXts[, "RiskFree_TBill"]))
cat("\n=== 2. CAPM ALPHA, BETA & INFORMATION RATIO BY SLIPPAGE TIER ===\n")
print(table.CAPM(
  Ra = costXts[, c("Slippage_0.0pct", "Slippage_0.5pct", "Slippage_1.0pct")],
  Rb = costXts[, "SP500_TR"],
  Rf = costXts[, "RiskFree_TBill"]
))
cat("\n=== 3. MAXIMUM DRAWDOWN BY SLIPPAGE TIER ===\n")
print(maxDrawdown(costXts[, costCols]))
# 1. Sub-Period Out-of-Sample Split: In-Sample (1998-2011) vs. Out-of-Sample (2012-2025)
splitDates <- list(
  "1. Full Sample (1998-2025)"         = c("1998-01-01", "2025-12-31"),
  "2. Discovery / In-Sample (1998-2011)" = c("1998-01-01", "2011-12-31"),
  "3. Out-of-Sample Holdout (2012-2025)" = c("2012-01-01", "2025-12-31")
)
oosComparison <- lapply(names(splitDates), function(label) {
  dRange <- splitDates[[label]]
  subXts <- returnsXts[paste0(dRange[1], "/", dRange[2])]
  # Count trades initiated during this sub-period
  nTrades <- nrow(baselineLedger[buyDate >= as.Date(dRange[1]) & buyDate <= as.Date(dRange[2])])
  winPct  <- round(100 * mean(baselineLedger[buyDate >= as.Date(dRange[1]) & buyDate <= as.Date(dRange[2]), totalReturn] > 0), 1)
  annRet  <- Return.annualized(subXts[, "Graham_20Slot_SP500"])[1]
  spRet   <- Return.annualized(subXts[, "SP500_TR"])[1]
  sharpe  <- SharpeRatio.annualized(subXts[, "Graham_20Slot_SP500"], Rf = subXts[, "RiskFree_TBill"])[1]
  spSharpe<- SharpeRatio.annualized(subXts[, "SP500_TR"], Rf = subXts[, "RiskFree_TBill"])[1]
  alpha   <- CAPM.alpha(subXts[, "Graham_20Slot_SP500"], subXts[, "SP500_TR"], Rf = subXts[, "RiskFree_TBill"]) * 12
  maxDD   <- maxDrawdown(subXts[, "Graham_20Slot_SP500"])
  data.table(
    period         = label,
    entries        = nTrades,
    tradeWinPct    = winPct,
    portCagrPct    = round(100 * annRet, 2),
    spCagrPct      = round(100 * spRet, 2),
    excessCagrPct  = round(100 * (annRet - spRet), 2),
    portSharpe     = round(sharpe, 2),
    spSharpe       = round(spSharpe, 2),
    capmAlphaPct   = round(100 * alpha, 2),
    portMaxDD      = round(100 * maxDD, 1)
  )
}) %>% rbindlist()
cat("\n=== 1. IN-SAMPLE (1998-2011) VS. OUT-OF-SAMPLE (2012-2025) ===\n")
print(as.data.frame(oosComparison), row.names = FALSE)
# 2. Jackknife Test: Remove ALL 2008-2009 GFC Entries Completely
noGfcLedger <- baselineLedger[buyDate < as.Date("2008-01-01") | buyDate > as.Date("2009-12-31")]
simNoGfc <- simulateWithCosts(noGfcLedger, bomCalendar, domBomReturns, spDt, maxSlots = 20L, roundTripCost = 0.005)
noGfcXts <- xts(simNoGfc$portMonthRet, order.by = as.Date(simNoGfc$monthEnd))
cat("\n=== 2. JACKKNIFE TEST (EXCLUDING ALL 2008-2009 GFC ENTRIES, 0.5% SLIPPAGE) ===\n")
cat("Remaining Trades:", nrow(noGfcLedger),
    "| Win Rate:", round(100 * mean(noGfcLedger$totalReturn > 0), 1), "%",
    "| Portfolio CAGR:", round(100 * Return.annualized(noGfcXts)[1], 2), "% (vs S&P 9.17%)",
    "| Max DD:", round(100 * maxDrawdown(noGfcXts), 1), "%\n")
# 3. Parameter Neighborhood Stability (NCAV Multiple & ATH Drawdown Thresholds)
paramGrid <- CJ(ncavMult = c(0.60, 0.67, 0.75), ddMin = c(0.85, 0.90, 0.95))
neighborhoodResults <- lapply(seq_len(nrow(paramGrid)), function(i) {
  m <- paramGrid$ncavMult[i]; d <- paramGrid$ddMin[i]
  subCand <- domMerged[
    !is.na(buyNcavps) & buyNcavps > 0 & (buyClose < m * buyNcavps) &
      !is.na(HighAT) & ((HighAT - buyClose) / HighAT >= d) &
      isLiquid & isQuality & isNearLow10
  ]
  led <- buildTradeLedger(subCand)
  sim <- simulateWithCosts(led, bomCalendar, domBomReturns, spDt, maxSlots = 20L, roundTripCost = 0.005)
  pXts <- xts(sim$portMonthRet, order.by = as.Date(sim$monthEnd))
  
  data.table(
    ncavMultiple = m,
    athDrawdown  = d,
    trades       = nrow(led),
    winRatePct   = round(100 * mean(led$totalReturn > 0), 1),
    portCagrPct  = round(100 * Return.annualized(pXts)[1], 2),
    portMaxDD    = round(100 * maxDrawdown(pXts), 1)
  )
}) %>% rbindlist()
cat("\n=== 3. PARAMETER NEIGHBORHOOD STABILITY (WITH 0.5% SLIPPAGE) ===\n")
print(as.data.frame(neighborhoodResults), row.names = FALSE)