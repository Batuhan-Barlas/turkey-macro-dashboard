# BRSA USD-million daily bulletin; preserve actual publication dates.
update_bddk_deposits <- function(path = 'inputs/bddk_USD.csv') {
  d <- read.csv(path, fileEncoding = 'UTF-8-BOM', stringsAsFactors = FALSE,
                colClasses = 'character', check.names = FALSE)
  stopifnot(all(c('Tarih','Bolum','Kalem','YP','TOPLAM') %in% names(d)))
  items <- c('Vadeli Mevduat', 'Vadesiz Mevduat')
  d <- d[d$Bolum == 'PASİFLER' & d$Kalem %in% items, ]
  d$date <- as.Date(d$Tarih, format = '%d/%m/%Y')
  stopifnot(nrow(d) > 0, !anyNA(d$date), !anyDuplicated(d[c('date','Kalem')]))
  for (nm in c('YP','TOPLAM')) d[[nm]] <- as.numeric(d[[nm]])
  stopifnot(all(is.finite(d$YP)), all(is.finite(d$TOPLAM)),
            all(d$YP >= 0 & d$YP <= d$TOPLAM & d$TOPLAM > 0))
  a <- d[d$Kalem == items[1], ]
  b <- d[d$Kalem == items[2], ]
  stopifnot(setequal(a$date,b$date))
  a <- a[order(a$date), ]; b <- b[order(b$date), ]
  stopifnot(identical(a$date,b$date))
  src <- 'BRSA (BDDK Daily Bulletin)'
  add('FX_TIME_DEPOSITS',a$date,a$YP/1000,'FX time deposits','INTEREST_RATES','Diaria','USD bn',src,'Vadeli Mevduat YP; USD million divided by 1000')
  add('FX_DEMAND_DEPOSITS',b$date,b$YP/1000,'FX demand deposits','INTEREST_RATES','Diaria','USD bn',src,'Vadesiz Mevduat YP; USD million divided by 1000')
  ratio <- 100*(a$YP+b$YP)/(a$TOPLAM+b$TOPLAM)
  # Trailing 14 calendar days, using available bulletin observations only.
  ma14 <- vapply(seq_along(a$date), function(i) {
    start <- a$date[i] - 13L
    if (start < a$date[1]) return(NA_real_)
    mean(ratio[a$date >= start & a$date <= a$date[i]])
  }, numeric(1))
  add('DEPOSIT_DOLLARIZATION',a$date,ma14,'Deposit dollarization rate (14-day MA)','INTEREST_RATES','Diaria','%',src,'Trailing 14 calendar day mean of 100 * (time YP + demand YP) / (time TOPLAM + demand TOPLAM), USD basis; available bulletin dates only; full calendar windows')
  message('BRSA deposits: ', nrow(a), ' dates, latest ', max(a$date))
}
