# Türkiye Macro Monitor

A dashboard for monitoring the Turkish economy through activity, labour market, inflation, external trade, balance of payments, central bank reserves and FX position, and banking and financial market indicators. The aim is to present consistent, interpretable time series from official sources in a single interface.

## Sources and methodology

Data are retrieved from [CBRT EVDS](https://evds3.tcmb.gov.tr/), the [Turkish Statistical Institute (TurkStat)](https://data.tuik.gov.tr/) and the [CBRT official interest rate decisions table](https://www.tcmb.gov.tr/wps/wcm/connect/TR/TCMB+TR/Main+Menu/Temel+Faaliyetler/Para+Politikasi/Merkez+Bankasi+Faiz+Oranlari/faiz-oranlari). TurkStat labour market data include monthly labour force participation, employment and unemployment rates, plus supplementary measures of total labour underutilisation and potential labour force and unemployment, for the population aged 15 and over.

Daily deposit stocks and dollarization are derived from the [BRSA Daily Bulletin](https://www.bddk.org.tr/BultenGunluk), using the USD-denominated tables. Dollarization is FX time plus demand deposits divided by total time plus demand deposits.

Weekly reserve measures and daily FX positions use the EVDS series and USD/TRY conversion specified in the supplied Shiny pipeline. Swap-adjusted measures subtract domestic swap positions and foreign-central-bank swaps. The supplied swap workbook provides historical observations; the latest foreign-CB swap amount is carried forward between reports. Non-international gold is valued using the [World Bank Pink Sheet](https://www.worldbank.org/en/research/commodity-markets) monthly average gold price (USD/troy ounce, CC BY 4.0), carried forward to weekly reserve dates.

Series retain their native frequency where appropriate. Annual inflation uses 12-month index changes; trend inflation is a trailing three-month average of seasonally adjusted monthly changes, not annualised. GDP contributions are estimates using prior-year same-quarter nominal shares and real growth rates, with residuals reconciling to headline growth. External trade and balance of payments include trailing 12-month totals. Overnight borrowing and lending rates are carried forward daily from their effective dates. Further details are provided in the dashboard's Sources & Method section.

## Data updates

Python appends new BRSA bulletins to the tracked USD history; R retrieves and transforms source data. CBRT EVDS and TurkStat API credentials are stored as GitHub Actions secrets (`EVDS_API_KEY` and `TUIK_API_KEY`); they are not included in the repository or published snapshot. If BRSA is unavailable, the existing history is retained. The downloader retrieves the latest bulletin only, so missed publication dates are not automatically backfilled. GitHub Actions rebuilds and validates the snapshot twice daily (approximately 09:15 and 17:15 Türkiye time) and publishes successful builds through GitHub Pages. Failed builds leave the last successful deployment available. The dashboard refresh control reloads the published snapshot rather than triggering source downloads.

[Open dashboard](https://batuhan-barlas.github.io/turkey-macro-dashboard/)
