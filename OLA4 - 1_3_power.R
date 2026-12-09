#POWER BLACK FRIDAY – WEBSCRAPING AF ALLE PRODUKTER ===========================
# install.packages(c("chromote", "jsonlite", "dplyr", "openxlsx", "logr"))
library(chromote)
library(jsonlite)
library(dplyr)
library(openxlsx)
library(logr)

#INDSTILLINGER ===============================================================
kampagne_slug  <- "blackfriday"                                   # del af URL'en
Power_url      <- paste0("https://www.power.dk/kampagne/", kampagne_slug, "/all/")
output_mappe   <- "power_output"       # her lægges Excel-filerne
historik_mappe <- "power_historik"     # her gemmes hver kørsel som .rds
pause_ms        <- 100                 # pause mellem kald i ms (vær høflig mod serveren)

dir.create(output_mappe,   showWarnings = FALSE)
dir.create(historik_mappe, showWarnings = FALSE)
tidspunkt <- Sys.time()
tidsstempel <- format(tidspunkt, "%Y-%m-%d_%H%M")

#START LOG OG BROWSER ========================================================
log_open(file_name = "power_log")
log_print(paste("Start:", tidspunkt))

options(chromote.headless = FALSE)       
browsersession_power <- ChromoteSession$new()

# Vent til siden er indlæst, så fetch() kører fra power.dk's eget domæne
side_indlaest <- browsersession_power$Page$loadEventFired(wait_ = FALSE)
browsersession_power$Page$navigate(Power_url, wait_ = FALSE)
browsersession_power$wait_for(side_indlaest)
Sys.sleep(2)

#JAVASCRIPT DER HENTER ALLE SIDER FRA API'ET =================================
# Returnerer én JSON-tekst med kampagne-ID, totalantal og alle produkter.
js_hent_alle <- r"(
(async () => {
  const sleep = ms => new Promise(r => setTimeout(r, ms));

  // 1) Find kampagne-ID ud fra kampagnens navn i URL'en
  const route = await fetch('/api/new-spa-route/kampagne/__SLUG__/').then(r => r.json());
  const cmp = route.model.campaign.campaignId;

  // 2) Ordbog, der oversætter lagerkoder til dansk ("Product.Stock.aLotLeft" -> "20+ på lager online")
  const dict = (await fetch('/api/v2/dictionary/new').then(r => r.json())).dictionary;

  // 3) Hent alle kampagnens produkter i ét kald
  const x = await fetch(`/api/v2/productlists?cmp=${cmp}&size=10000`).then(r => r.json());

  // 4) Gå produkterne igennem ét ad gangen og byg én række pr. produkt
  const nu = new Date();
  const rows = [];
  for (const p of x.products) {

    // EAN og badge findes kun på produktsiden -> hent produktets side-API
    let e = {};
    try {
      e = (await fetch('/api/new-spa-route' + p.url).then(r => r.json())).model.extendedProduct;
    } catch (fejl) {}   // fejler ét produkt, fortsætter vi med det næste

    // Badget "Begrænset antal xxx stk." kommer fra kvoten eller fra et aktivt kampagnebadge
    let badge = null;
    if (p.isLimitedQuantity) {
      badge = e.limitedQuantityStockText;
    } else if (/^Begrænset antal\s*\d/i.test(e.maxPerCustomerText) &&
               new Date(e.maxPerCustomerFrom ?? 0) <= nu &&
               new Date(e.maxPerCustomerTo ?? '2999-12-31') >= nu) {
      badge = e.maxPerCustomerText;
    }

    const kat = (p.breadcrumb || []).map(b => b.name).reverse();   // bred -> smal kategori

    rows.push({
      productId: p.productId,
      EAN: e.barcode ?? null,
      manufacturerName: p.manufacturerName,
      title: p.title,
      categoryName: p.categoryName,
      price: p.price,
      previousPrice: p.previousPrice ?? null,
      pligttekst: p.previousPriceDisclaimer ?? null,
      stockCount: p.stockCount,
      storesStockCount: p.storesStockCount,
      clickNCollectStoreCount: p.clickNCollectStoreCount,
      webStockText: dict[p.webStockTextShort] ?? p.webStockTextShort,
      canAddToCart: p.canAddToCart,
      isLimitedQuantity: p.isLimitedQuantity,
      stockLimitedRemaining: p.stockLimitedRemaining,
      begraenset_antal_tekst: badge ?? null,
      url: p.url,
      kategori_niveau1: kat[0] ?? null,
      kategori_niveau2: kat[1] ?? null,
      kategori_sti: kat.join(' > ')
    });

    await sleep(__PAUSE__);   // lille pause mellem kaldene
  }

  // 5) Send alt tilbage til R som én JSON-tekst
  return JSON.stringify({ campaignId: cmp, totalProductCount: x.totalProductCount, products: rows });
})()
)"

js_hent_alle <- js_hent_alle |>
  sub("__SLUG__",  kampagne_slug,   x = _, fixed = TRUE) |>
  sub("__PAUSE__",  pause_ms,       x = _, fixed = TRUE)

#HENT DATA ===================================================================
# tryCatch: går noget galt (fx timeout eller mistet forbindelse til Chrome),
# skrives fejlen i loggen, og browseren lukkes, før scriptet stopper.
svar <- tryCatch(
  browsersession_power$Runtime$evaluate(
    js_hent_alle,
    awaitPromise  = TRUE,
    returnByValue = TRUE,
    timeout_      = 1200         # sekunder – højst 20 minutter
  ),
  error = function(fejl) {
    log_print(paste("Fejl under hentning:", conditionMessage(fejl)))
    browsersession_power$close()
    log_close()
    stop(fejl)
  }
)

# Fejl inde i selve JavaScript-koden kommer ikke som R-fejl, men i exceptionDetails
if (!is.null(svar$exceptionDetails)) {
  log_print(svar$exceptionDetails)
  browsersession_power$close()
  log_close()
  stop("JavaScript-fejl under hentning – se loggen.")
}

#PARSE JSON TIL DATAFRAME ====================================================
# Funktionen er adskilt, så den også kan testes uden browser.
parse_power_json <- function(json_tekst) {
  raa <- fromJSON(json_tekst, simplifyDataFrame = TRUE)
  df  <- as.data.frame(raa$products, check.names = FALSE)
  attr(df, "campaignId")        <- raa$campaignId
  attr(df, "totalProductCount") <- raa$totalProductCount
  df
}

power_df <- parse_power_json(svar$result$value)
total_power <- attr(power_df, "totalProductCount")   # gemmes før dplyr fjerner attributterne

# Stop med en forståelig besked, hvis kampagnen ingen produkter har
if (nrow(power_df) == 0) {
  browsersession_power$close()
  log_close()
  stop("Kampagnen '", kampagne_slug, "' har ingen produkter. Tjek kampagne_slug.")
}
log_print(paste0("Kampagne-ID: ", attr(power_df, "campaignId"),
                 " | Hentet: ", nrow(power_df),
                 " | Power angiver i alt: ", attr(power_df, "totalProductCount")))

#KATEGORISERING (MDA / CE / SDA / TELECOM / COMPUTING) =======================
# Reglerne bruger Powers egen kategoritræ (niveau1 = bredeste kategori).
# Rækkefølgen betyder noget: de første regler "vinder". Ret frit i dem.
kategoriser_power <- function(df) {
  df |>
    mutate(Produktkategori = case_when(
      # --- Undtagelser først ---------------------------------------------
      # Kameraer (også under "Mobil og foto") og overvågningskameraer -> CE
      kategori_niveau2 %in% c("Kameraer", "Kameratilbehør") |
        categoryName == "Overvågningskameraer"                       ~ "CE",
      # Alt med hovedtelefoner/højtalere (fx også under "Computere og tablets") -> CE
      grepl("Hovedtelefoner|Højtalere", kategori_sti)                 ~ "CE",
      # Tablets og tablettilbehør -> Telecom
      kategori_niveau2 == "Tablets og tilbehør"                       ~ "Telecom",
      # Ovne er MDA, også pizzaovne under "Hus og outdoor"
      grepl("ovn", categoryName, ignore.case = TRUE) &
        !grepl("mikroovn", categoryName, ignore.case = TRUE) &
        kategori_niveau1 != "Hvidevarer"                              ~ "MDA",
      # El-løbehjul og andre personlige transportmidler -> SDA
      grepl("løbehjul|Elcykel|Elcykler|Transport", kategori_sti,
            ignore.case = TRUE)                                       ~ "SDA",
      
      # --- Hovedregler efter Powers øverste kategori ----------------------
      kategori_niveau1 == "Hvidevarer"                                ~ "MDA",
      kategori_niveau1 == "Smart Home"                                ~ "MDA",  # Philips Hue m.m.
      kategori_niveau1 == "TV og lyd"                                 ~ "CE",
      kategori_niveau1 %in% c("Køkken og madlavning",
                              "Skønhed og velvære",
                              "Hus og outdoor")                       ~ "SDA",
      kategori_niveau1 == "Mobil og foto"                             ~ "Telecom",
      kategori_niveau1 %in% c("Computere og tablets",
                              "Gaming og underholdning")              ~ "Computing",
      TRUE                                                            ~ "Ukendt – tjek"
    ))
}

#KLARGØR ENDELIG TABEL =======================================================
power_df <- power_df |>
  distinct(productId, .keep_all = TRUE) |>
  kategoriser_power() |>
  mutate(
    url        = paste0("https://www.power.dk", url),
    rabat_kr   = previousPrice - price,
    rabat_pct  = ifelse(!is.na(previousPrice) & previousPrice > 0,
                        (previousPrice - price) / previousPrice, NA_real_),
    hentet     = format(tidspunkt, "%Y-%m-%d %H:%M"),
    # Tallet fra badget "Begrænset antal 2000 stk." -> 2000 (NA hvis intet badge)
    begraenset_antal_vist = suppressWarnings(as.numeric(gsub("\\.", "",
                                                             sub("^\\D*(\\d[0-9.]*).*$", "\\1", begraenset_antal_tekst))))
  ) |>
  select(
    Produktkategori,
    EAN, manufacturerName, title, categoryName,
    price, previousPrice, pligttekst, rabat_kr, rabat_pct,
    stockCount, storesStockCount, clickNCollectStoreCount,
    webStockText, canAddToCart, stockLimitedRemaining, begraenset_antal_vist,
    url, hentet  ) |>
  arrange(Produktkategori, desc(rabat_pct))

# Kontrol: blev alle produkter hentet?
if (nrow(power_df) < total_power) {
  warning("Ikke alle produkter blev hentet – kør scriptet igen.")
}

log_print(paste("Produkter uden EAN:", sum(is.na(power_df$EAN))))
log_print(paste("Produkter med 'Begrænset antal xxx stk.' på siden:",
                sum(!is.na(power_df$begraenset_antal_vist))))
log_print(table(power_df$Produktkategori))







# Ikke længere videre -----------------------------------------------------


#SAMMENLIGN MED SIDSTE KØRSEL (OPDATERING) ===================================
find_aendringer <- function(nu, foer) {
  if (is.null(foer)) return(NULL)
  noegle <- c("EAN", "Produktkategori", "manufacturerName", "title")
  
  # Ældre historikfiler kan mangle kolonner (fx EAN fra før v2) -> tilføj som NA
  for (k in setdiff(c(noegle, "price", "previousPrice", "stockCount"), names(foer))) {
    foer[[k]] <- NA
  }
  # Ens datatyper i begge kørsler, så bind_rows() kan samle tabellerne
  ens_typer <- function(df) {
    mutate(df,
           EAN = as.character(EAN),
           across(c(price, previousPrice, stockCount), as.numeric))
  }
  nu   <- ens_typer(nu)
  foer <- ens_typer(foer)
  
  nye <- anti_join(nu, foer, by = "EAN") |>
    transmute(Status = "Ny", across(all_of(noegle)),
              pris_foer = NA_real_, pris_nu = price,
              lager_foer = NA_real_, lager_nu = stockCount)
  
  fjernet <- anti_join(foer, nu, by = "EAN") |>
    transmute(Status = "Fjernet", across(all_of(noegle)),
              pris_foer = price, pris_nu = NA_real_,
              lager_foer = stockCount, lager_nu = NA_real_)
  
  # if_else() (ikke ifelse()) giver altid tekst – også når der er 0 ændringer
  aendret <- inner_join(nu, foer, by = "EAN", suffix = c("", "_foer")) |>
    filter(coalesce(price, -1) != coalesce(price_foer, -1) |
             coalesce(previousPrice, -1) != coalesce(previousPrice_foer, -1)) |>
    transmute(Status = if_else(coalesce(price, -1) != coalesce(price_foer, -1),
                               "Prisændring", "Førpris ændret"),
              across(all_of(noegle)),
              pris_foer = price_foer, pris_nu = price,
              lager_foer = stockCount_foer, lager_nu = stockCount)
  
  bind_rows(nye, fjernet, aendret) |>
    mutate(aendring_kr = pris_nu - pris_foer) |>
    arrange(Status, Produktkategori)
}

tidligere_filer <- sort(list.files(historik_mappe, pattern = "^power_.*\\.rds$",
                                   full.names = TRUE))
forrige_df <- if (length(tidligere_filer) > 0) readRDS(tail(tidligere_filer, 1)) else NULL
aendringer <- find_aendringer(power_df, forrige_df)

saveRDS(power_df, file.path(historik_mappe, paste0("power_", tidsstempel, ".rds")))

#OVERBLIK PR. KATEGORI =======================================================
overblik <- power_df |>
  group_by(Produktkategori) |>
  summarise(
    antal_produkter      = n(),
    gns_rabat_pct        = mean(rabat_pct, na.rm = TRUE),
    median_pris          = median(price, na.rm = TRUE),
    samlet_rabat_kr      = sum(rabat_kr, na.rm = TRUE),
    antal_ikke_koebbar_online = sum(!canAddToCart, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(antal_produkter))

#EKSPORT TIL EXCEL ===========================================================
skriv_power_excel <- function(df, overblik, aendringer, fil) {
  wb <- createWorkbook()
  kr_stil  <- createStyle(numFmt = '#,##0 "kr."')
  pct_stil <- createStyle(numFmt = "0%")
  
  # --- Ark 1: Alle produkter (med filter på alle kolonner) ----------------
  addWorksheet(wb, "Alle produkter")
  df_ud <- df
  class(df_ud$url) <- "hyperlink"            # klikbare links i Excel
  writeDataTable(wb, "Alle produkter", df_ud, tableStyle = "TableStyleMedium2",
                 withFilter = TRUE)
  n <- nrow(df_ud) + 1
  kol <- function(navn) which(names(df_ud) == navn)
  addStyle(wb, "Alle produkter", kr_stil, rows = 2:n,
           cols = kol("price"), gridExpand = TRUE)
  addStyle(wb, "Alle produkter", kr_stil, rows = 2:n,
           cols = c(kol("previousPrice"), kol("rabat_kr")), gridExpand = TRUE)
  addStyle(wb, "Alle produkter", pct_stil, rows = 2:n,
           cols = kol("rabat_pct"), gridExpand = TRUE)
  # Kun overskriftsrækken låses – Produktkategori scroller med mod højre
  freezePane(wb, "Alle produkter", firstActiveRow = 2)
  setColWidths(wb, "Alle produkter", cols = seq_along(df_ud), widths = "auto")
  setColWidths(wb, "Alle produkter", cols = kol("title"), widths = 55)
  setColWidths(wb, "Alle produkter", cols = kol("url"), widths = 45)
  
  # --- Ark 2: Overblik ------------------------------------------------------
  addWorksheet(wb, "Overblik")
  writeData(wb, "Overblik", paste("Power Black Friday – hentet", unique(df$hentet)[1]),
            startRow = 1)
  writeDataTable(wb, "Overblik", overblik, startRow = 3, tableStyle = "TableStyleLight9")
  r <- 4:(nrow(overblik) + 3)
  addStyle(wb, "Overblik", pct_stil, rows = r, cols = 3, gridExpand = TRUE)
  addStyle(wb, "Overblik", kr_stil,  rows = r, cols = 4:5, gridExpand = TRUE)
  setColWidths(wb, "Overblik", cols = seq_along(overblik), widths = "auto")
  
  # --- Ark 3: Ændringer siden sidste kørsel ---------------------------------
  if (!is.null(aendringer)) {
    addWorksheet(wb, "Ændringer")
    if (nrow(aendringer) == 0) {
      writeData(wb, "Ændringer", "Ingen ændringer siden sidste kørsel.")
    } else {
      writeDataTable(wb, "Ændringer", aendringer, tableStyle = "TableStyleMedium4")
      addStyle(wb, "Ændringer", kr_stil, rows = 2:(nrow(aendringer) + 1),
               cols = which(names(aendringer) %in% c("pris_foer", "pris_nu", "aendring_kr")),
               gridExpand = TRUE)
      setColWidths(wb, "Ændringer", cols = seq_along(aendringer), widths = "auto")
    }
  }
  
  saveWorkbook(wb, fil, overwrite = TRUE)
  invisible(fil)
}

excel_fil <- file.path(output_mappe, paste0("Power_BlackFriday_", tidsstempel, ".xlsx"))
skriv_power_excel(power_df, overblik, aendringer, excel_fil)
log_print(paste("Excel gemt:", normalizePath(excel_fil)))

#AFSLUT ======================================================================
browsersession_power$close()
log_close()
