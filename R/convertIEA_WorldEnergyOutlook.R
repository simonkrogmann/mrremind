#' Convert IEA World Energy Outlook Data
#'
#' @param x magclass object to be converted
#' @param subtype data subtype. Either "ExtendedData" or "Invest_Costs"
#' @author Falk Benke
#'

convertIEA_WorldEnergyOutlook <- function(x, subtype = "ExtendedData") { # nolint

  if (subtype == "Invest_Costs") {
    # mapping of all countries and their respective regions
    all_c <- toolGetMapping("regionmappingH12.csv", where = "mappingfolder", type = "regional")
    eu_costs <- new.magpie(all_c$CountryCode[all_c$RegionCode == "EUR"], years = getYears(x), names = getNames(x))
    neu_costs <- new.magpie(all_c$CountryCode[all_c$RegionCode == "NEU"], years = getYears(x), names = getNames(x))
    africa_costs <- new.magpie(all_c$CountryCode[all_c$RegionCode == "SSA"], years = getYears(x), names = getNames(x))
    mea_costs <- new.magpie(all_c$CountryCode[all_c$RegionCode == "MEA"], years = getYears(x), names = getNames(x))
    asia_costs <- new.magpie(all_c$CountryCode[all_c$RegionCode == "OAS"], years = getYears(x), names = getNames(x))
    caz_costs <- new.magpie(all_c$CountryCode[all_c$RegionCode == "CAZ"], years = getYears(x), names = getNames(x))
    sc_america_costs <- new.magpie(all_c$CountryCode[all_c$RegionCode == "LAM"], years = getYears(x), names = getNames(x))

    # All countries from the database which have no data ("n.a.") for a technology get some numbers
    # So, for e.g., Brazil and Middle East have no data for all the CCS related investment costs. They get their value from the
    # average of all other regions/countries for the same technology.
    x[c("Brazil", "Middle East"), , "CCS", pmatch = TRUE] <- dimSums(x[c("Brazil", "Middle East"), , invert = TRUE][, , "CCS"], na.rm = TRUE, dim = 1) /
      nregions(x[c("Brazil", "Middle East"), , invert = TRUE])
    x["Brazil", , "Renewables.Geothermal"] <- dimSums(x["Brazil", , , invert = TRUE][, , "Renewables.Geothermal"], dim = 1) /
      nregions(x["Brazil", , invert = TRUE])
    x["Brazil", , "Renewables.Marine"] <- dimSums(x["Brazil", , , invert = TRUE][, , "Renewables.Marine"], dim = 1) /
      nregions(x["Brazil", , invert = TRUE])
    x[c("Japan", "Russia"), , "Renewables.Concentrating solar power"] <- dimSums(x[c("Japan", "Russia"), , , invert = TRUE][, , "Renewables.Concentrating solar power"], dim = 1) /
      nregions(x[c("Japan", "Russia"), , invert = TRUE])
    for (n in getItems(eu_costs, dim = 1)) { # all EU28 countries get "European Union" investment costs
      eu_costs[n, , ] <- as.numeric(x["European Union", , ])
    }
    for (n in getItems(neu_costs, dim = 1)) { # all non-EU european countries get average of "European Union" and "RUS" investment costs
      neu_costs[n, , ] <- 0.5 * as.numeric(x["European Union", , ]) + 0.5 * as.numeric(x["Russia", , ])
    }
    for (n in getItems(caz_costs, dim = 1)) { # all CAZ countries get "OECD" average investment costs
      caz_costs[n, , ] <- 0.34 * as.numeric(x["European Union", , ]) + 0.33 * as.numeric(x["United States", , ]) + 0.33 * as.numeric(x["Japan", , ])
    }
    for (n in getItems(africa_costs, dim = 1)) { # all african countries get "Africa" investment costs
      africa_costs[n, , ] <- as.numeric(x["Africa", , ])
    }
    for (n in getItems(mea_costs, dim = 1)) { # all MEA countries get "Middle East" investment costs
      mea_costs[n, , ] <- as.numeric(x["Middle East", , ])
    }
    for (n in getItems(asia_costs, dim = 1)) { # all OAS countries get average of Indian and Japanese investment costs
      asia_costs[n, , ] <- 0.5 * as.numeric(x["India", , ]) + 0.5 * as.numeric(x["Japan", , ])
    }

    for (n in getItems(sc_america_costs, dim = 1)) {
      sc_america_costs[n, , ] <- as.numeric(x["Brazil", , ]) # all S. and C. American countries get "Brazilian" investment costs
    }

    # Extracting proper countries from the region/country list in input data
    x_countries <- x[c("European Union", "Middle East", "Africa"), , , invert = TRUE]

    # converting to ISO country names
    getItems(x_countries, dim = 1) <- toolCountry2isocode(getItems(x_countries, dim = 1))

    # one magpie object with all names
    x_total <- mbind(
      eu_costs, neu_costs, caz_costs, africa_costs, mea_costs, asia_costs,
      sc_america_costs, x_countries[c("BRA"), , invert = TRUE]
    )
    # remaining countries
    x_total <- toolCountryFill(x_total, verbosity = 2, "HKG" = "CHN", "PRI" = "USA", "MAC" = "CHN")

    x <- x_total

    x[is.na(x)] <- 0

  } else if (subtype == "ExtendedData") {

    .removeNaRegions <- function(x) {
      remove <- magpply(x, function(y) all(is.na(y)), MARGIN = 1)
      return(x[!remove, , ])
    }

    mappingFull <- toolGetMapping("regionmapping_IEAWorldEnergyOutlook.csv",
      type = "regional", where = "mrremind"
    )

    pe <- calcOutput("PE", aggregate = FALSE)

    .disaggregateRegions <- function(xIn, regionsIn) {
      x <- .removeNaRegions(xIn)

      regions <- intersect(regionsIn, getItems(x, dim = 1))

      if (length(regions) == 0) {
        return(toolCountryFill(x, fill = NA, verbosity = 2))
      }

      # ISO countries in x and the corresponding mapping
      ctry <- setdiff(getItems(x, dim = 1), regions)
      mappingCtry <- mappingFull[mappingFull$ISO3.code %in% ctry &
                                   mappingFull$Region_name %in% regions, ]

      # subtract country values in x from region values
      # e.g. USA from North America, if both are in data
      xSub <- x[mappingCtry$ISO3.code, , ]
      getItems(xSub, dim = 1) <- mappingCtry$Region_name
      x[unique(mappingCtry$Region_name), , ] <- x[unique(mappingCtry$Region_name), , ] - dimSums(xSub, dim = 3)

      # mapping of regions to ISO countries other than in ctry (i.e. other regions)
      mappingRegions <- mappingFull[mappingFull$Region_name %in% regions &
                                      !mappingFull$ISO3.code %in% ctry & mappingFull$ISO3.code != "SUN", ]

      # regions fully covered by country values can be removed
      coveredRegions <- setdiff(regions, unique(mappingRegions$Region_name))

      if (length(coveredRegions) > 0) {
        x <- x[coveredRegions, , invert = TRUE]
        regions <- setdiff(regions, coveredRegions)
      }

      weight <- pe[mappingRegions$ISO3.code, 2014, "PE (EJ/yr)"]

      # disaggregation of other regions to ISO countries
      x2 <- toolAggregate(x[regions, , ], rel = mappingRegions, weight = weight)

      # ISO countries in x that do not need to be disaggregated
      x1 <- x[regions, , invert = TRUE]

      if (length(getItems(x1, dim = 1)) == 0) {
        return(toolCountryFill(x2, fill = NA, verbosity = 2))
      }

      # combine the two objects
      x <- mbind(x1, x2)
      x <- toolCountryFill(x, fill = NA, verbosity = 2)

      return(x)
    }

    # exclude all regions we don't want to disaggregate due to redundancies,
    # low relevance, or lack of accuracy
    xReg <- x[c(
      "Atlantic Basin", "East of Suez", "NonOPEC", "OPEC", "Japan and Korea",
      "Southeast Asia", "Other", "European Union", "World",
      "Advanced economies", "Emerging market and developing economies",
      "International Energy Agency", "OECD", "Non-OECD",
      "North Africa", "Sub-Saharan Africa", "Rest of world",
      "Other Asia Pacific", "Other Europe", "Non-OPEC",
      "Non-OPEC plus", "OPECplus", "Other developing Asia",
      "Other Southeast Asia"
    ), , , invert = TRUE]

    # remove all-NA variables
    remove <- magpply(xReg, function(y) all(is.na(y)), MARGIN = 3)
    xReg <- xReg[, , !remove]

    # regions we disaggregate
    regions <- c(
      "Africa", "Asia Pacific", "Central and South America", "Europe",
      "Eurasia", "Middle East", "North America"
    )
    x1 <- xReg[regions, , ]

    # convert country names to ISO
    x2 <- xReg[regions, , , invert = TRUE]

    # remove International bunkers, as it is unclear how to assign them
    x2 <- x2["International bunkers", , , invert = TRUE]
    getItems(x2, dim = 1) <- toolCountry2isocode(getItems(x2, dim = 1), warn = TRUE)

    xReg <- mbind(x1, x2)

    xRegional <- NULL

    # disaggregate regions per variable
    for (v in getItems(xReg, dim = 3)) {
      xRegional <- mbind(
        xRegional,
        .disaggregateRegions(xIn = xReg[, , v], regionsIn = regions)
      )
    }

    xRegional <- toolFillEU34Countries(xRegional)

    x <- xRegional

  } else {

    stop("Not a valid subtype!")

  }

  return(x)
}
