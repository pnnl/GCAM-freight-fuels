# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_energy_xml_bio_sensitivities
#'
#' Construct XML data structure for \code{zero_DDGS.xml}.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{zero_DDGS.xml}. The corresponding file in the
#' original data system was \code{batch_zero_DDGS.xml.R} (energy XML).
module_energy_xml_bio_sensitivities <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c("L2012.AgYield_bio_ref",
             "L261.GlobalTechCoef_C",
             "L2233.StubTech_elecPassthru",
             "L225.StubTech_h2"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c(XML = "DECARB_bio_constraint.xml",
             XML = "DECARB_CCS_constraint.xml",
             XML = "DECARB_RE_constraint.xml"))
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Load required inputs
    L2012.AgYield_bio_ref <- get_data(all_data, "L2012.AgYield_bio_ref")
    L261.GlobalTechCoef_C <- get_data(all_data, "L261.GlobalTechCoef_C")
    L2233.StubTech_elecPassthru <- get_data(all_data, "L2233.StubTech_elecPassthru") #maybe need to look at non-passthru?
    L225.StubTech_h2 <- get_data(all_data, "L225.StubTech_h2")

    # biomass constraint
    # assign the constraint, in Mt of biomass
    DECARB_bio_constraint_Mt <- 286
    DECARB_bio_constraint_EJ <- DECARB_bio_constraint_Mt * aglu.BIO_ENERGY_CONTENT_GJT / CONV_T_KG
    DECARB_bio_constraint_name <- "bio-ceiling"
    DECARB_policy_years <- seq(2025, 2050, 5)

    DECARB_bio_PortfolioStdConstraint <- tibble(
      region = "USA",
      policy.portfolio.standard = DECARB_bio_constraint_name,
      market = "USA",
      policyType = "tax",
      year = DECARB_policy_years,
      constraint = DECARB_bio_constraint_EJ
    )

    DECARB_bio_AgInputTax <- filter(L2012.AgYield_bio_ref, region == "USA", year == max(year)) %>%
      select(-year, -yield) %>%
      repeat_add_columns(tibble(year = DECARB_policy_years)) %>%
      mutate(input.tax = DECARB_bio_constraint_name,
             coefficient = 1)

    # CCS constraint
    # assign the constraint, in Mt CO2/yr
    DECARB_CCS_constraint_MTCO2 <- 250
    DECARB_CCS_constraint_name <- "CCS-ceiling"
    #does this need to be converted to MTC?

    DECARB_CCS_PortfolioStdConstraint <- tibble(
      region = "USA",
      policy.portfolio.standard = DECARB_CCS_constraint_name,
      market = "USA",
      policyType = "tax",
      year = DECARB_policy_years,
      constraint = DECARB_CCS_constraint_MTCO2 #does this need to be converted to MTC?
    )

    DECARB_CCS_InputTax <- filter(L261.GlobalTechCoef_C, year == max(year)) %>%
      select(-year, -minicam.energy.input) %>%
      repeat_add_columns(tibble(year = DECARB_policy_years)) %>%
      mutate(input.tax = DECARB_CCS_constraint_name,
             coefficient = 1,
             region="USA") %>%
      rename(supplysector=sector.name,
             subsector=subsector.name,
             stub.technology=technology)

    # RE constraint
    # assign the constraint, in Mt CO2/yr
    DECARB_RE_constraint_TWh <- 2500
    DECARB_RE_constraint_EJ <- DECARB_RE_constraint_TWh * CONV_TWH_EJ
    DECARB_RE_constraint_name <- "RE-ceiling"


    DECARB_RE_PortfolioStdConstraint <- tibble(
      region = "USA",
      policy.portfolio.standard = DECARB_RE_constraint_name,
      market = "USA",
      policyType = "tax",
      year = DECARB_policy_years,
      constraint = DECARB_RE_constraint_EJ
    )

    RE_H2 <- filter(L225.StubTech_h2, region=="USA", subsector %in% c("solar", "wind"))

    DECARB_RE_InputTax <- filter(L2233.StubTech_elecPassthru, region=="USA", subsector %in% c("solar", "wind")) %>%
      rbind(RE_H2) %>%
      repeat_add_columns(tibble(year = DECARB_policy_years)) %>%
      mutate(input.tax = DECARB_RE_constraint_name,
             coefficient = 1)

    # Produce outputs
    create_xml("DECARB_bio_constraint.xml") %>%
      add_xml_data(DECARB_bio_PortfolioStdConstraint, "PortfolioStdConstraint") %>%
      add_xml_data(DECARB_bio_AgInputTax, "AgInputTax") %>%
      add_precursors("L2012.AgYield_bio_ref") ->
      DECARB_bio_constraint.xml

    create_xml("DECARB_CCS_constraint.xml") %>%
      add_xml_data(DECARB_CCS_PortfolioStdConstraint, "PortfolioStdConstraint") %>%
      add_xml_data(DECARB_CCS_InputTax, header="StubTechInputTax") %>%
      add_precursors("L261.GlobalTechCoef_C") ->
      DECARB_CCS_constraint.xml

    create_xml("DECARB_RE_constraint.xml") %>%
      add_xml_data(DECARB_RE_PortfolioStdConstraint, "PortfolioStdConstraint") %>%
      add_xml_data(DECARB_RE_InputTax, "StubTechInputTax") %>%
      add_precursors("L2233.StubTech_elecPassthru",
                     "L225.StubTech_h2") ->
      DECARB_RE_constraint.xml

    return_data(DECARB_bio_constraint.xml,
                DECARB_CCS_constraint.xml,
                DECARB_RE_constraint.xml)
  } else {
    stop("Unknown command")
  }
}
