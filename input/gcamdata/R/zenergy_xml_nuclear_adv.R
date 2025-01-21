# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_energy_nuclear_adv_xml
#'
#' Construct XML data structure for \code{nuclear_adv.xml}.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{nuclear_adv.xml}. The corresponding file in the
#' original data system was \code{batch_nuclear_adv_xml.R} (energy XML).
module_energy_nuclear_adv_xml <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c("L223.GlobalTechCapital_nuc_adv",
             "L223.SubsectorShrwt_nuc"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c(XML = "nuclear_adv.xml"))
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Load required inputs
    L223.GlobalTechCapital_nuc_adv <- get_data(all_data, "L223.GlobalTechCapital_nuc_adv")
    L223.SubsectorShrwt_nuc <- get_data(all_data, "L223.SubsectorShrwt_nuc")

    # hack to replace these costs with something lower. liftoff report lists $3600/kw:
    # https://liftoff.energy.gov/wp-content/uploads/2023/05/20230320-Liftoff-Advanced-Nuclear-vPUB-0329-Update.pdf
    mature_nuc_cost_75USDkW <- round(gdp_deflator(1975, 2020) * 3600, digits = energy.DIGITS_COST)
    L223.GlobalTechCapital_nuc_adv <- L223.GlobalTechCapital_nuc_adv %>%
      mutate(capital.overnight = if_else(technology == "Gen_III" & year > 2030, mature_nuc_cost_75USDkW, capital.overnight))

    # increase default subsector share-weights by 1.5x
    L223.SubsectorShrwt_nuc_usa_adv <- filter(L223.SubsectorShrwt_nuc, region == "USA") %>%
      mutate(share.weight = share.weight * 1.5)

    # ===================================================

    # Produce outputs
    create_xml("nuclear_adv.xml") %>%
      add_xml_data(L223.GlobalTechCapital_nuc_adv, "GlobalTechCapital") %>%
      add_xml_data(L223.SubsectorShrwt_nuc_usa_adv, "SubsectorShrwt") %>%
      add_precursors("L223.GlobalTechCapital_nuc_adv",
                     "L223.SubsectorShrwt_nuc") ->
      nuclear_adv.xml

    return_data(nuclear_adv.xml)
  } else {
    stop("Unknown command")
  }
}
