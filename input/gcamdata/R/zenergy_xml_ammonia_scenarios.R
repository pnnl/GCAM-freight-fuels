# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_energy_ammonia_scenarios
#'
#' Construct XML data structure for \code{hydrogen.xml}.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{hydrogen.xml}. The corresponding file in the
#' original data system was \code{batch_hydrogen.xml.R} (energy XML).
module_energy_ammonia_scenarios <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c(FILE = "common/GCAM_region_names",
             FILE = "energy/A25.subsector_shrwt_scen",
             FILE = "energy/A25.globaltech_shrwt_scen",
             FILE = "energy/A322.globaltech_shrwt_scen",
             FILE = "energy/A322.subsector_interp_scen"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c(XML = "NG_H2.xml",
             XML = "NGCCS_H2.xml",
             XML = "elec_H2.xml"))
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Load required inputs
    GCAM_region_names <- get_data(all_data, "common/GCAM_region_names")
    A25.subsector_shrwt_scen <- get_data(all_data, "energy/A25.subsector_shrwt_scen")
    A25.globaltech_shrwt_scen <- get_data(all_data, "energy/A25.globaltech_shrwt_scen")
    A322.globaltech_shrwt_scen <- get_data(all_data, "energy/A322.globaltech_shrwt_scen")
    A322.subsector_interp_scen <- get_data(all_data, "energy/A322.subsector_interp_scen")

    # ===================================================

    # hydrogen production (25) subsector share-weights
    A25.subsector_shrwt_scen %>%
      filter(!is.na(year.fillout)) %>%
      write_to_all_regions(c("scenario", LEVEL2_DATA_NAMES[["SubsectorShrwtFllt"]]), GCAM_region_names) ->
      L225.SubsectorShrwtFllt

    L225.SubsectorShrwtFllt_elec_H2 <- filter(L225.SubsectorShrwtFllt, scenario == "elec_H2")
    L225.SubsectorShrwtFllt_NGCCS_H2 <- filter(L225.SubsectorShrwtFllt, scenario == "NGCCS_H2")
    L225.SubsectorShrwtFllt_NG_H2 <- filter(L225.SubsectorShrwtFllt, scenario == "NG_H2")

    # hydrogen and ammonia at the technology level are only specified in scenarios with NGCCS (blue hydrogen/ammonia)
    A25.globaltech_shrwt_scen %>%
      filter(scenario == "NGCCS_H2") %>%
      gather_years(value_col = "share.weight") ->
      L225.globaltech_shrwt_NGCCS_H2

    A25.globaltech_shrwt_scen %>%
      filter(scenario == "NG_H2") %>%
      gather_years(value_col = "share.weight") ->
      L225.globaltech_shrwt_NG_H2

    A322.globaltech_shrwt_scen %>%
      filter(scenario == "NGCCS_H2") %>%
      gather_years(value_col = "share.weight") %>%
      bind_rows(L225.globaltech_shrwt_NGCCS_H2) %>%
      complete(nesting(scenario, supplysector, subsector, technology), year = MODEL_YEARS[MODEL_YEARS >= min(year)]) %>%
      arrange(scenario, supplysector, subsector, technology, year) %>%
      group_by(scenario, supplysector, subsector, technology) %>%
      mutate(share.weight = approx_fun(year, share.weight, rule = 1)) %>%
      ungroup %>%
      filter(year %in% c(MODEL_YEARS)) %>%
      rename(sector.name = supplysector, subsector.name = subsector) %>%
      select(LEVEL2_DATA_NAMES[["GlobalTechShrwt"]]) ->
      L2322.GlobalTechShrwt_NGCCS_H2

    A322.globaltech_shrwt_scen %>%
      filter(scenario == "NG_H2") %>%
      gather_years(value_col = "share.weight") %>%
      bind_rows(L225.globaltech_shrwt_NG_H2) %>%
      complete(nesting(scenario, supplysector, subsector, technology), year = MODEL_YEARS[MODEL_YEARS >= min(year)]) %>%
      arrange(scenario, supplysector, subsector, technology, year) %>%
      group_by(scenario, supplysector, subsector, technology) %>%
      mutate(share.weight = approx_fun(year, share.weight, rule = 1)) %>%
      ungroup %>%
      filter(year %in% c(MODEL_YEARS)) %>%
      rename(sector.name = supplysector, subsector.name = subsector) %>%
      select(LEVEL2_DATA_NAMES[["GlobalTechShrwt"]]) ->
      L2322.GlobalTechShrwt_NG_H2

    # Subsector interpolation applies to both the NGCCS_H2 and elec_H2 scenarios
    A322.subsector_interp_scen %>%
      filter(scenario == "NGCCS_H2") %>%
      write_to_all_regions(LEVEL2_DATA_NAMES[["SubsectorInterpFrom"]],
                           GCAM_region_names) ->
      L2322.SubsectorInterpFrom_NGCCS_H2

    A322.subsector_interp_scen %>%
      filter(scenario == "NG_H2") %>%
      write_to_all_regions(LEVEL2_DATA_NAMES[["SubsectorInterpFrom"]],
                           GCAM_region_names) ->
      L2322.SubsectorInterpFrom_NG_H2

    A322.subsector_interp_scen %>%
      filter(scenario == "elec_H2") %>%
      write_to_all_regions(LEVEL2_DATA_NAMES[["SubsectorInterpFrom"]],
                           GCAM_region_names) ->
      L2322.SubsectorInterpFrom_elec_H2

    # =======================================================

    # Produce outputs
    create_xml("NGCCS_H2.xml") %>%
      add_xml_data(L225.SubsectorShrwtFllt_NGCCS_H2, "SubsectorShrwtFllt") %>%
      add_xml_data(L2322.GlobalTechShrwt_NGCCS_H2, "GlobalTechShrwt") %>%
      add_xml_data(L2322.SubsectorInterpFrom_NGCCS_H2, "SubsectorInterpFrom") %>%
      add_precursors("common/GCAM_region_names",
                     "energy/A25.subsector_shrwt_scen",
                     "energy/A25.globaltech_shrwt_scen",
                     "energy/A322.globaltech_shrwt_scen",
                     "energy/A322.subsector_interp_scen") ->
      NGCCS_H2.xml

    create_xml("NG_H2.xml") %>%
      add_xml_data(L225.SubsectorShrwtFllt_NG_H2, "SubsectorShrwtFllt") %>%
      add_xml_data(L2322.GlobalTechShrwt_NG_H2, "GlobalTechShrwt") %>%
      add_xml_data(L2322.SubsectorInterpFrom_NG_H2, "SubsectorInterpFrom") %>%
      add_precursors("common/GCAM_region_names",
                     "energy/A25.subsector_shrwt_scen",
                     "energy/A25.globaltech_shrwt_scen",
                     "energy/A322.globaltech_shrwt_scen",
                     "energy/A322.subsector_interp_scen") ->
      NG_H2.xml

    create_xml("elec_H2.xml") %>%
      add_xml_data(L225.SubsectorShrwtFllt_elec_H2, "SubsectorShrwtFllt") %>%
      add_xml_data(L2322.SubsectorInterpFrom_elec_H2, "SubsectorInterpFrom") %>%
      add_precursors("common/GCAM_region_names",
                     "energy/A25.subsector_shrwt_scen",
                     "energy/A322.subsector_interp_scen") ->
      elec_H2.xml

    return_data(NGCCS_H2.xml,
                elec_H2.xml,
                NG_H2.xml)
  } else {
    stop("Unknown command")
  }
}
