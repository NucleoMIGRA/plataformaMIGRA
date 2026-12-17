# ENE
# Pipeline canónico: raw anual -> panel armonizado -> tablas -> precisión -> figuras.
#
# Dependencias: here, dplyr, readr, stringr, tidyr, purrr, tibble, ggplot2,
# scales, survey (>= 4.5), calidad (>= 0.8.2) y patchwork para mosaicos de
# validación. Los microdatos anuales de la ENE deben ubicarse en
# data/raw/ene/anual/ con nombres ano-2012.csv, ..., ano-2025.csv.

suppressPackageStartupMessages({
  library(here); library(dplyr); library(readr); library(stringr)
  library(tidyr); library(purrr); library(tibble); library(ggplot2); library(scales)
})

run_ene <- function(
    build = c("all", "prepare", "tables", "validate", "precision", "figures"),
    force_rebuild = FALSE, render_report = FALSE) {
  build <- match.arg(build)
  invisible(render_report) # Compatibilidad con run_item().

  schema_version <- "ene-canonical-2.0.0"
  years_target <- 2012:2025
  comparison_years <- 2018:2025
  precision_years <- c(2018L, 2025L)
  invalid_nationality <- c(0L, 898L, 999L)

  canonical_layout <- file.exists(here("nuevo_migra", "scripts", "items", "05_ene.R"))
  project_dir <- if (canonical_layout) here("nuevo_migra") else here()
  raw_dir <- file.path(project_dir, "data", "raw", "ene", "anual")
  interim_dir <- file.path(project_dir, "data", "interim", "ene")
  final_dir <- file.path(project_dir, "data", "final", "ene")
  if (canonical_layout) {
    report_dir <- file.path(project_dir, "reports", "05_ene")
    tables_dir <- file.path(project_dir, "outputs", "tables", "05_ene", "canonical")
    figure_tables_dir <- file.path(project_dir, "outputs", "tables", "05_ene", "figures")
    figures_dir <- file.path(project_dir, "outputs", "figures", "05_ene", "canonical")
  } else {
    report_dir <- file.path(project_dir, "reports", "ene")
    tables_dir <- file.path(final_dir, "canonical")
    figure_tables_dir <- file.path(project_dir, "tables", "ene")
    figures_dir <- file.path(project_dir, "figures", "ene")
  }
  visual_validation_dir <- file.path(report_dir, "visual_validation")
  invisible(lapply(c(interim_dir, final_dir, report_dir, tables_dir), dir.create,
                   recursive = TRUE, showWarnings = FALSE))
  invisible(lapply(c(figure_tables_dir, figures_dir, visual_validation_dir), dir.create,
                   recursive = TRUE, showWarnings = FALSE))

  log_msg <- function(...) message("ENE: ", paste0(..., collapse = ""))
  parse_int <- function(x) suppressWarnings(as.integer(as.character(x)))
  parse_num <- function(x) suppressWarnings(parse_double(
    as.character(x), locale = locale(decimal_mark = ",", grouping_mark = ".")
  ))
  weighted_sum <- function(weight, condition) sum(weight[condition %in% TRUE], na.rm = TRUE)
  nationality_group <- function(x) {
    x <- parse_int(x)
    case_when(
      x == 152L ~ "Chilena",
      !is.na(x) & x > 0L & !x %in% invalid_nationality ~ "Extranjera",
      TRUE ~ NA_character_
    )
  }
  mig4_group <- function(x) {
    x <- parse_int(x)
    case_when(x %in% c(1L, 2L) ~ "Chilena", x == 3L ~ "Extranjera", TRUE ~ NA_character_)
  }
  age_group <- function(x) case_when(
    is.na(x) ~ NA_character_, x < 15 ~ "0 a 14", x < 30 ~ "15 a 29",
    x < 45 ~ "30 a 44", x < 65 ~ "45 a 64", TRUE ~ "65 y más"
  )

  region_order <- c(15L, 1L, 2L, 3L, 4L, 5L, 13L, 6L, 7L, 16L,
                    8L, 9L, 14L, 10L, 11L, 12L)
  region_labels <- c(
    `15`="Arica y Parinacota", `1`="Tarapacá", `2`="Antofagasta", `3`="Atacama",
    `4`="Coquimbo", `5`="Valparaíso", `13`="Metropolitana", `6`="O'Higgins",
    `7`="Maule", `16`="Ñuble", `8`="Biobío", `9`="La Araucanía",
    `14`="Los Ríos", `10`="Los Lagos", `11`="Aysén", `12`="Magallanes"
  )
  activity_labels <- c(
    `1`="Agricultura, ganadería, silvicultura y pesca", `2`="Explotación de minas y canteras",
    `3`="Industrias manufactureras", `4`="Suministro de electricidad, gas, vapor y aire acondicionado",
    `5`="Suministro de agua y gestión de residuos", `6`="Construcción",
    `7`="Comercio y reparación de vehículos", `8`="Transporte y almacenamiento",
    `9`="Alojamiento y servicios de comidas", `10`="Información y comunicaciones",
    `11`="Actividades financieras y de seguros", `12`="Actividades inmobiliarias",
    `13`="Actividades profesionales, científicas y técnicas", `14`="Servicios administrativos y de apoyo",
    `15`="Administración pública y defensa", `16`="Enseñanza",
    `17`="Salud humana y asistencia social", `18`="Actividades artísticas y recreativas",
    `19`="Otras actividades de servicios", `20`="Hogares como empleadores",
    `21`="Organizaciones extraterritoriales", `999`="Sin clasificación"
  )
  indicator_specs <- tribble(
    ~indicator_id, ~indicator, ~short_label, ~variable,
    1L,"Cotización previsional","Cotización previsional","b7a_1",
    2L,"Cotización de salud","Cotización de salud","b7a_2",
    3L,"Seguro de desempleo","Seguro de desempleo","b7a_3",
    4L,"Vacaciones pagadas","Vacaciones pagadas","b7b_1",
    5L,"Días pagados por enfermedad","Días pagados por enfermedad","b7b_2",
    6L,"Permiso de maternidad o paternidad","Permiso de maternidad/paternidad","b7b_3",
    7L,"Servicio de guardería infantil","Guardería infantil","b7b_4"
  )
  key_vars <- c(
    "ano_encuesta","mes_central","region","sexo","edad","nacionalidad","mig4",
    "activ","cae_general","categoria_ocupacion","ocup_form",indicator_specs$variable,
    "r_p_rev4cl_caenes","sector","fact_anual","estrato","id_directorio",
    "conglomerado","id_identificacion","idrph","ftp","obe"
  )

  annual_files <- tibble(path = list.files(
    raw_dir, pattern = "^ano-[0-9]{4}\\.csv$", full.names = TRUE
  )) %>% mutate(year = as.integer(str_extract(basename(path), "[0-9]{4}"))) %>%
    filter(year %in% years_target) %>% arrange(year)
  if (nrow(annual_files) != length(years_target)) stop("ENE: cobertura raw incompleta.")

  inspect_schema <- function(path, year) {
    header <- names(read_delim(path, delim=";", n_max=0, show_col_types=FALSE, progress=FALSE))
    tibble(year=year, variable=key_vars, available=key_vars %in% header,
           psu_role=case_when(variable=="id_directorio" & year<=2019L ~ "UPM",
                              variable=="conglomerado" & year>=2020L ~ "UPM",
                              TRUE ~ NA_character_))
  }
  schema_availability <- map2_dfr(annual_files$path, annual_files$year, inspect_schema)
  write_csv(schema_availability, file.path(interim_dir, "ene_variable_availability.csv"))

  read_annual <- function(path, year) {
    year_value <- as.integer(year)
    header <- names(read_delim(path, delim=";", n_max=0, show_col_types=FALSE, progress=FALSE))
    dat <- read_delim(
      path, delim=";", col_types=cols(.default=col_character()),
      col_select=any_of(intersect(key_vars, header)), show_col_types=FALSE,
      progress=FALSE, na=c("","NA","nan")
    )
    for (nm in setdiff(key_vars, header)) dat[[nm]] <- NA_character_
    int_vars <- c("mes_central","region","sexo","edad","nacionalidad","mig4","activ",
                  "cae_general","categoria_ocupacion","ocup_form",indicator_specs$variable,
                  "r_p_rev4cl_caenes","sector","ftp","obe")
    dat <- dat %>% mutate(
      year=year_value, across(any_of(int_vars), parse_int), weight=parse_num(fact_anual),
      nationality=nationality_group(nacionalidad), mig4_classification=mig4_group(mig4),
      pet=edad>=15L, occupied=cae_general %in% 1:3, unemployed=cae_general %in% 4:5,
      labor_force=cae_general %in% 1:5, dependent=categoria_ocupacion %in% 3:6,
      formal=case_when(ocup_form==1L~1L, ocup_form==2L~0L, TRUE~NA_integer_),
      activity_code=case_when(r_p_rev4cl_caenes %in% 1:21~r_p_rev4cl_caenes,
                              TRUE~999L),
      stratum=as.character(estrato),
      psu=if (year_value<=2019L) as.character(id_directorio) else as.character(conglomerado),
      psu_variable=if (year_value<=2019L) "id_directorio" else "conglomerado",
      age_group=age_group(edad),
      sex_label=recode(as.character(sexo),`1`="Hombres",`2`="Mujeres",.default=NA_character_),
      female=sexo==2L, precision_supported=year %in% precision_years,
      schema_version=schema_version
    ) %>% select(
      year,mes_central,region,sexo,sex_label,female,edad,age_group,
      nacionalidad,nationality,mig4,mig4_classification,activ,cae_general,
      pet,occupied,unemployed,labor_force,categoria_ocupacion,dependent,
      ocup_form,formal,all_of(indicator_specs$variable),r_p_rev4cl_caenes,
      activity_code,sector,weight,stratum,psu,psu_variable,precision_supported,
      id_identificacion,idrph,ftp,obe,schema_version
    )
    stopifnot(
      all(is.finite(dat$weight) & dat$weight>0),
      all(dat$activity_code %in% c(1:21,999L)),
      sum(!is.na(dat$activ) & !is.na(dat$cae_general) & ((dat$activ==1L)!=dat$occupied))==0L
    )
    attr(dat,"ene_schema_version") <- schema_version
    dat
  }

  panel_path <- file.path(final_dir,"ene_panel.rds")
  schema_path <- file.path(final_dir,"ene_panel_schema.csv")
  cache_current <- function() {
    if (!file.exists(panel_path) || !file.exists(schema_path)) return(FALSE)
    x <- suppressWarnings(read_csv(schema_path,show_col_types=FALSE))
    identical(x$schema_version[[1]],schema_version)
  }
  build_panel <- function() {
    yearly <- vector("list",nrow(annual_files)); coverage <- vector("list",nrow(annual_files))
    for (i in seq_len(nrow(annual_files))) {
      yr <- annual_files$year[[i]]; log_msg("procesando ",yr)
      dat <- read_annual(annual_files$path[[i]],yr)
      saveRDS(dat,file.path(interim_dir,sprintf("ene_%s_reducido.rds",yr)),compress=FALSE)
      yearly[[i]] <- dat
      coverage[[i]] <- dat %>% summarise(
        year=first(year),rows=n(),classified_nationality=sum(!is.na(nationality)),
        classified_nationality_weight=weighted_sum(weight,!is.na(nationality)),
        valid_weight=sum(!is.na(weight)),valid_region=sum(region %in% region_order),
        valid_activity=sum(activity_code %in% 1:21),valid_psu=sum(!is.na(psu)&psu!=""),
        valid_stratum=sum(!is.na(stratum)&stratum!="")
      )
    }
    panel <- bind_rows(yearly); attr(panel,"ene_schema_version") <- schema_version
    saveRDS(panel,file.path(interim_dir,"ene_panel_reducido.rds"),compress=FALSE)
    saveRDS(panel,panel_path,compress=FALSE)
    write_csv(bind_rows(coverage),file.path(interim_dir,"ene_panel_coverage.csv"))
    write_csv(tibble(
      schema_version=schema_version,created_at=format(Sys.time(),tz="America/Santiago",usetz=TRUE),
      years=paste(years_target,collapse=","),rows=nrow(panel),columns=ncol(panel),
      migration_definition="Nacionalidad M49: 152 chilena; 0/898/999/NA excluidos",
      weight="fact_anual",precision_years=paste(precision_years,collapse=",")
    ),schema_path)
    writeLines(c(
      "# Panel ENE armonizado", "", paste0("Esquema: `",schema_version,"`."),
      "Nacionalidad M49 es la definicion principal durante 2012-2025.",
      "mig4 se conserva solo como sensibilidad desde 2020.",
      "PET: 15+; ocupados: cae_general 1-3; desocupados: 4-5; fuerza de trabajo: 1-5.",
      "B7: dependientes ocupados con respuesta 1/2; ambos sexos.",
      "Actividad: r_p_rev4cl_caenes; sector no se interpreta como rama.",
      "Precision compleja implementada unicamente para 2018 y 2025."
    ),file.path(interim_dir,"README_panel.md"))
    panel
  }
  load_panel <- function() {
    if (force_rebuild || !cache_current()) build_panel() else readRDS(panel_path)
  }

  national_table <- function(panel) {
    x <- panel %>% filter(!is.na(nationality)) %>% group_by(year,nationality) %>% summarise(
      n_population=n(),population=sum(weight),n_pet=sum(pet),pet_population=weighted_sum(weight,pet),
      n_labor_force=sum(labor_force),labor_force_population=weighted_sum(weight,labor_force),
      n_occupied=sum(occupied),occupied_population=weighted_sum(weight,occupied),
      n_unemployed=sum(unemployed),unemployed_population=weighted_sum(weight,unemployed),
      participation_rate=100*labor_force_population/pet_population,
      employment_rate=100*occupied_population/pet_population,
      unemployment_rate=100*unemployed_population/labor_force_population,.groups="drop")
    totals <- x %>% group_by(year) %>% summarise(
      total_population=sum(population),total_pet=sum(pet_population),
      total_labor_force=sum(labor_force_population),total_occupied=sum(occupied_population),
      total_unemployed=sum(unemployed_population),.groups="drop")
    x %>% left_join(totals,by="year") %>% mutate(
      population_share=100*population/total_population,pet_share=100*pet_population/total_pet,
      labor_force_share=100*labor_force_population/total_labor_force,
      employment_share=100*occupied_population/total_occupied) %>% arrange(year,nationality)
  }
  formality_table <- function(panel) panel %>%
    filter(year %in% comparison_years,!is.na(nationality),occupied) %>%
    group_by(year,nationality) %>% summarise(
      eligible_n=n(),eligible_weight=sum(weight),valid_n=sum(ocup_form %in% 1:2),
      valid_weight=weighted_sum(weight,ocup_form %in% 1:2),formal_n=sum(ocup_form==1L,na.rm=TRUE),
      formal_weight=weighted_sum(weight,ocup_form==1L),informal_n=sum(ocup_form==2L,na.rm=TRUE),
      informal_weight=weighted_sum(weight,ocup_form==2L),valid_coverage_n=100*valid_n/eligible_n,
      valid_coverage_weighted=100*valid_weight/eligible_weight,
      formality_rate=100*formal_weight/valid_weight,informality_rate=100*informal_weight/valid_weight,
      .groups="drop")
  protection_table <- function(panel,group_var="nationality",definition="Nacionalidad") {
    group_sym <- rlang::sym(group_var)
    bind_rows(lapply(seq_len(nrow(indicator_specs)),function(i) {
      spec <- indicator_specs[i,]; variable <- spec$variable
      panel %>% mutate(group=!!group_sym) %>%
        filter(year %in% comparison_years,!is.na(group),occupied,dependent) %>%
        group_by(year,group) %>% summarise(
          indicator_id=spec$indicator_id,indicator=spec$indicator,short_label=spec$short_label,
          eligible_n=n(),valid_n=sum(.data[[variable]] %in% 1:2,na.rm=TRUE),
          affirmative_n=sum(.data[[variable]]==1L,na.rm=TRUE),
          no_aplica_n=sum(.data[[variable]]==77L,na.rm=TRUE),
          desconocida_n=sum(.data[[variable]] %in% c(88L,99L),na.rm=TRUE),
          missing_n=sum(is.na(.data[[variable]])),
          valid_weight=weighted_sum(weight,.data[[variable]] %in% 1:2),
          affirmative_weight=weighted_sum(weight,.data[[variable]]==1L),
          excluded_weight=weighted_sum(weight,!(.data[[variable]] %in% 1:2)|is.na(.data[[variable]])),
          eligible_weight=sum(weight),coverage=100*affirmative_weight/valid_weight,
          excluded_share=100*(eligible_n-valid_n)/eligible_n,
          excluded_weight_share=100*excluded_weight/eligible_weight,.groups="drop") %>%
        mutate(definition=definition,.before=1)
    }))
  }
  protection_gaps <- function(levels) levels %>%
    select(definition,year,indicator_id,indicator,short_label,group,coverage) %>%
    pivot_wider(names_from=group,values_from=coverage) %>% mutate(gap=Chilena-Extranjera)
  regional_tables <- function(panel) {
    population <- panel %>% filter(year %in% c(2012L,2025L),!is.na(nationality),region %in% region_order) %>%
      group_by(year,region,nationality) %>% summarise(n=n(),population=sum(weight),.groups="drop") %>%
      group_by(year,region) %>% mutate(regional_total=sum(population),population_share=100*population/regional_total) %>%
      ungroup() %>% mutate(region_name=unname(region_labels[as.character(region)]))
    employment <- panel %>% filter(year==2025L,!is.na(nationality),region %in% region_order) %>%
      group_by(region,nationality) %>% summarise(
        n_occupied=sum(occupied),occupied_expanded=weighted_sum(weight,occupied),
        n_labor_force=sum(labor_force),labor_force_expanded=weighted_sum(weight,labor_force),.groups="drop") %>%
      complete(region=region_order,nationality=c("Chilena","Extranjera"),
               fill=list(n_occupied=0L,occupied_expanded=0,n_labor_force=0L,labor_force_expanded=0)) %>%
      pivot_wider(names_from=nationality,values_from=c(n_occupied,occupied_expanded,n_labor_force,labor_force_expanded)) %>%
      mutate(region_name=unname(region_labels[as.character(region)]),
             occupied_total=occupied_expanded_Chilena+occupied_expanded_Extranjera,
             labor_force_total=labor_force_expanded_Chilena+labor_force_expanded_Extranjera,
             foreign_employment_distribution=100*occupied_expanded_Extranjera/sum(occupied_expanded_Extranjera),
             foreign_share_regional_employment=100*occupied_expanded_Extranjera/occupied_total,
             foreign_share_regional_labor_force=100*labor_force_expanded_Extranjera/labor_force_total,
             national_foreign_employment_share=100*sum(occupied_expanded_Extranjera)/sum(occupied_total)) %>%
      arrange(match(region,region_order))
    list(population=population,employment=employment)
  }
  activity_table <- function(panel,group_var="nationality",definition="Nacionalidad") {
    group_sym <- rlang::sym(group_var)
    occupied <- panel %>% filter(year==2025L,occupied) %>% mutate(group=!!group_sym) %>% filter(!is.na(group))
    classified <- occupied %>% filter(activity_code %in% 1:21)
    totals <- classified %>% group_by(group) %>% summarise(group_total=sum(weight),.groups="drop")
    national_share <- 100*weighted_sum(classified$weight,classified$group=="Extranjera")/sum(classified$weight)
    results <- classified %>% group_by(activity_code,group) %>% summarise(n=n(),expanded=sum(weight),.groups="drop") %>%
      complete(activity_code=1:21,group=c("Chilena","Extranjera"),fill=list(n=0L,expanded=0)) %>%
      mutate(activity=unname(activity_labels[as.character(activity_code)])) %>% left_join(totals,by="group") %>%
      mutate(distribution_within_group=100*expanded/group_total) %>% select(-group_total) %>%
      pivot_wider(names_from=group,values_from=c(n,expanded,distribution_within_group),names_glue="{.value}_{group}") %>%
      mutate(definition=definition,n_total=n_Chilena+n_Extranjera,
             expanded_total=expanded_Chilena+expanded_Extranjera,
             distribution_total=100*expanded_total/sum(expanded_total),
             foreign_share_activity=100*expanded_Extranjera/expanded_total,
             foreign_share_national=national_share,
             location_quotient=foreign_share_activity/foreign_share_national) %>% arrange(activity_code)
    coverage <- tibble(definition=definition,n_occupied=nrow(occupied),expanded_occupied=sum(occupied$weight),
                       n_classified_activity=sum(occupied$activity_code %in% 1:21),
                       expanded_classified_activity=weighted_sum(occupied$weight,occupied$activity_code %in% 1:21),
                       n_unclassified_activity=sum(occupied$activity_code==999L),
                       expanded_unclassified_activity=weighted_sum(occupied$weight,occupied$activity_code==999L)) %>%
      mutate(classification_coverage_n=100*n_classified_activity/n_occupied,
             classification_coverage_weighted=100*expanded_classified_activity/expanded_occupied)
    concentration <- results %>% arrange(desc(distribution_within_group_Extranjera)) %>% summarise(
      definition=first(definition),top3=sum(head(distribution_within_group_Extranjera,3)),
      top5=sum(head(distribution_within_group_Extranjera,5)),top8=sum(head(distribution_within_group_Extranjera,8)))
    list(results=results,coverage=coverage,concentration=concentration)
  }

  product_manifest <- function() {
    titles <- c(
      "Participacion laboral","Tasa de ocupacion","Ocupacion formal e informal",
      "Cotizacion previsional","Cotizacion de salud","Seguro de desempleo","Vacaciones pagadas",
      "Dias pagados por enfermedad","Permiso de maternidad o paternidad","Guarderia infantil",
      "Participacion extranjera en la poblacion","Stock estimado de poblacion","Estructura etaria",
      "Distribucion del empleo extranjero por actividad","Participacion extranjera dentro de cada actividad",
      "Participacion extranjera en la poblacion regional","Participacion extranjera en el empleo regional",
      "Cambio regional","Participacion extranjera en el empleo nacional",
      "Distribucion regional del empleo extranjero","Ocupacion formal","Cotizacion previsional",
      "Cotizacion de salud","Seguro de desempleo","Vacaciones pagadas","Dias pagados por enfermedad",
      "Permiso de maternidad o paternidad","Guarderia infantil","Brechas de proteccion social",
      "Brechas comparadas"
    )
    stems <- c(
      "participacion_laboral_2012_2025","tasa_ocupacion_2012_2025","ocupacion_formal_informal_2025",
      "cotizacion_previsional_2025","cotizacion_salud_2025","seguro_desempleo_2025","vacaciones_2025",
      "dias_pagados_enfermedad_2025","permiso_maternidad_paternidad_2025","guarderia_2025",
      "share_poblacion_extranjera_2012_2025","stock_poblacion_2012_2025","estructura_etaria_2012_2025",
      "distribucion_empleo_extranjero_actividad_2025","participacion_extranjera_actividad_2025",
      "share_poblacion_extranjera_region_2025","participacion_extranjera_empleo_regional_2025",
      "cambio_region_2012_2025","participacion_extranjera_empleo_nacional_2012_2025",
      "distribucion_regional_empleo_extranjero_2025","ocupacion_formal_2018_2025",
      "cotizacion_previsional_2018_2025","cotizacion_salud_2018_2025","seguro_desempleo_2018_2025",
      "vacaciones_2018_2025","dias_pagados_enfermedad_2018_2025","permiso_maternidad_paternidad_2018_2025",
      "guarderia_2018_2025","brechas_proteccion_social_2025","brechas_comparadas_2018_2025"
    )
    tibble(number=seq_along(titles),filename=sprintf("figura_%02d_%s",seq_along(stems),stems),
           title=titles,status=if_else(number %in% c(14,15,17,19,20,30),"nueva",
                                      if_else(number==29,"reemplazo","corregida")))
  }

  write_product_tables <- function(panel) {
    national <- national_table(panel); formality <- formality_table(panel)
    protection <- protection_table(panel); protection_mig4 <- protection_table(
      panel %>% filter(year>=2020L),"mig4_classification","mig4")
    gaps <- protection_gaps(protection)
    gap_change <- gaps %>% filter(year %in% c(2018L,2025L)) %>% select(-definition) %>%
      pivot_wider(names_from=year,values_from=c(Chilena,Extranjera,gap),names_glue="{.value}_{year}") %>%
      mutate(change_chilena=Chilena_2025-Chilena_2018,
             change_extranjera=Extranjera_2025-Extranjera_2018,
             change_gap=gap_2025-gap_2018,change_absolute_gap=abs(gap_2025)-abs(gap_2018))
    regional <- regional_tables(panel); activity <- activity_table(panel)
    activity_mig4 <- activity_table(panel %>% filter(year>=2020L),"mig4_classification","mig4")
    age <- panel %>% filter(year %in% c(2012L,2025L),!is.na(nationality),edad>=15L) %>%
      count(year,nationality,age_group,wt=weight,name="population") %>% group_by(year,nationality) %>%
      mutate(share=100*population/sum(population)) %>% ungroup()
    indicator_change <- bind_rows(
      formality %>% transmute(year,group=nationality,indicator="Ocupacion formal",value=formality_rate),
      protection %>% transmute(year,group,indicator=short_label,value=coverage)) %>%
      filter(year %in% c(2018L,2025L))
    outputs <- list(national=national,formality=formality,protection=protection,
                    protection_mig4=protection_mig4,gaps=gaps,gap_change=gap_change,
                    regional_population=regional$population,regional_employment=regional$employment,
                    activity=activity$results,activity_coverage=activity$coverage,
                    activity_concentration=activity$concentration,activity_mig4=activity_mig4$results,
                    age=age,indicator_change=indicator_change,manifest=product_manifest())
    saveRDS(outputs,file.path(final_dir,"ene_canonical_tables.rds"))
    files <- c(national="ene_evolucion_nacionalidad_2012_2025.csv",
               formality="ene_formalidad_nacionalidad_2018_2025.csv",
               protection="ene_proteccion_social_niveles_2018_2025.csv",
               gaps="ene_proteccion_social_brechas_2018_2025.csv",
               gap_change="ene_proteccion_social_cambio_brechas_2018_2025.csv",
               protection_mig4="ene_proteccion_social_sensibilidad_mig4.csv",
               regional_population="ene_poblacion_regional_2012_2025.csv",
               regional_employment="ene_empleo_regional_2025.csv",activity="ene_actividad_economica_2025.csv",
               activity_coverage="ene_actividad_cobertura_2025.csv",
               activity_concentration="ene_actividad_concentracion_2025.csv",
               activity_mig4="ene_actividad_sensibilidad_mig4_2025.csv",
               age="ene_estructura_etaria_2012_2025.csv",
               indicator_change="ene_cambio_indicadores_2018_2025.csv")
    walk(names(files),~write_csv(outputs[[.x]],file.path(tables_dir,files[[.x]])))
    write_csv(outputs$manifest,file.path(final_dir,"ene_product_manifest.csv"))
    outputs
  }

  precision_tables <- function(panel) {
    if (!requireNamespace("survey",quietly=TRUE)) stop("ENE: precision requiere survey.")
    options(survey.lonely.psu="remove")
    estimate <- function(design,response,domain,metadata) {
      d <- update(design,.response=as.numeric(response)); keep <- domain %in% TRUE & !is.na(response)
      sub <- d[keep,]; est <- survey::svymean(~.response,sub,na.rm=TRUE)
      ci <- suppressWarnings(confint(est,df=survey::degf(sub)))
      quality <- if (requireNamespace("calidad",quietly=TRUE)) tryCatch(
        calidad::assess(
          calidad::create_prop(".response",design=sub,ci=TRUE,unweighted=TRUE),
          publish=TRUE,scheme="chile"
        ), error=function(e) NULL
      ) else NULL
      bind_cols(as_tibble(metadata),tibble(
        estimate=as.numeric(coef(est)),standard_error=as.numeric(survey::SE(est)),
        ci_lower=as.numeric(ci[1]),ci_upper=as.numeric(ci[2]),
        coefficient_variation=abs(standard_error/estimate),sample_n=sum(keep),
        psu_n=n_distinct(interaction(sub$variables$stratum,sub$variables$psu,drop=TRUE)),
        strata_n=n_distinct(sub$variables$stratum),degrees_freedom=survey::degf(sub),
        quality_classification=if (is.null(quality)) "No evaluada" else as.character(quality$label[1]),
        publication_recommendation=if (is.null(quality)) NA_character_ else as.character(quality$publication[1]),
        methodology="Diseno anual ENE: estrato, UPM, fact_anual y dominios"))
    }
    estimate_gap <- function(design,response,domain,metadata) {
      d <- update(design,.response=as.numeric(response),.group=design$variables$nationality)
      keep <- domain %in% TRUE & !is.na(response) & !is.na(design$variables$nationality)
      sub <- d[keep,]
      by <- survey::svyby(~.response,~.group,sub,survey::svymean,na.rm=TRUE,
                          keep.names=FALSE,covmat=TRUE)
      groups <- as.character(by$.group); chile <- match("Chilena",groups); foreign <- match("Extranjera",groups)
      covariance <- vcov(by); coefficients <- coef(by)
      gap <- coefficients[chile]-coefficients[foreign]
      gap_se <- sqrt(covariance[chile,chile]+covariance[foreign,foreign]-2*covariance[chile,foreign])
      critical <- qt(.975,df=survey::degf(sub))
      bind_cols(as_tibble(metadata),tibble(
        estimate=as.numeric(gap),standard_error=as.numeric(gap_se),
        ci_lower=gap-critical*gap_se,ci_upper=gap+critical*gap_se,
        coefficient_variation=NA_real_,sample_n=sum(keep),
        psu_n=n_distinct(interaction(sub$variables$stratum,sub$variables$psu,drop=TRUE)),
        strata_n=n_distinct(sub$variables$stratum),degrees_freedom=survey::degf(sub),
        quality_classification="No clasificada: diferencia con signo",
        publication_recommendation=NA_character_,
        methodology="Diferencia con covarianza intranual del diseno anual ENE"))
    }
    out <- list(); design_audit <- list()
    for (yr in precision_years) {
      x <- panel %>% filter(year==yr)
      d <- survey::svydesign(ids=~psu,strata=~stratum,weights=~weight,nest=TRUE,data=x)
      psu_by_stratum <- x %>% distinct(stratum,psu) %>% count(stratum,name="psu_in_stratum")
      design_audit[[as.character(yr)]] <- tibble(
        year=yr,psu_variable=first(x$psu_variable),rows=nrow(x),
        central_months=paste(sort(unique(x$mes_central)),collapse="-"),
        strata=n_distinct(x$stratum),psu=n_distinct(interaction(x$stratum,x$psu,drop=TRUE)),
        lonely_strata=sum(psu_by_stratum$psu_in_stratum==1L),degrees_freedom=survey::degf(d),
        missing_psu=sum(is.na(x$psu)|x$psu==""),missing_stratum=sum(is.na(x$stratum)|x$stratum==""),
        weight="fact_anual",lonely_psu_treatment="survey.lonely.psu = remove"
      )
      out[[paste(yr,"employment")]] <- estimate(d,x$nationality=="Extranjera",
        x$occupied & !is.na(x$nationality),list(year=yr,section="Empleo nacional",
        indicator="Participacion extranjera en el empleo",group="Extranjera"))
      for (g in c("Chilena","Extranjera")) {
        out[[paste(yr,"formal",g)]] <- estimate(d,x$formal,
          x$occupied & x$nationality==g & !is.na(x$formal),
          list(year=yr,section="Formalidad",indicator="Ocupacion formal",group=g))
        for (i in seq_len(nrow(indicator_specs))) {
          s <- indicator_specs[i,]; response <- case_when(x[[s$variable]]==1L~1,x[[s$variable]]==2L~0,TRUE~NA_real_)
          out[[paste(yr,s$indicator_id,g)]] <- estimate(d,response,
            x$occupied & x$dependent & x$nationality==g & !is.na(response),
            list(year=yr,section="Proteccion social",indicator_id=s$indicator_id,
                 indicator=s$indicator,group=g))
        }
      }
      for (i in seq_len(nrow(indicator_specs))) {
        s <- indicator_specs[i,]
        response <- case_when(x[[s$variable]]==1L~1,x[[s$variable]]==2L~0,TRUE~NA_real_)
        out[[paste(yr,"gap",s$indicator_id)]] <- estimate_gap(
          d,response,x$occupied & x$dependent & !is.na(x$nationality) & !is.na(response),
          list(year=yr,section="Brechas de proteccion social",indicator_id=s$indicator_id,
               indicator=s$indicator,
               group="Chilena - Extranjera",region_or_activity=NA_character_))
      }
      if (yr==2025L) {
        for (region_code in region_order) {
          out[[paste(yr,"region",region_code)]] <- estimate(
            d,x$nationality=="Extranjera",
            x$occupied & !is.na(x$nationality) & x$region==region_code,
            list(year=yr,section="Distribucion territorial",
                 indicator="Participacion extranjera en el empleo regional",
                 group="Extranjera",region_or_activity=unname(region_labels[as.character(region_code)])))
        }
        for (activity_code in 1:21) {
          out[[paste(yr,"activity_share",activity_code)]] <- estimate(
            d,x$nationality=="Extranjera",
            x$occupied & !is.na(x$nationality) & x$activity_code==activity_code,
            list(year=yr,section="Actividad economica",
                 indicator="Participacion extranjera dentro de la actividad",
                 group="Extranjera",region_or_activity=unname(activity_labels[as.character(activity_code)])))
          out[[paste(yr,"activity_distribution",activity_code)]] <- estimate(
            d,x$activity_code==activity_code,
            x$occupied & x$nationality=="Extranjera" & x$activity_code %in% 1:21,
            list(year=yr,section="Actividad economica",
                 indicator="Distribucion del empleo extranjero por actividad",
                 group="Extranjera",region_or_activity=unname(activity_labels[as.character(activity_code)])))
        }
      }
    }
    out <- bind_rows(out) %>% mutate(estimate_percent=100*estimate,standard_error_pp=100*standard_error,
                                     ci_lower_percent=100*ci_lower,ci_upper_percent=100*ci_upper)
    write_csv(out,file.path(tables_dir,"ene_precision_2018_2025.csv"))
    write_csv(bind_rows(design_audit),file.path(tables_dir,"ene_precision_diseno_anual.csv"))
    write_csv(tibble(
      year=years_target,
      precision_status=if_else(year %in% precision_years,"Implementada con diseno anual ENE",
                               "No implementada: estimaciones descriptivas"),
      temporal_change_variance="No implementada: no se asume independencia entre anos"
    ),file.path(tables_dir,"ene_precision_alcance_2012_2025.csv"))

    brief_precision <- if (canonical_layout) {
      here("briefs","outputs","ene","tables","precision_ene_2025_resultados.csv")
    } else {
      NA_character_
    }
    if (!is.na(brief_precision) && file.exists(brief_precision)) {
      norm <- function(x) {
        x <- str_to_lower(iconv(x,from="UTF-8",to="ASCII//TRANSLIT"))
        str_squish(str_replace_all(x,"[^a-z0-9 ]",""))
      }
      add_id <- function(x) x %>% mutate(
        section_norm=norm(section),indicator_norm=norm(indicator),
        location_norm=norm(coalesce(region_or_activity,"")),group_norm=norm(group),
        metric_id=case_when(
          str_detect(section_norm,"empleo nacional|evolucion nacional") ~ "employment_national",
          section_norm=="formalidad" ~ paste("formality",group_norm,sep="|"),
          str_detect(section_norm,"proteccion social") ~ paste("protection",indicator_norm,group_norm,sep="|"),
          str_detect(section_norm,"distribucion territorial") ~ paste("regional",location_norm,sep="|"),
          str_detect(section_norm,"actividad economica") ~ paste("activity",indicator_norm,location_norm,sep="|"),
          TRUE ~ NA_character_))
      current <- add_id(out %>% filter(year==2025L))
      brief <- add_id(read_csv(brief_precision,show_col_types=FALSE))
      precision_comparison <- current %>%
        select(metric_id,current_estimate=estimate_percent,current_se=standard_error_pp) %>%
        inner_join(brief %>% select(metric_id,brief_estimate=estimate_percent,brief_se=standard_error_pp),by="metric_id") %>%
        mutate(estimate_difference=current_estimate-brief_estimate,se_difference=current_se-brief_se)
      precision_summary <- precision_comparison %>% summarise(
        comparisons=n(),max_abs_estimate_difference=max(abs(estimate_difference),na.rm=TRUE),
        max_abs_se_difference=max(abs(se_difference),na.rm=TRUE),
        status=if_else(max_abs_estimate_difference<=1e-7 & max_abs_se_difference<=1e-7,"PASS","FAIL"))
      write_csv(precision_comparison,file.path(report_dir,"validacion_precision_policy_brief_detalle.csv"))
      write_csv(precision_summary,file.path(report_dir,"validacion_precision_policy_brief_resumen.csv"))
      if (precision_summary$status[[1]]=="FAIL") stop("ENE: diferencias de precision frente al Policy Brief.")
    }
    out
  }

  fmt_pct <- function(x,digits=1,sign=FALSE) {
    x[abs(x)<.05] <- 0
    prefix <- if (sign) ifelse(x>0,"+","") else ""
    paste0(prefix,formatC(x,format="f",digits=digits,decimal.mark=","),"%")
  }
  color_nationality <- c("Chilena"="#2F7FB8","Extranjera"="#F28E2B")
  color_year <- c("2012"="#93A4B8","2018"="#93A4B8","2025"="#2F7FB8")
  theme_datamigra <- function(base_size=12) {
    theme_minimal(base_size=base_size,base_family="sans")+
      theme(panel.grid.minor=element_blank(),panel.grid.major.y=element_blank(),
            panel.grid.major.x=element_line(color="#DCE5ED",linewidth=.35),
            axis.title=element_text(color="#16324F",size=12),
            axis.text=element_text(color="#243B53",size=11),
            legend.title=element_blank(),legend.text=element_text(color="#243B53",size=11),
            legend.position="bottom",plot.margin=margin(12,22,12,12),
            plot.background=element_rect(fill="white",color=NA),
            panel.background=element_rect(fill="white",color=NA))
  }
  export_plot <- function(plot,path,width=8.8,height=5.8,dpi=200) {
    if (requireNamespace("ragg",quietly=TRUE)) {
      ragg::agg_png(path,width=width,height=height,units="in",res=dpi,background="white")
    } else {
      png(path,width=width,height=height,units="in",res=dpi,type="cairo",bg="white")
    }
    print(plot); dev.off()
    pdf_path <- sub("[.]png$",".pdf",path)
    pdf(file=pdf_path,width=width,height=height,onefile=TRUE,useDingbats=FALSE)
    print(plot); dev.off()
    invisible(c(png=path,pdf=pdf_path))
  }
  line_plot <- function(data,value,ylab,ylim=NULL,show_last=FALSE) {
    p <- ggplot(data,aes(x=year,y=.data[[value]],color=nationality,group=nationality))+
      geom_line(linewidth=1.15)+geom_point(size=2.5)+
      scale_color_manual(values=color_nationality)+
      scale_x_continuous(breaks=sort(unique(data$year)))+
      scale_y_continuous(labels=function(x)paste0(x,"%"),limits=ylim,
                         expand=expansion(mult=c(.03,.11)))+
      labs(x=NULL,y=ylab)+theme_datamigra()
    if (show_last) p <- p+geom_text(data=data%>%filter(year==max(year)),aes(label=fmt_pct(.data[[value]])),
                                    hjust=-.15,vjust=-.5,show.legend=FALSE,size=3.6)+
      coord_cartesian(clip="off")
    p
  }
  two_group_bar <- function(data,value,ylab="Porcentaje") {
    ggplot(data,aes(x=nationality,y=.data[[value]],fill=nationality))+
      geom_col(width=.58)+geom_text(aes(label=fmt_pct(.data[[value]])),vjust=-.45,size=4,color="#16324F")+
      scale_fill_manual(values=color_nationality)+
      scale_y_continuous(labels=function(x)paste0(x,"%"),limits=c(0,100),breaks=seq(0,100,20),
                         expand=expansion(mult=c(0,.08)))+
      labs(x=NULL,y=ylab)+theme_datamigra()+theme(legend.position="none")
  }
  region_factor <- function(x) factor(x,levels=rev(unname(region_labels[as.character(region_order)])))
  horizontal_bar <- function(data,label,value,fill="#2F7FB8",reference=NULL,xlab="Porcentaje") {
    p <- ggplot(data,aes(y=.data[[label]],x=.data[[value]]))+
      geom_col(width=.62,fill=fill)+
      geom_text(aes(label=fmt_pct(.data[[value]])),hjust=-.15,size=3.6,color="#16324F")+
      scale_x_continuous(labels=function(x)paste0(x,"%"),expand=expansion(mult=c(0,.15)))+
      labs(x=xlab,y=NULL)+theme_datamigra()+theme(legend.position="none")+coord_cartesian(clip="off")
    if (!is.null(reference)) p <- p+
      geom_vline(xintercept=reference,linetype="dashed",color="#D97732",linewidth=.8)+
      annotate("text",x=reference,y=Inf,label=paste0("Promedio nacional: ",fmt_pct(reference)),
               vjust=-1.15,hjust=.5,size=3.2,color="#A6531D")+
      scale_y_discrete(expand=expansion(add=c(.45,1.25)))+
      theme(plot.margin=margin(t=28,r=22,b=12,l=12))
    p
  }

  editorial_manifest <- function() {
    base <- product_manifest()
    title_es <- c(
      "Participaci\u00f3n laboral de la poblaci\u00f3n chilena y extranjera",
      "Tasa de ocupaci\u00f3n de la poblaci\u00f3n chilena y extranjera","Formalidad laboral, 2025",
      "Cotizaci\u00f3n previsional, 2025","Cotizaci\u00f3n de salud, 2025","Seguro de desempleo, 2025",
      "Vacaciones pagadas, 2025","D\u00edas pagados por enfermedad, 2025",
      "Permiso de maternidad o paternidad, 2025","Guarder\u00eda infantil, 2025",
      "Participaci\u00f3n extranjera en la poblaci\u00f3n total","Poblaci\u00f3n estimada por nacionalidad",
      "Estructura etaria por nacionalidad, 2012 y 2025","Distribuci\u00f3n del empleo extranjero por actividad econ\u00f3mica",
      "Participaci\u00f3n extranjera dentro de cada actividad econ\u00f3mica",
      "Participaci\u00f3n extranjera en la poblaci\u00f3n regional, 2025","Participaci\u00f3n extranjera dentro del empleo regional, 2025",
      "Cambio regional de la participaci\u00f3n extranjera, 2012-2025","Participaci\u00f3n extranjera dentro del empleo nacional",
      "Distribuci\u00f3n regional del empleo extranjero, 2025","Formalidad laboral, 2018-2025",
      "Cotizaci\u00f3n previsional, 2018-2025","Cotizaci\u00f3n de salud, 2018-2025","Seguro de desempleo, 2018-2025",
      "Vacaciones pagadas, 2018-2025","D\u00edas pagados por enfermedad, 2018-2025",
      "Permiso de maternidad o paternidad, 2018-2025","Guarder\u00eda infantil, 2018-2025",
      "Brechas de protecci\u00f3n social, 2025","Brechas de protecci\u00f3n social, 2018 y 2025")
    title_en <- c(
      "Labor-force participation by nationality","Employment rate by nationality","Formal employment, 2025",
      "Pension contributions, 2025","Health contributions, 2025","Unemployment insurance, 2025",
      "Paid vacation, 2025","Paid sick leave, 2025","Maternity or paternity leave, 2025","Childcare provision, 2025",
      "Foreign-national share of the total population","Estimated population by nationality",
      "Age structure by nationality, 2012 and 2025","Distribution of foreign-national employment by economic activity",
      "Foreign-national share of employment within each economic activity",
      "Foreign-national share of the regional population, 2025","Foreign-national share of regional employment, 2025",
      "Change in the regional foreign-national share, 2012-2025","Foreign-national share of national employment",
      "Regional distribution of foreign-national employment, 2025","Formal employment, 2018-2025",
      "Pension contributions, 2018-2025","Health contributions, 2018-2025","Unemployment insurance, 2018-2025",
      "Paid vacation, 2018-2025","Paid sick leave, 2018-2025","Maternity or paternity leave, 2018-2025",
      "Childcare provision, 2018-2025","Social-protection gaps, 2025","Social-protection gaps, 2018 and 2025")
    family <- c(rep("Panorama laboral",3),rep("Protecci\u00f3n social",7),rep("Poblaci\u00f3n",3),
                rep("Actividad econ\u00f3mica",2),rep("Territorio",3),"Panorama laboral","Territorio",
                rep("Evoluci\u00f3n reciente",8),rep("Brechas y cambios",2))
    period <- c("2012-2025","2012-2025","2025",rep("2025",7),"2012-2025","2012-2025","2012 y 2025",
                "2025","2025","2025","2025","2012 y 2025","2012-2025","2025",rep("2018-2025",8),"2025","2018 y 2025")
    universe <- case_when(
      base$number %in% c(1,2) ~ "Poblaci\u00f3n de 15 a\u00f1os o m\u00e1s con nacionalidad clasificable",
      base$number %in% c(3,21) ~ "Poblaci\u00f3n ocupada con formalidad clasificable",
      base$number %in% c(4:10,22:30) ~ "Trabajadores dependientes ocupados con respuesta v\u00e1lida",
      base$number==13 ~ "Poblaci\u00f3n de 15 a\u00f1os o m\u00e1s con edad y nacionalidad clasificables",
      base$number %in% c(14,15,17,19,20) ~ "Poblaci\u00f3n ocupada con nacionalidad clasificable",
      TRUE ~ "Poblaci\u00f3n con nacionalidad clasificable"
    )
    denominator <- case_when(
      base$number==1 ~ "Poblaci\u00f3n de 15 a\u00f1os o m\u00e1s del grupo",
      base$number==2 ~ "Poblaci\u00f3n de 15 a\u00f1os o m\u00e1s del grupo",
      base$number %in% c(3:10,21:28) ~ "Respuestas v\u00e1lidas del universo elegible",
      base$number %in% c(11,19) ~ "Total nacional del universo correspondiente",
      base$number %in% c(14,20) ~ "Total nacional de ocupados extranjeros clasificados",
      base$number==15 ~ "Total de ocupados de cada actividad clasificada",
      base$number %in% c(16,18) ~ "Poblaci\u00f3n de cada regi\u00f3n",
      base$number==17 ~ "Total de ocupados de cada regi\u00f3n",
      base$number %in% c(29,30) ~ "Diferencia entre coberturas chilena y extranjera",
      TRUE ~ "Total del grupo representado"
    )
    description_es <- case_when(
      base$number==1 ~ "Evoluci\u00f3n anual de la fuerza de trabajo como porcentaje de la poblaci\u00f3n de 15 a\u00f1os o m\u00e1s.",
      base$number==2 ~ "Evoluci\u00f3n anual de la poblaci\u00f3n ocupada como porcentaje de la poblaci\u00f3n de 15 a\u00f1os o m\u00e1s.",
      base$number==19 ~ "Evoluci\u00f3n del peso de las personas extranjeras dentro del empleo nacional.",
      base$number==17 ~ "Porcentaje del empleo regional correspondiente a personas de nacionalidad extranjera.",
      base$number==20 ~ "Distribuci\u00f3n de las personas ocupadas extranjeras entre las regiones del pa\u00eds.",
      base$number==14 ~ "Ocho actividades que concentran la mayor proporci\u00f3n del empleo extranjero clasificado.",
      base$number==15 ~ "Ocho actividades publicables con mayor participaci\u00f3n extranjera dentro de su empleo.",
      base$number==13 ~ "Distribuci\u00f3n de la poblaci\u00f3n de 15 a\u00f1os o m\u00e1s en cuatro grupos etarios, incluido el grupo de 65 a\u00f1os o m\u00e1s.",
      base$number==29 ~ "Diferencia en puntos porcentuales entre cobertura chilena y extranjera.",
      base$number==30 ~ "Evoluci\u00f3n de las brechas con signo entre 2018 y 2025.",
      TRUE ~ paste0("Resultados del indicador ",str_to_lower(title_es),".")
    )
    description_en <- case_when(
      base$number==1 ~ "Annual labor-force share of the population aged 15 and over.",
      base$number==2 ~ "Annual employed share of the population aged 15 and over.",
      base$number==19 ~ "Trend in foreign nationals as a share of national employment.",
      base$number==17 ~ "Foreign nationals as a share of employment in each region.",
      base$number==20 ~ "Distribution of employed foreign nationals across Chilean regions.",
      base$number==14 ~ "Eight activities accounting for the largest shares of classified foreign-national employment.",
      base$number==15 ~ "Eight publishable activities with the highest foreign-national employment shares.",
      base$number==13 ~ "Distribution of the population aged 15 and over across four age groups, including ages 65 and over.",
      base$number==29 ~ "Percentage-point difference between Chilean and foreign-national coverage.",
      base$number==30 ~ "Change in signed coverage gaps between 2018 and 2025.",
      TRUE ~ paste0("Results for ",str_to_lower(title_en),".")
    )
    base %>% transmute(
      id=sprintf("ene_%02d",number),number,family,
      png_file=paste0(filename,".png"),csv_file=paste0(filename,".csv"),
      title_es,title_en,description_es,description_en,period,universe,denominator,
      unit=if_else(number %in% c(12),"Personas","Porcentaje"),
      source="Encuesta Nacional de Empleo (ENE), Instituto Nacional de Estad\u00edsticas",
      weight="fact_anual",
      methodological_note="Nacionalidad M49; 152 identifica nacionalidad chilena. Nacionalidad no equivale a pa\u00eds de nacimiento.",
      precision_scope=case_when(
        number %in% c(3:10,14,15,17,19,21:30) ~ "Precisi\u00f3n disponible para 2018 y/o 2025 seg\u00fan el producto",
        TRUE ~ "Serie descriptiva; precisi\u00f3n no implementada para todos los a\u00f1os"))
  }

  product_crosswalk <- function(manifest) {
    previous_number <- c(1:16,19,17,18,20:30)
    manifest %>% mutate(
      old_number=previous_number,
      old_png=sub("^figura_[0-9]{2}_",sprintf("figura_%02d_",previous_number),png_file),
      action=if_else(old_number==number,"conservar","renumerar")) %>%
      select(old_number,new_number=number,old_png,new_png=png_file,title_es,action)
  }

  build_figure_data <- function(outputs,precision) {
    precision_status <- function(year) if_else(year %in% precision_years,
      "Disponible para el diseno anual ENE","No disponible para este ano")
    national <- outputs$national
    protection <- outputs$protection
    formality <- outputs$formality
    gap_precision <- precision %>% filter(section=="Brechas de proteccion social") %>%
      select(year,indicator_id,standard_error_pp,ci_lower_percent,ci_upper_percent,
             sample_n,quality_classification,publication_recommendation)
    protection_precision <- precision %>% filter(section=="Proteccion social") %>%
      select(year,indicator,group,standard_error_pp,ci_lower_percent,ci_upper_percent,
             sample_n,quality_classification,publication_recommendation)
    formality_precision <- precision %>% filter(section=="Formalidad") %>%
      select(year,group,standard_error_pp,ci_lower_percent,ci_upper_percent,
             sample_n,quality_classification,publication_recommendation)
    regional_precision <- precision %>% filter(section=="Distribucion territorial") %>%
      select(region_name=region_or_activity,standard_error_pp,ci_lower_percent,ci_upper_percent,
             sample_n,quality_classification,publication_recommendation)
    activity_precision <- precision %>% filter(section=="Actividad economica") %>%
      select(indicator,activity=region_or_activity,standard_error_pp,ci_lower_percent,ci_upper_percent,
             sample_n,quality_classification,publication_recommendation)
    employment_precision <- precision %>% filter(section=="Empleo nacional") %>%
      select(year,standard_error_pp,ci_lower_percent,ci_upper_percent,sample_n,
             quality_classification,publication_recommendation)

    data <- vector("list",30)
    data[[1]] <- national %>% transmute(year,nationality,n=n_labor_force,
      numerator=labor_force_population,denominator=pet_population,estimate=participation_rate,
      unit="Porcentaje",precision_status=precision_status(year))
    data[[2]] <- national %>% transmute(year,nationality,n=n_occupied,
      numerator=occupied_population,denominator=pet_population,estimate=employment_rate,
      unit="Porcentaje",precision_status=precision_status(year))
    data[[3]] <- formality %>% filter(year==2025L) %>% transmute(year,nationality,
      n=valid_n,numerator=formal_weight,denominator=valid_weight,estimate=formality_rate,unit="Porcentaje") %>%
      left_join(formality_precision %>% filter(year==2025L),by=c("year","nationality"="group"))
    for (i in 1:7) {
      spec <- indicator_specs[i,]
      data[[i+3]] <- protection %>% filter(year==2025L,indicator_id==spec$indicator_id) %>%
        transmute(year,nationality=group,indicator,short_label,n=valid_n,
                  numerator=affirmative_weight,denominator=valid_weight,estimate=coverage,unit="Porcentaje") %>%
        left_join(protection_precision %>% filter(year==2025L,indicator==spec$indicator),
                  by=c("year","indicator","nationality"="group"))
    }
    data[[11]] <- national %>% filter(nationality=="Extranjera") %>% transmute(
      year,nationality,n=n_population,numerator=population,denominator=total_population,
      estimate=population_share,unit="Porcentaje",precision_status=precision_status(year))
    data[[12]] <- national %>% transmute(year,nationality,n=n_population,estimate=population,unit="Personas")
    data[[13]] <- outputs$age %>% filter(age_group!="0 a 14") %>% transmute(
      year,nationality,age_group=recode(age_group,"65 y mas"="65 y más"),
      numerator=population,estimate=share,unit="Porcentaje")
    data[[14]] <- outputs$activity %>% arrange(desc(distribution_within_group_Extranjera)) %>% slice_head(n=8) %>%
      transmute(activity_code,activity,n=n_Extranjera,numerator=expanded_Extranjera,
                denominator=sum(outputs$activity$expanded_Extranjera),estimate=distribution_within_group_Extranjera,
                unit="Porcentaje",location_quotient) %>%
      left_join(activity_precision %>% filter(indicator=="Distribucion del empleo extranjero por actividad"),by="activity")
    eligible_activity <- outputs$activity %>%
      left_join(activity_precision %>% filter(indicator=="Participacion extranjera dentro de la actividad"),by="activity") %>%
      filter(is.na(publication_recommendation)|publication_recommendation!="do not publish") %>%
      arrange(desc(foreign_share_activity)) %>% slice_head(n=8)
    data[[15]] <- eligible_activity %>% transmute(
      activity_code,activity,n=n_total,numerator=expanded_Extranjera,denominator=expanded_total,
      estimate=foreign_share_activity,national_reference=foreign_share_national,unit="Porcentaje",location_quotient,
      standard_error_pp,ci_lower_percent,ci_upper_percent,sample_n,quality_classification,publication_recommendation)
    data[[16]] <- outputs$regional_population %>% filter(year==2025L,nationality=="Extranjera") %>%
      transmute(year,region,region_name,n,numerator=population,denominator=regional_total,
                estimate=population_share,unit="Porcentaje",precision_status="No evaluada para poblacion regional")
    data[[17]] <- outputs$regional_employment %>% transmute(
      year=2025L,region,region_name,n=n_occupied_Extranjera,numerator=occupied_expanded_Extranjera,
      denominator=occupied_total,estimate=foreign_share_regional_employment,
      national_reference=national_foreign_employment_share,unit="Porcentaje") %>%
      left_join(regional_precision,by="region_name")
    data[[18]] <- outputs$regional_population %>% filter(nationality=="Extranjera") %>%
      transmute(year,region,region_name,n,numerator=population,denominator=regional_total,
                estimate=population_share,unit="Porcentaje",precision_status="Cambio temporal descriptivo")
    data[[19]] <- national %>% filter(nationality=="Extranjera") %>% transmute(
      year,n=n_occupied,numerator=occupied_population,denominator=total_occupied,
      estimate=employment_share,unit="Porcentaje") %>% left_join(employment_precision,by="year") %>%
      mutate(precision_status=if_else(is.na(standard_error_pp),"No disponible para este ano","Disponible"))
    data[[20]] <- outputs$regional_employment %>% transmute(
      year=2025L,region,region_name,n=n_occupied_Extranjera,numerator=occupied_expanded_Extranjera,
      denominator=sum(occupied_expanded_Extranjera),estimate=foreign_employment_distribution,
      unit="Porcentaje",precision_status="No implementada para esta razon")
    data[[21]] <- formality %>% transmute(year,nationality,n=valid_n,numerator=formal_weight,
      denominator=valid_weight,estimate=formality_rate,unit="Porcentaje") %>%
      left_join(formality_precision,by=c("year","nationality"="group")) %>%
      mutate(precision_status=if_else(is.na(standard_error_pp),"No disponible para este ano","Disponible"))
    for (i in 1:7) {
      spec <- indicator_specs[i,]
      data[[i+21]] <- protection %>% filter(indicator_id==spec$indicator_id) %>%
        transmute(year,nationality=group,indicator,short_label,n=valid_n,
                  numerator=affirmative_weight,denominator=valid_weight,estimate=coverage,unit="Porcentaje") %>%
        left_join(protection_precision %>% filter(indicator==spec$indicator),
                  by=c("year","indicator","nationality"="group")) %>%
        mutate(precision_status=if_else(is.na(standard_error_pp),"No disponible para este ano","Disponible"))
    }
    data[[29]] <- outputs$gaps %>% filter(year==2025L) %>% transmute(
      year,indicator_id,indicator=short_label,coverage_chilena=Chilena,
      coverage_extranjera=Extranjera,estimate=gap,unit="Puntos porcentuales") %>%
      left_join(gap_precision %>% filter(year==2025L),by=c("year","indicator_id"))
    data[[30]] <- outputs$gaps %>% filter(year %in% c(2018L,2025L)) %>% transmute(
      year,indicator_id,indicator=short_label,coverage_chilena=Chilena,
      coverage_extranjera=Extranjera,estimate=gap,unit="Puntos porcentuales") %>%
      left_join(gap_precision,by=c("year","indicator_id")) %>%
      mutate(temporal_change_precision="No implementada; no se asume independencia entre anos")
    data
  }

  build_plots <- function(data) {
    plots <- vector("list",30)
    plots[[1]] <- line_plot(data[[1]],"estimate","Tasa de participaci\u00f3n")
    plots[[2]] <- line_plot(data[[2]],"estimate","Tasa de ocupaci\u00f3n")
    plots[[3]] <- two_group_bar(data[[3]],"estimate")
    for (i in 4:10) plots[[i]] <- two_group_bar(data[[i]],"estimate")
    plots[[11]] <- ggplot(data[[11]],aes(year,estimate))+geom_line(color="#F28E2B",linewidth=1.15)+
      geom_point(color="#F28E2B",size=2.5)+scale_x_continuous(breaks=data[[11]]$year)+
      scale_y_continuous(labels=function(x)paste0(x,"%"),expand=expansion(mult=c(.03,.1)))+
      labs(x=NULL,y="Participaci\u00f3n en la poblaci\u00f3n total")+theme_datamigra()+theme(legend.position="none")
    plots[[12]] <- ggplot(data[[12]],aes(year,estimate,color=nationality))+
      geom_line(linewidth=1.15)+geom_point(size=2.4)+scale_color_manual(values=color_nationality)+
      scale_x_continuous(breaks=data[[12]]$year)+scale_y_continuous(labels=label_number(scale=1e-6,suffix=" M",decimal.mark=","))+
      labs(x=NULL,y="Personas estimadas")+theme_datamigra()
    plots[[13]] <- ggplot(data[[13]],aes(y=factor(age_group,levels=rev(c("15 a 29","30 a 44","45 a 64","65 y más"))),
                                        x=estimate,fill=factor(year)))+
      geom_col(position=position_dodge(width=.75),width=.68)+facet_wrap(~nationality,ncol=2)+
      scale_fill_manual(values=c(`2012`="#93A4B8",`2025`="#2F7FB8"))+
      scale_x_continuous(labels=function(x)paste0(x,"%"),expand=expansion(mult=c(0,.08)))+
      labs(x="Distribuci\u00f3n porcentual",y=NULL,fill=NULL)+theme_datamigra()
    data[[14]]$activity_plot <- factor(str_wrap(data[[14]]$activity,27),levels=rev(str_wrap(data[[14]]$activity,27)))
    plots[[14]] <- horizontal_bar(data[[14]],"activity_plot","estimate")
    data[[15]]$activity_plot <- factor(str_wrap(data[[15]]$activity,27),levels=rev(str_wrap(data[[15]]$activity,27)))
    plots[[15]] <- horizontal_bar(data[[15]],"activity_plot","estimate",reference=first(data[[15]]$national_reference))
    data[[16]]$region_plot <- region_factor(data[[16]]$region_name)
    plots[[16]] <- horizontal_bar(data[[16]],"region_plot","estimate")
    data[[17]]$region_plot <- region_factor(data[[17]]$region_name)
    plots[[17]] <- horizontal_bar(data[[17]],"region_plot","estimate",reference=first(data[[17]]$national_reference))
    d18 <- data[[18]] %>% mutate(region_plot=region_factor(region_name),year=factor(year))
    plots[[18]] <- ggplot(d18,aes(y=region_plot,x=estimate,color=year))+
      geom_line(aes(group=region_plot),color="#C6D1DB",linewidth=1)+geom_point(size=2.8)+
      scale_color_manual(values=c(`2012`="#93A4B8",`2025`="#2F7FB8"))+
      scale_x_continuous(labels=function(x)paste0(x,"%"),expand=expansion(mult=c(.02,.12)))+
      labs(x="Participaci\u00f3n en la poblaci\u00f3n regional",y=NULL)+theme_datamigra()
    plots[[19]] <- ggplot(data[[19]],aes(year,estimate))+geom_line(color="#2F7FB8",linewidth=1.15)+
      geom_point(color="#2F7FB8",size=2.5)+geom_text(data=data[[19]]%>%filter(year==2025),
      aes(label=fmt_pct(estimate)),vjust=-1,size=3.8,color="#16324F")+
      scale_x_continuous(breaks=data[[19]]$year)+scale_y_continuous(labels=function(x)paste0(x,"%"),
      expand=expansion(mult=c(.04,.16)))+labs(x=NULL,y="Participaci\u00f3n en el empleo nacional")+
      theme_datamigra()+theme(legend.position="none")+coord_cartesian(clip="off")
    data[[20]]$region_plot <- region_factor(data[[20]]$region_name)
    plots[[20]] <- horizontal_bar(data[[20]],"region_plot","estimate")
    plots[[21]] <- line_plot(data[[21]],"estimate","Tasa de formalidad")
    for (i in 22:28) plots[[i]] <- line_plot(data[[i]],"estimate","Cobertura")
    d29 <- data[[29]] %>% arrange(estimate) %>% mutate(indicator_plot=factor(str_wrap(indicator,26),levels=str_wrap(indicator,26)),
      direction=if_else(estimate>=0,"Mayor cobertura chilena","Mayor cobertura extranjera"))
    plots[[29]] <- ggplot(d29,aes(y=indicator_plot,x=estimate,fill=direction))+
      geom_col(width=.62)+geom_vline(xintercept=0,color="#526777",linewidth=.5)+
      geom_text(aes(label=paste0(ifelse(estimate>0,"+",""),formatC(estimate,format="f",digits=1,decimal.mark=",")," pp")),
                hjust=ifelse(d29$estimate>=0,-.12,1.12),size=3.6,color="#16324F")+
      scale_fill_manual(values=c("Mayor cobertura chilena"="#2F7FB8","Mayor cobertura extranjera"="#F28E2B"))+
      scale_x_continuous(expand=expansion(mult=c(.18,.18)))+labs(x="Brecha (Chile - extranjera), puntos porcentuales",y=NULL)+
      theme_datamigra()+coord_cartesian(clip="off")
    d30 <- data[[30]] %>% mutate(indicator_plot=factor(str_wrap(indicator,25),
      levels=rev(unique(str_wrap(indicator,25)))),year=factor(year))
    plots[[30]] <- ggplot(d30,aes(y=indicator_plot,x=estimate,fill=year))+
      geom_col(position=position_dodge(width=.7),width=.62)+geom_vline(xintercept=0,color="#526777",linewidth=.5)+
      scale_fill_manual(values=c(`2018`="#93A4B8",`2025`="#2F7FB8"))+
      scale_x_continuous(expand=expansion(mult=c(.15,.15)))+
      labs(x="Brecha (Chile - extranjera), puntos porcentuales",y=NULL)+theme_datamigra()
    plots
  }

  generate_figures <- function(outputs,precision) {
    manifest <- editorial_manifest(); crosswalk <- product_crosswalk(manifest)
    data <- build_figure_data(outputs,precision); plots <- build_plots(data)
    dimensions <- tibble(number=1:30,width=8.8,height=5.8) %>% mutate(
      height=case_when(number %in% c(14:18,20,29:30)~7.6,number==13~6.2,TRUE~height))
    active_figures <- c(file.path(figures_dir,manifest$png_file),
                        file.path(figures_dir,sub("[.]png$",".pdf",manifest$png_file)))
    active_tables <- file.path(figure_tables_dir,manifest$csv_file)
    stale_figures <- setdiff(list.files(figures_dir,"^figura_.*[.](png|pdf)$",full.names=TRUE),active_figures)
    stale_tables <- setdiff(list.files(figure_tables_dir,"^figura_.*[.]csv$",full.names=TRUE),active_tables)
    if (length(stale_figures)) unlink(stale_figures)
    if (length(stale_tables)) unlink(stale_tables)
    for (i in 1:30) {
      write_csv(data[[i]],file.path(figure_tables_dir,manifest$csv_file[[i]]),na="")
      export_plot(plots[[i]],file.path(figures_dir,manifest$png_file[[i]]),
                  width=dimensions$width[[i]],height=dimensions$height[[i]])
    }
    write_csv(manifest,file.path(final_dir,"ene_product_manifest_final.csv"))
    write_csv(manifest,file.path(tables_dir,"ene_product_manifest_final.csv"))
    write_csv(crosswalk,file.path(tables_dir,"ene_product_crosswalk.csv"))

    if (requireNamespace("patchwork",quietly=TRUE)) {
      sheets <- list(
        panorama=c(1,2,3,19,21),proteccion_2025=4:10,poblacion=c(11:13),
        actividad=14:15,territorio=c(16:18,20),evolucion=22:28,brechas=29:30)
      for (sheet_name in names(sheets)) {
        ids <- sheets[[sheet_name]]
        titled <- map(ids,~plots[[.x]]+labs(title=sprintf("%02d. %s",.x,manifest$title_es[[.x]]))+
                        theme(plot.title=element_text(size=10,face="bold",color="#16324F")))
        sheet <- patchwork::wrap_plots(titled,ncol=2)
        export_plot(sheet,file.path(visual_validation_dir,paste0("contacto_",sheet_name,".png")),
                    width=18,height=max(8,ceiling(length(ids)/2)*6),dpi=150)
      }
    }
    validation <- tibble(
      check=c("manifest_30","unique_numbers","png_30","pdf_30","csv_30","non_empty_files",
              "regional_distribution_100","activity_distribution_100","no_non_publish_activity"),
      value=c(nrow(manifest),n_distinct(manifest$number),
              length(list.files(figures_dir,"[.]png$")),length(list.files(figures_dir,"[.]pdf$")),
              length(list.files(figure_tables_dir,"[.]csv$")),
              all(file.info(c(list.files(figures_dir,full.names=TRUE),list.files(figure_tables_dir,full.names=TRUE)))$size>0),
              sum(data[[20]]$estimate),sum(outputs$activity$distribution_within_group_Extranjera),
              !any(data[[15]]$publication_recommendation=="do not publish",na.rm=TRUE)),
      status=c(ifelse(nrow(manifest)==30,"PASS","FAIL"),ifelse(n_distinct(manifest$number)==30,"PASS","FAIL"),
               ifelse(length(list.files(figures_dir,"[.]png$"))==30,"PASS","FAIL"),
               ifelse(length(list.files(figures_dir,"[.]pdf$"))==30,"PASS","FAIL"),
               ifelse(length(list.files(figure_tables_dir,"[.]csv$"))==30,"PASS","FAIL"),
               ifelse(all(file.info(c(list.files(figures_dir,full.names=TRUE),list.files(figure_tables_dir,full.names=TRUE)))$size>0),"PASS","FAIL"),
               ifelse(abs(sum(data[[20]]$estimate)-100)<1e-8,"PASS","FAIL"),
               ifelse(abs(sum(outputs$activity$distribution_within_group_Extranjera)-100)<1e-8,"PASS","FAIL"),
               ifelse(!any(data[[15]]$publication_recommendation=="do not publish",na.rm=TRUE),"PASS","FAIL")))
    write_csv(validation,file.path(report_dir,"validacion_productos_ene.csv"))
    if (any(validation$status=="FAIL")) stop("ENE: fallo la validacion de productos.")
    invisible(list(manifest=manifest,crosswalk=crosswalk,data=data,plots=plots,validation=validation))
  }

  validate_against_brief <- function(outputs) {
    if (!canonical_layout) stop("ENE: la validación contra el Policy Brief solo está disponible en el proyecto canónico.")
    brief_dir <- here("briefs","outputs","ene","tables")
    refs <- list(
      national=read_csv(file.path(brief_dir,"empleo_evolucion_nacionalidad_2012_2025.csv"),show_col_types=FALSE),
      regional=read_csv(file.path(brief_dir,"empleo_regional_2025.csv"),show_col_types=FALSE),
      formality=read_csv(file.path(brief_dir,"empleo_formalidad_nacionalidad_2018_2025.csv"),show_col_types=FALSE),
      protection=read_csv(file.path(brief_dir,"proteccion_social_niveles_2018_2025.csv"),show_col_types=FALSE),
      activity=read_csv(file.path(brief_dir,"empleo_actividad_resultados_completos_2025.csv"),show_col_types=FALSE))
    compare_values <- function(a,b,keys,values,component) {
      z <- inner_join(a %>% select(all_of(c(keys,values))),b %>% select(all_of(c(keys,values))),
                      by=keys,suffix=c("_current","_brief"))
      bind_rows(lapply(values,function(v) transmute(z,component=component,across(all_of(keys)),measure=v,
                                                    current=.data[[paste0(v,"_current")]],
                                                    brief=.data[[paste0(v,"_brief")]],difference=current-brief)))
    }
    comparisons <- bind_rows(
      compare_values(outputs$national,refs$national,c("year","nationality"),
        c("population","pet_population","labor_force_population","occupied_population",
          "participation_rate","employment_rate","unemployment_rate","employment_share"),"national"),
      compare_values(outputs$regional_employment,refs$regional,"region",
        c("occupied_expanded_Chilena","occupied_expanded_Extranjera",
          "foreign_employment_distribution","foreign_share_regional_employment"),"regional"),
      compare_values(outputs$formality %>% filter(year %in% c(2018L,2025L)),refs$formality,
        c("year","nationality"),c("valid_weight","formal_weight","formality_rate"),"formality"),
      compare_values(outputs$protection %>% filter(year %in% c(2018L,2025L)) %>%
        mutate(group=recode(group,Chilena="Chilenos",Extranjera="Extranjeros")),refs$protection,
        c("year","group","indicator_id"),c("valid_weight","affirmative_weight","coverage"),"protection"),
      compare_values(outputs$activity,refs$activity,"activity_code",
        c("expanded_Chilena","expanded_Extranjera","distribution_within_group_Extranjera",
          "foreign_share_activity","foreign_share_national","location_quotient"),"activity"))
    summary <- comparisons %>% group_by(component) %>% summarise(
      comparisons=n(),max_abs_difference=max(abs(difference),na.rm=TRUE),
      status=if_else(max_abs_difference<=1e-7,"PASS","FAIL"),.groups="drop")
    write_csv(comparisons,file.path(report_dir,"validacion_policy_brief_detalle.csv"))
    write_csv(summary,file.path(report_dir,"validacion_policy_brief_resumen.csv"))
    if (any(summary$status=="FAIL")) stop("ENE: diferencias frente al Policy Brief.")
    summary
  }

  load_or_build_precision <- function(panel,force=FALSE) {
    path <- file.path(tables_dir,"ene_precision_2018_2025.csv")
    if (!force && file.exists(path)) {
      precision <- read_csv(path,show_col_types=FALSE)
      complete <- "indicator_id" %in% names(precision) &&
        sum(precision$section=="Brechas de proteccion social",na.rm=TRUE)==14L
      if (complete) return(precision)
    }
    precision_tables(panel)
  }

  panel <- load_panel(); outputs <- NULL
  if (build %in% c("all","tables","validate","precision","figures")) outputs <- write_product_tables(panel)
  if (build=="validate") print(validate_against_brief(outputs))
  if (build=="precision") precision_tables(panel)
  if (build %in% c("all","figures")) {
    precision <- load_or_build_precision(panel,force=FALSE)
    generate_figures(outputs,precision)
  }
  log_msg("proceso completado: ",build)
  invisible(list(panel=panel,outputs=outputs))
}
