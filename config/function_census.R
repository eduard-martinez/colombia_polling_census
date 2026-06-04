##==: Aggregate census people at block level :==##

aggregate_people_block <- function(people,
                                   block_id, col_sex, col_educ, col_age, col_ethnicity,
                                   educ_map, age_map, ethnicity_map) {

                          people_rec <- people %>%
                                        mutate(educ_cat = case_when(
                                                .data[[col_educ]] %in% educ_map$na          ~ NA_character_,
                                                .data[[col_educ]] %in% educ_map$sin_educ    ~ "none",
                                                .data[[col_educ]] %in% educ_map$basica      ~ "basic",
                                                .data[[col_educ]] %in% educ_map$tecnologica ~ "technical",
                                                .data[[col_educ]] %in% educ_map$superior    ~ "higher",
                                                TRUE                                        ~ NA_character_),
                                               age_cat = case_when(
                                                .data[[col_age]] %in% age_map$edad_1 ~ "0_19",
                                                .data[[col_age]] %in% age_map$edad_2 ~ "20_29",
                                                .data[[col_age]] %in% age_map$edad_3 ~ "30_44",
                                                .data[[col_age]] %in% age_map$edad_4 ~ "45_59",
                                                .data[[col_age]] %in% age_map$edad_5 ~ "60_74",
                                                .data[[col_age]] %in% age_map$edad_6 ~ "75plus",
                                                TRUE                                  ~ NA_character_),
                                               ethnicity_cat = case_when(
                                                .data[[col_ethnicity]] %in% ethnicity_map$na         ~ NA_character_,
                                                .data[[col_ethnicity]] %in% ethnicity_map$indigena   ~ "indigenous",
                                                .data[[col_ethnicity]] %in% ethnicity_map$rom        ~ "rom",
                                                .data[[col_ethnicity]] %in% ethnicity_map$raizal     ~ "raizal",
                                                .data[[col_ethnicity]] %in% ethnicity_map$palenquero ~ "palenquero",
                                                .data[[col_ethnicity]] %in% ethnicity_map$afro       ~ "afro",
                                                .data[[col_ethnicity]] %in% ethnicity_map$ninguno    ~ "none",
                                                TRUE                                                 ~ NA_character_))

                          ## Total people per block
                          total_people <- people_rec %>%
                                          group_by(.data[[block_id]]) %>%
                                          summarise(total_people = n(), .groups = "drop")

                          ## People by sex
                          sex_block <- people_rec %>%
                                       filter(!is.na(.data[[col_sex]])) %>%
                                       group_by(.data[[block_id]], .data[[col_sex]]) %>%
                                       summarise(n = n(), .groups = "drop") %>%
                                       pivot_wider(names_from = all_of(col_sex), values_from = n, values_fill = NA) %>%
                                       rename(total_men = `1`, total_women = `2`)

                          ## People by education level
                          educ_block <- people_rec %>%
                                        filter(!is.na(educ_cat)) %>%
                                        group_by(.data[[block_id]], educ_cat) %>%
                                        summarise(n = n(), .groups = "drop") %>%
                                        pivot_wider(names_from = educ_cat, values_from = n, values_fill = NA, names_prefix = "p_educ_")

                          ## People by age group
                          age_block <- people_rec %>%
                                       filter(!is.na(age_cat)) %>%
                                       group_by(.data[[block_id]], age_cat) %>%
                                       summarise(n = n(), .groups = "drop") %>%
                                       pivot_wider(names_from = age_cat, values_from = n, values_fill = NA, names_prefix = "p_age_")

                          ## People by ethnicity
                          ethnicity_block <- people_rec %>%
                                             filter(!is.na(ethnicity_cat)) %>%
                                             group_by(.data[[block_id]], ethnicity_cat) %>%
                                             summarise(n = n(), .groups = "drop") %>%
                                             pivot_wider(names_from = ethnicity_cat, values_from = n, values_fill = NA, names_prefix = "p_eth_")

                          total_people %>%
                          left_join(sex_block,       by = block_id) %>%
                          left_join(educ_block,      by = block_id) %>%
                          left_join(age_block,       by = block_id) %>%
                          left_join(ethnicity_block, by = block_id) %>%
                          mutate(across(where(is.numeric), ~replace_na(.x, 0)))
                          }


##==: Aggregate census households at block level :==##

aggregate_dwellings_block <- function(dwellings,
                                      block_id,
                                      col_services,
                                      col_stratum  = NULL,
                                      col_internet = NULL,
                                      stratum_map  = NULL) {

                            ## Harmonize service column names if a named vector is provided
                            if (!is.null(names(col_services)) && all(nzchar(names(col_services)))) {
                              dwellings    <- dwellings %>% rename(!!!col_services)
                              service_cols <- names(col_services)
                            } else {
                              service_cols <- col_services
                            }

                            ## Stratum recoding (2018 only)
                            if (!is.null(col_stratum) & !is.null(stratum_map)) {
                              dwellings <- dwellings %>%
                                mutate(stratum_cat = case_when(
                                  .data[[col_stratum]] %in% stratum_map$na ~ NA_character_,
                                  .data[[col_stratum]] == 0 ~ "0",
                                  .data[[col_stratum]] == 1 ~ "1",
                                  .data[[col_stratum]] == 2 ~ "2",
                                  .data[[col_stratum]] == 3 ~ "3",
                                  .data[[col_stratum]] == 4 ~ "4",
                                  .data[[col_stratum]] == 5 ~ "5",
                                  .data[[col_stratum]] == 6 ~ "6",
                                  TRUE ~ NA_character_))
                            }

                            ## Total dwellings per block
                            total_dwellings <- dwellings %>%
                              group_by(.data[[block_id]]) %>%
                              summarise(total_dwellings = n(), .groups = "drop")

                            ## Dwellings by service type (one column per service)
                            services_block <- dwellings %>%
                              group_by(.data[[block_id]]) %>%
                              summarise(across(all_of(service_cols),
                                               ~ sum(.x == 1, na.rm = TRUE),
                                               .names = "d_serv_{.col}"),
                                        .groups = "drop")

                            block <- total_dwellings %>%
                              left_join(services_block, by = block_id)

                            ## Dwellings by stratum
                            if (!is.null(col_stratum)) {
                              stratum_block <- dwellings %>%
                                filter(!is.na(stratum_cat)) %>%
                                group_by(.data[[block_id]], stratum_cat) %>%
                                summarise(n = n(), .groups = "drop") %>%
                                pivot_wider(names_from = stratum_cat, values_from = n,
                                            values_fill = 0, names_prefix = "d_stratum_")

                              block <- block %>% left_join(stratum_block, by = block_id)
                            }

                            block %>% mutate(across(where(is.numeric), ~replace_na(.x, 0)))
                          }
