# ==============================================================================
# setup
# ==============================================================================

# ------------------------------------------------------------------------------
# set paths
# ------------------------------------------------------------------------------

proj_dir <- here::here()
data_dir <- fs::path(proj_dir, "data")
data_dir_in <- fs::path(data_dir, "01_input")
data_dir_out <- fs::path(data_dir, "02_output")

# ------------------------------------------------------------------------------
# restore project's virtual environment
# ------------------------------------------------------------------------------

renv::restore(prompt = FALSE)

# ==============================================================================
# extract validations
# ==============================================================================

# ------------------------------------------------------------------------------
# from SuSo questionnaire
# ------------------------------------------------------------------------------

# transformer le fichier JSON en base de données
qnr_df <- susometa::parse_questionnaire(
  path = fs::path(data_dir_in, "document.json")
)

# extraire les validations de la base
validations_suso_df <- susometa::get_validations(qnr_df = qnr_df)

# ------------------------------------------------------------------------------
# from Excel compilation
# ------------------------------------------------------------------------------

validations_compiled_present_df <- fs::path(data_dir_in, "RF_Data_Checks.xlsx") |>
	readxl::read_excel(sheet = "SuSo_Validations") |>
	# rename columns for easier reference
  dplyr::rename_with(
    .cols = dplyr::everything(),
    .fn = tolower
  ) |>
	dplyr::rename(
    key_var = `key variable`,
    other_vars = `variable(s)`
  ) |>
	# expand comma-separated list of variables into multiple rows
  dplyr::mutate(
    other_vars = gsub(x = other_vars, pattern = " ", replacement = ""),
    other_vars = stringr::str_split(string = other_vars, pattern = ",")
  ) |>
	tidyr::unnest(other_vars) |>
	# combine the short and long description
  dplyr::mutate(desc_full = paste(description, details)) |>
	# keep useful variables
  dplyr::select(section, key_var, other_vars, description, details, desc_full)

validations_compiled_missing_df <- fs::path(data_dir_in, "RF_Data_Checks.xlsx") |>
	readxl::read_excel(sheet = "Missing_Validations")

# ==============================================================================
# analyze validations
# ==============================================================================

# ------------------------------------------------------------------------------
# not in Survey Solutions
# ------------------------------------------------------------------------------

validations_compiled_not_in_suso <- validations_compiled_present_df |>
	dplyr::anti_join(
    validations_suso_df,
    by = c("key_var" = "varname")
  )

# ------------------------------------------------------------------------------
# in both Excel and Survey Solutions
# ------------------------------------------------------------------------------

validations_compiled_matches_w_suso <- validations_compiled_present_df |>
	dplyr::inner_join(
    validations_suso_df,
    by = c("key_var" = "varname")
  ) |>
  # measure the similarity of the validation description and error message
  dplyr::mutate(
    string_distance = stringdist::stringdist(
      a = tolower(desc_full),
      b = tolower(validation_message),
      method = "cosine"
    )
  )
  
validations_close_matches <- validations_compiled_matches_w_suso |>
	# filter down by string distance
	dplyr::filter(string_distance <= 0.2) |>
	# keep the closes match where multiple matches exist
  dplyr::group_by(key_var, other_vars, desc_full) |>
  dplyr::arrange(string_distance) |>
	dplyr::filter(dplyr::row_number() == 1) |>
	dplyr::ungroup()

validations_distant_matches <- validations_compiled_matches_w_suso |>
  # filter to higher string distance
	dplyr::filter(string_distance > 0.2) |>
  # keep unique entries
  dplyr::distinct(key_var, desc_full, .keep_all = TRUE)
	
# validations_distant_matches |>
# 	dplyr::select(
#     section, key_var, other_vars, desc_full,
#     validation_expression, validation_message, string_distance
#   ) |>
# 	View()

validations_found_both_excel_and_suso <- validations_close_matches |>
  # note: after manual verification, these do indeed match
	dplyr::bind_rows(validations_distant_matches)

# ==============================================================================
# write results to disk
# ==============================================================================

# ------------------------------------------------------------------------------
# validations from Survey Solutions
# ------------------------------------------------------------------------------

writexl::write_xlsx(
  x = validations_suso_df,
  path = fs::path(data_dir_out, "suso_validations.xlsx")
)

haven::write_dta(
  data = validations_suso_df,
  path = fs::path(data_dir_out, "suso_validations.dta")
)

# ------------------------------------------------------------------------------
# not in Survey Solutions
# ------------------------------------------------------------------------------

writexl::write_xlsx(
  x = validations_compiled_not_in_suso,
  path = fs::path(data_dir_out, "validations_compiled_not_in_suso.xlsx")
)

haven::write_dta(
  data = validations_compiled_not_in_suso,
  path = fs::path(data_dir_out, "validations_compiled_not_in_suso.dta")
)

# ------------------------------------------------------------------------------
# in both Excel and Survey Solutions
# ------------------------------------------------------------------------------

writexl::write_xlsx(
  x = validations_found_both_excel_and_suso,
  path = fs::path(data_dir_out, "validations_found_both_excel_and_suso.xlsx")
)

haven::write_dta(
  data = validations_found_both_excel_and_suso,
  path = fs::path(data_dir_out, "validations_found_both_excel_and_suso.dta")
)
