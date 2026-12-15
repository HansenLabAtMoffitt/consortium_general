# Import Library
library(tidyverse)


################################################################################# I ### Load data----
path <- fs::path("", "Volumes", "Proj_Hansen_Car",
                 "", "")

bite <- 
  read_csv(
    paste0(#path, 
      here::here(), "/data/raw_data/dictionary",
      "/MultipleMyelomaCellularTherapy_DataDictionary_2026-11-18.csv")
  ) |> 
  purrr::keep(~!all(is.na(.))) |> 
  filter(if_any(everything(), ~ !is.na(.))) |> 
  janitor::clean_names()
consortium_map <- 
  read_csv(
    paste0(#path, 
      here::here(), "/data/raw_data/dictionary",
      "/consortium2026_mapping.csv")
  ) |> 
  purrr::keep(~!all(is.na(.))) |> 
  filter(if_any(everything(), ~ !is.na(.)))

redcap <- 
  readxl::read_xlsx(paste0(#path, 
    here::here(), "/data/raw_data/dictionary",
    "/Data_Dictionary_20261204.xlsx"))


################################################################################# II ### Merge data----
redcap_ <- full_join(consortium_map, redcap, by = c("redcap_variables" = "Variable codename")) |> 
  mutate(dat1 = "con") |> 
  arrange(`Row number`) |> 
  mutate(options_and_recoding = gsub("\r?\n", " •\n", `Options and recoding`)) |> 
  mutate(options_and_recoding = str_remove_all(options_and_recoding, ' v17.5.10/Design/data _ dictionary_ codebook.php\\?pid\\=2062 .*/120')) %>% 
  mutate(options_and_recoding = str_remove(options_and_recoding, " @HIDECHOICE='3,187,186,173,190,84'")) |> 
  mutate(options_and_recoding = str_replace_all(options_and_recoding, 
                                                "unk = Unknown/Not Reported vdt- VDT-PACE pace", 
                                                "unk = Unknown/Not Reported •\n vdt-pace = VDT-PACE")) |> 
  mutate(options_and_recoding = str_replace_all(options_and_recoding, 
                                                "unk = Response Status Unknown/TBD PD PD SD SD MR MR PR PR VGPR VGPR CR CR sCR sCR", 
                                                "unk = Response Status Unknown/TBD •\n PD = PD •\n SD = SD •\n MR = MR •\n PR = PR •\n VGPR = VGPR •\n CR = CR •\n sCR = sCR")) |> 
  mutate(options_and_recoding = str_replace_all(options_and_recoding, 
                                                "unk = Response Status Unknown/TBD PD PD SD SD MR MR PR PR VGPR VGPR uCR uCR CR CR sCR sCR", 
                                                "unk = Response Status Unknown/TBD •\n PD = PD •\n SD = SD •\n MR = MR •\n PR = PR •\n VGPR = VGPR •\n uCR = uCR •\n CR = CR •\n sCR = sCR")) |> 
  select(-`Options and recoding`) |> 
  # Add Y/N
  mutate(options_and_recoding = case_when(
    is.na(options_and_recoding) &
      str_detect(redcap_variables, "_yn")                     ~ "yes = Yes •\n no = No",
    TRUE                                                      ~ options_and_recoding
  )) |> 
  mutate(string_count = sapply(strsplit(options_and_recoding, "•"), length), .before = options_and_recoding) %>% 
  separate_wider_delim(cols = options_and_recoding, delim = " •\n",
                       names = c(paste("options_and_recoding_", 1:max(.$string_count), sep = "")), 
                       too_few = "align_start", too_many = "drop", 
                       cols_remove = TRUE) |> 
  mutate(options_and_recoding_1 = case_when(
    is.na(options_and_recoding_1)                             ~ "empty",
    TRUE                                                      ~ options_and_recoding_1
  )) |> 
  pivot_longer(cols = starts_with("options_and_recoding_"),
               names_to = NULL, 
               values_to = "options_and_recoding", 
               values_drop_na = TRUE) |> 
  filter(options_and_recoding != "dropdown = (autocomplete)") |> 
  filter(options_and_recoding != "dropdown = (autocomplete), Required") |> 
  mutate(options_and_recoding = na_if(options_and_recoding, "empty")) |> 
  select(-string_count)

bite_ <- bite |> 
  # clean section_header
  mutate(section_header = str_remove_all(section_header, '<div class=\"rich-text-field-label\"><h. style=\"text-align: center;\">')) |> 
  mutate(section_header = str_remove_all(section_header, '<span style="text-decoration: underline;">')) |> 
  mutate(section_header = str_remove_all(section_header, '<div class="rich-text-field-label"><p style="text-align: center;"><span style="font-weight: normal;">')) |>  
  mutate(section_header = str_remove_all(section_header, '<div class="rich-text-field-label"><p style="text-align: center;"><span style="text-decoration: underline; font-weight: normal;">')) |> 
  mutate(section_header = str_remove_all(section_header, '<div class="rich-text-field-label"><p style="text-align: center;">')) |> 
  mutate(section_header = str_remove_all(section_header, '<.*$')) |> 
  mutate(section_header = na_if(section_header, '')) |> 
  # clean section_header
  mutate(choices_calculations_or_slider_labels = str_replace_all(choices_calculations_or_slider_labels, ", ", " = ")) |> 
  mutate(choices_calculations_or_slider_labels = str_replace_all(choices_calculations_or_slider_labels, " \\| ", " •\n")) |> 
  mutate(string_count = sapply(strsplit(choices_calculations_or_slider_labels, "•"), length), .before = choices_calculations_or_slider_labels) %>% 
  separate_wider_delim(cols = choices_calculations_or_slider_labels, delim = " •\n",
                       names = c(paste("choices_calculations_or_slider_labels_", 1:max(.$string_count), sep = "")), 
                       too_few = "align_start", too_many = "drop", 
                       cols_remove = TRUE) |> 
  mutate(choices_calculations_or_slider_labels_1 = case_when(
    is.na(choices_calculations_or_slider_labels_1)           ~ "empty",
    TRUE                                                     ~ choices_calculations_or_slider_labels_1
  )) |> 
  pivot_longer(cols = starts_with("choices_calculations_or_slider_labels_"),
               names_to = NULL, 
               values_to = "choices_calculations_or_slider_labels", 
               values_drop_na = TRUE) |> 
  mutate(choices_calculations_or_slider_labels = na_if(choices_calculations_or_slider_labels, "empty")) |> 
  select(-string_count)
  
  
redcap_bite <- redcap_ %>%
  full_join(. , 
            bite_ |> 
              mutate(dat2 = "bite"), 
            by = c("redcap_variables" = "variable_field_name",
                   "options_and_recoding" = "choices_calculations_or_slider_labels")) |> 
  arrange(`Row number`) |> 
  mutate(`Row number` = consecutive_id(redcap_variables)) |> 
  mutate(color_col = (consecutive_id(`Row number`) - 1) %% 2 + 1, .before = 1) |> 
  group_by(`Row number`) |> 
  mutate(scale_color = row_number()) |> 
  mutate(number_of_choice = n()) |> 
  ungroup() |> 
  
  mutate(variable_present_in_dataset = case_when(
    dat1 == "con" &
      dat2 == "bite"                    ~ "BITES and Consortium",
    dat1 == "con"                       ~ "Consortium",
    dat2 == "bite"                      ~ "BITES"
  )) |> 
  select(form_name, variable_present_in_dataset, redcap_variables, 
         everything(), -c(dat1, dat2)) |> 
  
  rename(redcap_varnames = redcap_variables,
         consortium2026_varnames = consortium2026_variables,
         redcap_field_type = `Variable class`) |> 
  select(`Row number`, color_col, scale_color, number_of_choice,
         form_name, is_phi = identifier,
         variable_present_in_dataset,
         section_header,
         redcap_varnames, consortium2026_varnames,
         Definition, field_label, 
         options_and_recoding,
         text_validation_type_or_show_slider_number,
         
         everything())

redcap_bite1 <- redcap_bite %>%
  mutate_at(c("text_validation_type_or_show_slider_number", "field_type"), ~str_replace(., "autocomplete|radio|calc|checkbox|descriptive|dropdown|notes|yesno", NA_character_)) |> 
  mutate(variable_class = coalesce(text_validation_type_or_show_slider_number, field_type)) |> 
  mutate(variable_class = case_when(
    variable_class == "date_mdy"                              ~ "date (MM/DD/YYYY)",
    variable_class == "text"                                  ~ "character",
    variable_class == "number"                                ~ "numeric",
    str_detect(redcap_varnames, "_yn")                        ~ "character",
    str_detect(redcap_varnames, "med_drug_")                  ~ "character",
    str_detect(redcap_varnames, "med_drugstart_flag_")        ~ "character",
    str_detect(redcap_varnames, "_uom")                       ~ "character",
    str_detect(redcap_varnames, "_value")                     ~ "numeric"
  )) |> 
  mutate(Definition = coalesce(Definition, field_label)) |> 
  mutate(form_name = case_when(
    str_detect(redcap_varnames, "med_drug_")                  ~ "medications",
    TRUE                                                      ~ form_name
  )) |> 
  mutate(variable_present_in_dataset = case_when(
    str_detect(redcap_varnames, "med_drug_")                  ~ "BITES and Consortium",
    TRUE                                                      ~ variable_present_in_dataset
  )) |> 
  mutate(Definition = case_when(
    str_detect(redcap_varnames, "med_drug_")                  ~ "Medication Name",
    TRUE                                                      ~ Definition
  )) |> 
  
  select(-c(text_validation_type_or_show_slider_number : field_note, 
            branching_logic_show_field_only_if : field_annotation, field_label)) |> 
  separate_wider_delim(cols = options_and_recoding, delim = " = ",
                       names = c("options", "recoding"), 
                       too_few = "align_start", too_many = "merge", 
                       cols_remove = TRUE) 


# Save
writexl::write_xlsx(redcap_bite1, paste0(#path, 
  here::here(), 
  "/data/processed_data/dictionary",
  "/Combined_Data_Dictionary_20261215.xlsx"))




