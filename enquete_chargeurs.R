library(tidyverse)
library(readxl)


enq_charg <- read_excel("donnees_source/CCI-Nantes-StNazaire_Club_Chargeurs_12-9-2026_11_50.xlsx")


enq_charg <- enq_charg |> filter_out(entreprise %in% c("Cargill France SAS",
                                                       "MENARD",
                                                       "NOURIENCE",
                                                       "TERMINAL LINK",
                                                       "UMNP"))




   
# Les imports en volume sont renseignés dans 6 champs différents

# Pour chacun des 6 champs on somme les volumes par zone

imp_pays_1 <- enq_charg |> group_by(import_pays_1) |> 
              summarise(volume = sum(import_pays_1_volume, na.rm = TRUE)) |> 
              rename(zone = import_pays_1)


imp_pays_2 <- enq_charg |> group_by(import_pays_2) |> 
              summarise(volume = sum(import_pays_2_volume, na.rm = TRUE))|> 
              rename(zone = import_pays_2)

imp_pays_3 <- enq_charg |> group_by(import_pays_3) |> 
              summarise(volume = sum(import_pays_3_volume, na.rm = TRUE))|> 
              rename(zone = import_pays_3)

imp_pays_4 <- enq_charg |> group_by(import_pays_4) |>
              summarise(volume = sum(import_pays_4_volume, na.rm = TRUE))|> 
              rename(zone = import_pays_4)

imp_pays_5 <- enq_charg |> group_by(import_pays_5) |> 
              summarise(volume = sum(import_pays_5_volume, na.rm = TRUE))|> 
              rename(zone = import_pays_5)

imp_pays_6 <- enq_charg |> group_by(import_pays_6) |> 
              summarise(volume = sum(import_pays_6_volume, na.rm = TRUE))|> 
              rename(zone = import_pays_6)


# On regroupe le tout pour faire la somme totale

imp_zone <- bind_rows(imp_pays_1, imp_pays_2, imp_pays_3, imp_pays_4, imp_pays_5, imp_pays_6) |> 
              group_by(zone) |> summarise(volume = sum(volume, na.rm = TRUE))|> 
              filter(!is.na(zone)) |> arrange(desc(volume))


# Idem pour les exports


exp_pays_1 <- enq_charg |> group_by(export_pays_1) |> 
  summarise(volume = sum(export_pays_1_volume, na.rm = TRUE)) |> 
  rename(zone = export_pays_1)


exp_pays_2 <- enq_charg |> group_by(export_pays_2) |> 
  summarise(volume = sum(export_pays_2_volume, na.rm = TRUE))|> 
  rename(zone = export_pays_2)

exp_pays_3 <- enq_charg |> group_by(export_pays_3) |> 
  summarise(volume = sum(export_pays_3_volume, na.rm = TRUE))|> 
  rename(zone = export_pays_3)

exp_pays_4 <- enq_charg |> group_by(export_pays_4) |>
  summarise(volume = sum(export_pays_4_volume, na.rm = TRUE))|> 
  rename(zone = export_pays_4)

exp_pays_5 <- enq_charg |> group_by(export_pays_5) |> 
  summarise(volume = sum(export_pays_5_volume, na.rm = TRUE))|> 
  rename(zone = export_pays_5)

exp_pays_6 <- enq_charg |> group_by(export_pays_6) |> 
  summarise(volume = sum(export_pays_6_volume, na.rm = TRUE))|> 
  rename(zone = export_pays_6)


# On regroupe le tout pour faire la somme totale

exp_zone <- bind_rows(exp_pays_1, exp_pays_2, exp_pays_3, exp_pays_4, exp_pays_5, exp_pays_6) |> 
  group_by(zone) |> summarise(volume = sum(volume, na.rm = TRUE))|> 
  filter(!is.na(zone)) |> arrange(desc(volume))



# Version plus avancée pour les pays 

imp_pays <- enq_charg |>
  select(matches("_import_volume$")) |>
  pivot_longer(
    cols = everything(),
    names_to = "pays",
    values_to = "volume"
  ) |>
  mutate(pays = str_remove(pays, "_import_volume$")) |>
  group_by(pays) |>
  summarise(volume = sum(volume, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(volume))




# EXPORTS : volumes par pays
exp_pays <- enq_charg |>
  select(matches("_export_volume$")) |>
  pivot_longer(
    cols = everything(),
    names_to = "pays",
    values_to = "volume"
  ) |>
  mutate(pays = str_remove(pays, "_export_volume$")) |>
  group_by(pays) |>
  summarise(volume = sum(volume, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(volume))


# On crée un HTML avec les 4 tableaux 

library(gt)

dir.create("resultats", showWarnings = FALSE)


# Regrouper les 4 tableaux
tableaux <- list(
  "IMPORT PAR ZONE" = imp_zone,
  "EXPORT PAR ZONE" = exp_zone,
  "IMPORT PAR PAYS" = imp_pays,
  "EXPORT PAR PAYS" = exp_pays
)

# Créer les tableaux mis en forme
tableaux_gt <- lapply(names(tableaux), function(titre) {
  tableaux[[titre]] |>
    gt() |>
    tab_options(
      table.width = px(320)
    ) |> 
    tab_header(title = titre) |>
    fmt_number(columns = volume, decimals = 0, sep_mark = " ") |>
    grand_summary_rows(
      columns = volume,
      fns = list("Total" = ~ sum(.))
    ) |>
    tab_options(
      heading.background.color = "#4472C4",
      heading.title.font.size = 16,
      heading.title.font.weight = "bold",
      table.font.size = 13,
      row.striping.background_color = "#CFD5E8",
      row.striping.include_table_body = TRUE
    )
})

# Exporter les 4 tableaux sur une même page HTML
htmltools::save_html(
  htmltools::tagList(tableaux_gt),
  file = "resultats/enquete_chargeurs.html"
)

