# Transfer 2026 turf map corrections from Word document
# ("raw_data/FUNDER data cleaning 2026.docx") into a second tab
# ("2026_corrections") of "raw_data/iv_Turf mat corrections Funder.xlsx",
# matching the exact 7-column format of Sheet1.

library(readxl)
library(writexl)
library(tibble)

xlsx_path <- here::here("raw_data", "iv_Turf mat corrections Funder.xlsx")

# Read Sheet1 verbatim as character so nothing in Sheet1 is altered
sheet1 <- read_excel(xlsx_path, sheet = "Sheet1", col_types = "text")

# 2026 corrections transcribed from raw_data/FUNDER data cleaning 2026.docx
# (by Kari and Vigdis, December 2026)
corrections_2026 <- tribble(
  ~Site, ~Plot, ~year, ~`from species`, ~`to species`, ~comment, ~`general comment`,
  # Ålrust
  "Alr", "1B", "2018", "Phl sp", "Ant odo", NA, NA,
  "Alr", "1F", "2019", "Phl alp", "Poa alp", NA, NA,
  "Alr", "1GB", "2015", "Rum acl", "Rum ace", NA, NA,
  "Alr", "1GB", "2017, 2018", "Tar sp", "Leo aut", NA, NA,
  "Alr", "2B", "2019", "Pla maj", "Pla med", NA, NA,
  "Alr", "2B", "all years", NA, "Bot lun", "add species", NA,
  "Alr", "2B", "all years", NA, "Tri med", "add species", NA,
  "Alr", "2B", "2015", "Alc alp", "Alc sp", NA, NA,
  "Alr", "2B", "2022", NA, "Pla med", "add species", NA,
  "Alr", "2C", "2022", "Ver cha", "Ver off", NA, NA,
  "Alr", "2C", "2022", NA, "Pla med", "add species", NA,
  "Alr", "2C", "2022", NA, "Bot lun", "add species", NA,
  "Alr", "2C", "2022", NA, "Bis viv", "add species", NA,
  "Alr", "2C", "2022", NA, "Alc sp", "add species", NA,
  "Alr", "2C", "2022", NA, "Vio riv", "add species", NA,
  "Alr", "2C", "2022", NA, "Rum ace", "add species", NA,
  "Alr", "2G", "2022", "Vio tri", "Vio riv", NA, NA,
  "Alr", "2G", "2019, 2022", "Tri med", "Tri pra", NA, NA,
  "Alr", "3B", "2022", NA, "Tri pra", "add species", NA,
  "Alr", "3C", "2018", "Ant odo", "Agr cap", NA, NA,
  "Alr", "3C", "2018", "Pin vul", "Pru vul", NA, NA,
  "Alr", "5B", "2015", "Pop tre", NA, "delete", NA,
  "Alr", "5B", "2022", "Tri med", "Tri pra", NA, NA,
  "Alr", "5B", "2017, 2019", "Hie sp", "Hie pil", NA, NA,
  "Alr", "5C", "2022", "Bet nan", "Bet pub", NA, NA,
  "Alr", "5G", "2022", "NID seedling", "Pyr sp", NA, NA,
  # Arhelleren
  "Arh", "1B", "2019", NA, "Car pil + 3%", NA, NA,
  "Arh", "1F", "2018", "Luz mul", "Luz pil", NA, NA,
  "Arh", "1F", "2019", NA, "Car pal", "add species", NA,
  "Arh", "1F", "2015", "Car cap", NA, "delete", NA,
  "Arh", "1G", "2018, 2022", "Tri pra", "Tri rep", NA, NA,
  "Arh", "2B", NA, NA, "Rum ace + 6%", "year missing in doc", NA,
  "Arh", "2B", NA, NA, "Pot ere + 22%", "year missing in doc", NA,
  "Arh", "2B", NA, NA, "Hyp mac + 10%", "year missing in doc", NA,
  "Arh", "2F", "2018", NA, "Ave fle", "add species", NA,
  "Arh", "2FB", "2018, 2022", "Luz mul", "Luz pil", NA, NA,
  "Arh", "2FB", "2022", "Phl alp", "Poa pra", NA, NA,
  "Arh", "3B", "2019", "Vio bif", "Vio pal", NA, NA,
  "Arh", "3B", "2017, 2018, 2019", NA, "Hie vul", "add species", NA,
  "Arh", "3C", "2015, 2017, 2018", "Hie sp og Hie pil", "Hie vul", NA, NA,
  "Arh", "3C", "2022", NA, "Fes rub", "add species (copy from 2019)", NA,
  "Arh", "3C", "2022", NA, "Car pil", "add species (copy from 2019)", NA,
  "Arh", "3C", "2022", NA, "Ave fle", "add species (copy from 2019)", NA,
  "Arh", "3F", "2018", NA, "Nar str reduced to 10%", NA, NA,
  "Arh", "3G", "2018, 2022", "Tri pra", "Tri rep", NA, NA,
  "Arh", "3GB", "2018", "Tri pra", "Tri rep", NA, NA,
  "Arh", "3GB", "2019", NA, "Tri rep", "add species", NA,
  "Arh", "4B", "2018", "Tri pra", "Tri rep", NA, NA,
  "Arh", "4B", "2018", "Luz mul", "Luz pil", NA, NA,
  "Arh", "4B", "2022", NA, "Fes rub", "add species", NA,
  "Arh", "4F", "2019", NA, "Fes rub + 1%", NA, NA,
  "Arh", "4FB", "2019", NA, "Fes rub", "add species", NA,
  # Fauske
  "Fau", "1FB", "2019", "Ave fle", "Ave pub", NA, NA,
  "Fau", "1G", "2018", "Tri rep", "Tri pra", NA, NA,
  "Fau", "1G", "2022", NA, "Tri pra + 1%", NA, NA,
  "Fau", "1G", "2015, 2022", "Pla med", "Pla lan", NA, NA,
  "Fau", "1G", "2017", "Hie vul", "Hie pil", NA, NA,
  "Fau", "1GB", "2019", NA, "Tri rep", "add species", NA,
  "Fau", "2B", "2022", "Hie vul", "Hypo mac", NA, NA,
  "Fau", "2B", "2022", NA, "Kna arv", "add species", NA,
  "Fau", "2B", "2017", NA, "Alc sp", "add species", NA,
  "Fau", "2B", "2017", NA, "Dia del", "add species", NA,
  "Fau", "2C", "2019", "Alc alp", "Alc sp", NA, NA,
  "Fau", "2C", "2019", "Tri pra", "Tri med", NA, NA,
  "Fau", "2F", "2019", NA, "Dac glo", "add species", NA,
  "Fau", "2G", "2022", NA, "Hie umb increased to 30%", NA, NA,
  "Fau", "2GB", NA, NA, NA, NA, "har kun data fra 2015 og 2017",
  "Fau", "2GF", NA, NA, NA, NA, "har kun data fra 2015 og 2017",
  "Fau", "4B", "2019, 2022", NA, "Vic cra", "add species", NA,
  "Fau", "4C", "2022", "Hie vul", "Hie pil", NA, NA,
  "Fau", "4F", "2018", "Phl pra", "Phl alp", NA, NA,
  "Fau", "4G", "2022", NA, "Kna arv", "add species", NA,
  "Fau", "4G", "2022", NA, "Hypo mac", "add species", NA,
  "Fau", "4G", "2022", NA, "Tri pra", "add species", NA,
  "Fau", "4G", "2019, 2022", "Hie vul", "Hie umb", NA, NA,
  "Fau", "4GB", "2022", NA, "Lin vul", "add species", NA,
  "Fau", "5B", "2022", NA, "Vic cra", "add species", NA,
  "Fau", "5C", "2018", "Pla lan", "Pla med", NA, NA,
  "Fau", "5C", "2022", NA, "Hypo mac", "add species", NA,
  "Fau", "5C", "2022", NA, "Kna arv", "add species", NA,
  "Fau", "5GB", "2022", "Tri med", "Tri pra", NA, NA,
  "Fau", "5GB", "2019", "Hie sp", "Hie vul", NA, NA,
  # Gudmedalen
  "Gud", "12B", "2022", NA, "Eri uni", "add species", NA,
  "Gud", "12B", "2015", "Tof cal", "Tof pus", NA, NA,
  "Gud", "12C", "2018", "Tof cal", "Tof pus", NA, "Tof skal alltid være Tof pus i alle år på alle lokaliteter",
  "Gud", "12F", "2022", NA, "Agr cap", "add species", NA,
  "Gud", "12FB", "2018", "Car ech", "Car nor", NA, NA,
  "Gud", "12FB", "2018", "Car big", "Car vag", NA, NA,
  "Gud", "12G", "2018", "Vac myr", "Vac uli", NA, NA,
  "Gud", "12G", "2022", NA, "Pot ere", "add species", NA,
  "Gud", "12GB", "2015, 2022", "Gen sp", "Gen niv", NA, NA,
  "Gud", "13FB", "2019", "Car fla", "Car vag", NA, NA,
  "Gud", "13FB", "2019", "Agr cap", "Agr mer", NA, NA,
  "Gud", "15B", "2018", "Pot arg", "Pot cra", NA, NA,
  "Gud", "15B", "2015", "Gen sp", "Gen niv", NA, NA,
  "Gud", "15B", "2018", "Gen cam", "Gen niv", NA, NA,
  "Gud", "15F", "2019", "Car atro", "Car atr", NA, NA,
  "Gud", "15G", "2015", "Gen sp", "Gen niv", NA, NA,
  "Gud", "15C", "2016", NA, "Nar stri 15%", NA, NA,
  "Gud", "5F", "2019, 2022", NA, "Car big", "add species", NA,
  # Høgsete
  "Høg", "2B", "2017", "Car pul", "Car pil", NA, NA,
  "Høg", "2GB", "2017, 2018, 2019", "Gal sax", "Gal uli", NA, NA,
  "Høg", "4F", "2022", NA, "Ant odo", "add species", NA,
  "Høg", "4GB", "2022", NA, "Pot ere", "add species", NA,
  "Høg", "4GB", "2022", NA, "Rum ace", "add species", NA,
  "Høg", "4GB", "2022", NA, "Ver cha", "add species", NA,
  "Høg", "4GB", "2022", NA, "Ver off", "add species", NA,
  # Låvisdalen
  "Låv", "1B", "2017, 2019", "Ped sp", "Ped bor", NA, NA,
  "Låv", "1B", "2022", "Luz sp", "Luz spi", NA, NA,
  "Låv", "1C", "2017", "Ped sp", "Ped bor", NA, NA,
  "Låv", "1F", "2018", "Car sp", "Car big", NA, NA,
  "Låv", "1FB", "2019", "Car big", "Car fla", NA, NA,
  "Låv", "1GB", "2022", NA, "Alc sp", "add species", NA,
  "Låv", "2C", "2022", "Luz sp", "Luz spi", NA, NA,
  "Låv", "2FB", "2022", "Luz sp", NA, "delete", NA,
  "Låv", "2B", NA, "Ped sp", "Ped bor", "year missing in doc", NA,
  "Låv", "3B", "2017", "Luz sp", "Luz mul", NA, NA,
  "Låv", "3B", "2022", NA, "Sib pro", "add species", NA,
  "Låv", "3C", "2018", "Car big", "Car vag", NA, NA,
  "Låv", "3F", "2017", "Luz sp", "Luz spi", NA, NA,
  "Låv", "3FB", "2022", "Luz sp", "Luz spi", NA, NA,
  "Låv", "4C", NA, "Pyr sp", "Pyr min", "year missing in doc", NA,
  "Låv", "4F", "2017", "Luz mul", "Luz spi", NA, NA,
  "Låv", "4G", "2022", NA, "Pot cra", "add species", NA,
  # Øvstedalen
  "Øvs", "2C", "2019", "Hie sp", "Hie vul", NA, NA,
  "Øvs", "2G", "2017", NA, "Ver off", "add species", NA,
  "Øvs", "2G", "2017", NA, "Rum ace", "add species", NA,
  "Øvs", "3B", "2022", NA, "Ver off", "add species", NA,
  "Øvs", "3C", "2019", NA, "Ver off", "add species", NA,
  "Øvs", "3F", "2022", NA, "Car pil", "add species", NA,
  "Øvs", "3G", "2022", NA, "Cam rot", "add species", NA,
  "Øvs", "4F", "2022", NA, "Car pil", "add species", NA,
  "Øvs", "4F", "2022", NA, "Ant odo", "add species", NA,
  "Øvs", "4FB", "2022", NA, "Ant odo", "add species", NA,
  # Rambera
  "Ram", "4B", "2018", "Luz spi", "Luz mul", NA, NA,
  "Ram", "4B", "2019", "Alc sp", "Alc alp", NA, NA,
  "Ram", "4G", "2022", "Ran acr", "Ran rep", NA, NA,
  "Ram", "5GB", NA, NA, NA, NA, "too many years?",
  "Ram", "6B", "2017", "Ran acr", "Ran rep", NA, NA,
  "Ram", "6G", "2018, 2019", "Ran acr", "Ran rep", NA, NA,
  "Ram", "6GB", "2019", NA, "Ran rep", "add species", NA,
  "Ram", "6GB", "2019", NA, "Alc sp", "add species", NA,
  "Ram", "8B", "2017", NA, "Vio pal", "add species", NA,
  "Ram", "8B", "2017", NA, "Nar stri", "add species", NA,
  "Ram", "8G", "2017, 2019", "Ran acr", "Ran rep", NA, NA,
  "Ram", "8G", "2018, 2019, 2022", NA, "Leo aut", "add species", NA,
  "Ram", "8GB", "2015, 2018, 2019", NA, "Leo aut", "add species", NA,
  # Skjelingahaugen
  "Skj", "1B", "2022", NA, "Cam rot", "add species", NA,
  "Skj", "3B", "2022", NA, "Par pal", "add species", NA,
  "Skj", "3B", "2015", "Ver ser", "Ver alp", NA, "many places (4B)",
  "Skj", "3C", "2022", "Sed acr", "Sal her", NA, NA,
  # Ulvehaugen
  "Ulv", "1B", "2022", NA, NA, "mangler i 2022", NA,
  "Ulv", "1F", "2017", NA, "Phl alp", "add species", NA,
  "Ulv", "1F", "2017", NA, "Ave fle", "add species", NA,
  "Ulv", "2B", "2022", NA, "Agr cap", "add species", NA,
  "Ulv", "2B", "2019", NA, "Ant odo", "add species; del cover", NA,
  "Ulv", "2GB", "2019", "Fra ves", "Pot cra", NA, NA,
  "Ulv", "4C", "2019", "Fra ves", NA, "delete", NA,
  "Ulv", "4GB", "2022", NA, "Sal her", "add species", NA,
  # Veskre
  "Ves", "1G", "2022", NA, "Leo aut", "add species", NA,
  "Ves", "3B", "2022", "Tar sp", "Leo aut", NA, NA,
  "Ves", "3C", "2019", "Sal rep", "Sal sp", NA, NA,
  "Ves", "4B", "2017", NA, "Ran aur", "add species", NA,
  "Ves", "4GB", "2015, 2018", "Pyr rot", "Pyr min", NA, NA,
  "Ves", "4GB", "2022", NA, "Pyr min", "add species", NA,
  # Vikesland
  "Vik", "2GB", "2018", NA, "Ver off", "add species", NA,
  "Vik", "3C", "2022", NA, "Var sim", "Var sim i 2022?", NA,
  "Vik", "4FB", "2018", "Fes ovi", "Fes rub", NA, NA
)

stopifnot(identical(names(sheet1), names(corrections_2026)))

write_xlsx(
  list(
    Sheet1 = sheet1,
    `2026_corrections` = corrections_2026
  ),
  path = xlsx_path
)

message(
  "Wrote ", nrow(sheet1), " rows to Sheet1 and ",
  nrow(corrections_2026), " rows to 2026_corrections in ", xlsx_path
)
