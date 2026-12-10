# Pré-processamento dos rivulídeos ----
# Calcula os atributos populacionais de Atlantirivulus maricensis (Ponto 11)
# em cada período, junta com os valores de referência e monta a tabela de
# entrada Entrada_DM_Rivulideos.csv.
# Linhas marcadas como "Conferência" só mostram informações no console e
# não alteram nenhum resultado.

library(tidyverse)
library(lubridate)

# Áreas (ha) usadas na tabela final
area_impacto     <- 0.5779   # área de supressão do brejo
area_compensacao <- 2.031511 # área de compensação/restauração do brejo


# Leitura e preparo dos dados ----
rivu <- read_csv("./Data/Ictio_manipulado.csv") %>%
  mutate(
    # Data no formato dia/mês/ano
    eventDate = dmy(eventDate),

    # Período amostral de cada registro. Datas fora dos intervalos ficam NA.
    Time = case_when(
      eventDate <  ymd("2018-07-01")                                ~ "M_pre_imp",
      eventDate >= ymd("2020-01-01") & eventDate < ymd("2020-12-31") ~ "M_pos_imp",
      eventDate >= ymd("2021-01-01") & eventDate < ymd("2021-12-31") ~ "M_pre_off",
      eventDate >= ymd("2022-01-01") & eventDate < ymd("2022-12-31") ~ "M_pos_off",
      TRUE ~ NA_character_
    )
  )

class(rivu$eventDate) # Conferência: deve ser "Date"

## Razão sexual ----
# Texto no formato "<machos> para <fêmeas>", com vírgula decimal.
# Essas colunas não entram na tabela final.
rivu <- rivu %>%
  mutate(
    sex_ratio = str_replace_all(`Sex_Ratio_(male:female)`, ",", "."),
    valores   = str_split(sex_ratio, "\\s*para\\s*"),
    machos_ratio = map_dbl(valores, ~ if (length(.x) == 2) as.numeric(.x[1]) else NA_real_),
    femeas_ratio = map_dbl(valores, ~ if (length(.x) == 2) as.numeric(.x[2]) else NA_real_)
  ) %>%
  select(-valores)

## Tamanho corporal ----
# Extrai todos os números de um texto e aplica `funcao` (min ou max),
# descartando NA e zeros
pegar_valor <- function(x, funcao) {
  numeros <- str_extract_all(x, "[0-9]+(\\.[0-9]+)?")
  map_dbl(numeros, function(v) {
    v <- as.numeric(v)
    v <- v[!is.na(v) & v > 0]
    if (length(v) == 0) NA_real_ else funcao(v)
  })
}

rivu <- rivu %>%
  mutate(
    # Tamanho = média entre o menor e o maior valor informado
    femea_size   = (pegar_valor(`Female_Body_Size_(mm)`, min) +
                    pegar_valor(`Female_Body_Size_(mm)`, max)) / 2,
    macho_size   = (pegar_valor(`Male_Body_Size_(mm)`, min) +
                    pegar_valor(`Male_Body_Size_(mm)`, max)) / 2,
    juvenil_size = (pegar_valor(`Juvenile_Total_Length_(mm)`, min) +
                    pegar_valor(`Juvenile_Total_Length_(mm)`, max)) / 2,

    # Abundância e proporções
    Abundance_adults  = Abundance_Male + Abundance_Female,
    proporcao_femeas  = Abundance_Female / Abundance_adults,
    proporcao_juvenis = Abundance_Juvenis / (Abundance_Juvenis + Abundance_adults)
  )


# Atlantirivulus maricensis, Ponto 11 ----
# Média de cada atributo por período (registros sem período são excluídos)
atlantis_calc <- rivu %>%
  filter(scientificName_validated == "Atlantirivulus maricensis",
         locality == "Ponto 11",
         !is.na(Time)) %>%
  group_by(Time) %>%
  summarise(total_abund       = mean(Abundance, na.rm = TRUE),
            abund_adults      = mean(Abundance_adults, na.rm = TRUE),
            abund_macho       = mean(Abundance_Male, na.rm = TRUE),
            abund_femea       = mean(Abundance_Female, na.rm = TRUE),
            abund_juv         = mean(Abundance_Juvenis, na.rm = TRUE),
            size_macho        = mean(macho_size, na.rm = TRUE),
            size_femea        = mean(femea_size, na.rm = TRUE),
            size_juv          = mean(juvenil_size, na.rm = TRUE),
            density           = mean(`Density_(ind/m2)`, na.rm = TRUE),
            proporcao_femeas  = mean(proporcao_femeas, na.rm = TRUE),
            proporcao_juvenis = mean(proporcao_juvenis, na.rm = TRUE))

# Uma linha por atributo e uma coluna por período
atlantis_table <- atlantis_calc %>%
  pivot_longer(-Time, names_to = "variable", values_to = "value") %>%
  pivot_wider(names_from = Time, values_from = value)


# Valores de referência ----
# Média dos estudos de referência. A densidade é informada manualmente.
ref <- read_csv("./Data/Ref_Rivulideos.csv") %>%
  mutate(size_macho = (min_macho + max_macho) / 2,
         size_femea = (min_femea + max_femea) / 2) %>%
  summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE))) %>%
  mutate(density = 1.97) %>%
  select(abund_adults     = total_adultos,
         abund_macho      = Macho,
         abund_femea      = Femea,
         size_macho,
         size_femea,
         density,
         proporcao_femeas = Proporção_femeas) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "Bi_imp") %>%
  mutate(Bi_off = Bi_imp) # mesma referência para impacto e compensação


# Tabela final ----
final_table <- atlantis_table %>%
  left_join(ref, by = "variable") %>%
  # Mantém só os atributos que têm valor de referência
  filter(!is.na(Bi_imp)) %>%
  mutate(a_imp = area_impacto,
         a_off = area_compensacao,
         tipo  = "Rivulideos",
         componente = if_else(variable %in% c("abund_adults", "abund_macho",
                                              "abund_femea", "density"),
                              "Tamanho Populacional",
                              "Estrutura Populacional")) %>%
  rename(atributo = variable) %>%
  relocate(tipo, componente, atributo) %>%
  arrange(componente) %>%
  # Abundância de machos e de fêmeas sai; fica só a de adultos
  filter(!atributo %in% c("abund_macho", "abund_femea")) %>%
  # Nomes finais dos atributos, trocados pelo nome (não pela posição)
  mutate(atributo = recode(atributo,
                           size_macho       = "Tamanhos_machos",
                           size_femea       = "Tamanho_femeas",
                           proporcao_femeas = "Proporcao_femeas_(F/F+M)",
                           abund_adults     = "Abundancia_adultos"),
         incluir_vplbc = "Não")

write_csv(final_table, "./Output/Entrada_DM_Rivulideos.csv")
