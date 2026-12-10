# Pré-processamento da flora de Restinga ----
# Calcula os atributos da comunidade antes do impacto (pré) e na área de
# compensação (pós) e monta a tabela de entrada Entrada_DM_Restinga.csv.
# Linhas marcadas como "Conferência" só mostram informações no console e
# não alteram nenhum resultado.

library(tidyverse)

# Carrega `flora_base`, a função update_fb() e o pacote florabr
source("./R_Code/Functions/Update_FB.R")

# Lista de espécies zoocóricas (os nomes estão na coluna ".")
zoocoria <- read_csv("./Output/Zoocoria_final.csv")

# Áreas (ha) usadas na densidade e na tabela final
area_impacto     <- 2.1590
area_compensacao <- 0.27634576


# ==========================================================================
# RESTINGA PRÉ-IMPACTO ----
# ==========================================================================
restinga_pre <- read_csv("./Output/restinga_pre.csv")
glimpse(restinga_pre) # Conferência

## Espécies ameaçadas ----
# Conferência das categorias. O valor final foi definido manualmente
# a partir das duas listas abaixo.
table(restinga_pre$`IUCN conservation status`)
table(restinga_pre$`MMA conservation status`)

ameaçadas_IUCN <- restinga_pre %>%
  filter(`IUCN conservation status` %in% c("EN", "VU", "CR")) %>%
  distinct(`scientificName (Validated)`)

ameaçadas_MMA <- restinga_pre %>%
  filter(`MMA conservation status` %in% c("EN", "VU", "CR")) %>%
  distinct(`scientificName (Validated)`)

ameaçadas <- 4

## Espécies endêmicas ----
restinga_sp <- unique(restinga_pre$`scientificName (Validated)`)

# Conferência: nomes que não aparecem diretamente na base da Flora do Brasil
restinga_sp[!restinga_sp %in% flora_base$species]

sp_data <- update_fb(data = restinga_sp)

# Conferência das categorias disponíveis
unique(sp_data$All$biome)
unique(sp_data$All$endemism)
unique(sp_data$All$vegetation)

# Nativas, endêmicas do Brasil, só da Mata Atlântica e só de Restinga
endemicas <- sp_data$All %>%
  filter(origin     == "Native",
         endemism   == "Endemic",
         biome      == "Atlantic_Forest",
         vegetation == "Restinga") %>%
  nrow()

## Espécies arbóreas ou arbustivas ----
unique(sp_data$All$lifeForm) # Conferência

arboreas <- sp_data$All %>%
  filter(lifeForm %in% c("Shrub", "Shrub;Tree", "Tree")) %>%
  nrow()

## Altura ----
# ID do indivíduo extraído do occurrenceID ("Fuste_<indivíduo>_<fuste>").
# A coluna também é usada na seção de zoocoria.
restinga_pre <- restinga_pre %>%
  mutate(individualID = str_extract(occurrenceID, "(?<=Fuste_)\\d+(?=_)"))

# Fuste mais alto de cada indivíduo (por arquivo)
maior_fuste <- restinga_pre %>%
  filter(str_detect(occurrenceID, "^Fuste_\\d+_\\d+$")) %>%
  group_by(`File name`, individualID) %>%
  slice_max(order_by = `Height (m)`, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(`File name`, individualID, occurrenceID)

n_distinct(maior_fuste$individualID) # Conferência: nº de IDs de indivíduos

# Altura média usando apenas o fuste mais alto de cada indivíduo.
# Sem na.rm = TRUE, como no código original: qualquer NA gera NA.
altura <- restinga_pre %>%
  semi_join(maior_fuste, by = c("File name", "individualID", "occurrenceID")) %>%
  pull(`Height (m)`) %>%
  mean()

## Zoocoria ----
# Um registro por indivíduo
individuos <- restinga_pre %>%
  distinct(individualID, .keep_all = TRUE)

individuos %>% count(`scientificName (Validated)`) # Conferência

individuos_zoo <- individuos %>%
  filter(`scientificName (Validated)` %in% zoocoria$.)

abundance_zoo <- nrow(individuos_zoo) # informativo, não entra na tabela final
richness_zoo  <- n_distinct(individuos_zoo$`scientificName (Validated)`)

## Riqueza de espécies ----
riqueza <- n_distinct(restinga_pre$`scientificName (Validated)`)

## Resumo pré ----
# Densidade pré-impacto informada manualmente (ind/ha)
pre <- tibble(ameacada  = ameaçadas,
              endemica  = endemicas,
              arborea   = arboreas,
              zoocoria  = richness_zoo,
              riqueza   = riqueza,
              altura    = altura,
              densidade = 2635.479)


# ==========================================================================
# RESTINGA PÓS-COMPENSAÇÃO ----
# Os objetos intermediários da seção pré são reaproveitados (sobrescritos);
# os valores do pré já estão guardados em `pre`.
# ==========================================================================
restinga_pos <- read_csv("./Output/restinga_pos.csv")
glimpse(restinga_pos) # Conferência

## Espécies ameaçadas ----
table(restinga_pos$`IUCN conservation status`)
table(restinga_pos$`MMA conservation status`)

ameaçadas_IUCN <- restinga_pos %>%
  filter(`IUCN conservation status` %in% c("EN", "VU", "CR")) %>%
  distinct(`scientificName (Validated)`)

ameaçadas_MMA <- restinga_pos %>%
  filter(`MMA conservation status` %in% c("EN", "VU", "CR")) %>%
  distinct(`scientificName (Validated)`)

ameaçadas <- 0

## Espécies endêmicas ----
restinga_sp <- unique(restinga_pos$`scientificName (Validated)`)

restinga_sp[!restinga_sp %in% flora_base$species] # Conferência

sp_data <- update_fb(data = restinga_sp)

unique(sp_data$All$biome)      # Conferência
unique(sp_data$All$endemism)
unique(sp_data$All$vegetation)

endemicas <- sp_data$All %>%
  filter(origin     == "Native",
         endemism   == "Endemic",
         biome      == "Atlantic_Forest",
         vegetation == "Restinga") %>%
  nrow()

## Espécies arbóreas ou arbustivas ----
unique(sp_data$All$lifeForm) # Conferência

arboreas <- sp_data$All %>%
  filter(lifeForm %in% c("Shrub", "Shrub;Tree", "Tree")) %>%
  nrow()

## Altura ----
# Aqui cada linha já é um indivíduo: média direta (sem na.rm, como no original)
altura <- mean(restinga_pos$`Height (m)`)

## Zoocoria ----
# Um registro por occurrenceID
individuos <- restinga_pos %>%
  distinct(occurrenceID, .keep_all = TRUE)

individuos %>% count(`scientificName (Validated)`) # Conferência

individuos_zoo <- individuos %>%
  filter(`scientificName (Validated)` %in% zoocoria$.)

abundance_zoo <- nrow(individuos_zoo) # informativo, não entra na tabela final
richness_zoo  <- n_distinct(individuos_zoo$`scientificName (Validated)`)

## Densidade de indivíduos (ind/ha) ----
densidade <- nrow(restinga_pos) / area_compensacao

## Riqueza de espécies ----
riqueza <- n_distinct(restinga_pos$`scientificName (Validated)`)

## Resumo pós ----
pos <- tibble(ameacada  = ameaçadas,
              endemica  = endemicas,
              arborea   = arboreas,
              zoocoria  = richness_zoo,
              riqueza   = riqueza,
              altura    = altura,
              densidade = densidade)


# ==========================================================================
# TABELA DE ENTRADA DM ----
# ==========================================================================
# Valores de referência: o arquivo tem UMA linha, com uma coluna por atributo
reference <- read_csv("./Output/reference_restinga.csv")
colunas_name <- colnames(reference)

# Coloca pré e pós na mesma ordem de colunas da referência
pre <- pre %>% select(all_of(colunas_name))
pos <- pos %>% select(all_of(colunas_name))

# Cada linha da tabela é um atributo, na ordem de `colunas_name`.
# unlist() transforma a linha única de cada tabela em um vetor na mesma ordem.
final_table <- tibble(
  tipo = c("Espécies Ameaçadas", "Espécies Endêmicas", "Floresta de Restinga",
           "Floresta de Restinga", "Floresta de Restinga", "Floresta de Restinga",
           "Floresta de Restinga"),
  componente = c("Diversidade de espécies ameaçadas", "Diversidade de espécies endêmicas",
                 "Forma de vida arbórea", "Zoocoria", "Composição da comunidade",
                 "Estrutura da floresta", "Densidade de indivíduos"),
  Atributo      = colunas_name,
  Bi_imp        = unlist(reference, use.names = FALSE), # referência (impacto)
  Bi_off        = Bi_imp,                               # referência (compensação)
  M_pre_imp     = unlist(pre, use.names = FALSE),       # área impactada, antes
  M_pos_imp     = 0,                                    # área impactada, depois
  a_imp         = area_impacto,
  M_pre_off     = 0,                                    # compensação, antes
  M_pos_off     = unlist(pos, use.names = FALSE),       # compensação, depois
  a_off         = area_compensacao,
  incluir_vplbc = "Não"
)

write_csv(final_table, "./Output/Entrada_DM_Restinga.csv")
