# Valores de referência da Restinga (Menezes et al. 2010) ----
# Calcula os atributos da comunidade de referência a partir da lista de
# espécies do artigo e salva ./Output/reference_restinga.csv.
# A ordem das colunas desse arquivo define a ordem dos atributos na tabela
# final do script Pre_processing_Plantas_Restinga.R.

library(tidyverse)
library(iucnredlist)

# Carrega `flora_base`, a função update_fb() e o pacote florabr
source("./R_Code/Functions/Update_FB.R")

# Lista de espécies zoocóricas (os nomes estão na coluna ".")
zoocoria <- read_csv("Output/Zoocoria_final.csv")


# Lista de espécies do artigo ----
# sp_final = gênero + epíteto (descarta autor e demais palavras)
sp <- read_csv("Data/Menezes Lista Especies.csv") %>%
  mutate(sp_final = paste(word(Species, 1), word(Species, 2))) %>%
  filter(Species != "Cybianthus sp. nova")

# Corrige a grafia dos nomes com base na Flora do Brasil
sp_check <- florabr::check_names(flora_base, sp$sp_final)

# Atualiza a taxonomia (sinônimo -> nome aceito)
menezes_fb <- update_fb(data = sp_check$Suggested_name)


# Zoocoria ----
n_zoocoria <- menezes_fb$All %>%
  filter(sp_final %in% zoocoria$.) %>%
  nrow()


# Espécies ameaçadas ----

## IUCN ----
# A chave da API fica fora do código: guarde-a no arquivo .Renviron com a
# linha IUCN_REDLIST_KEY=sua_chave e reinicie o R.
api <- init_api(Sys.getenv("IUCN_REDLIST_KEY"))

# Gênero e epíteto de cada espécie, sem nomes incompletos (sp., cf., aff.)
# e sem repetições, para não consultar a mesma espécie duas vezes
menezes_validas <- menezes_fb$All %>%
  mutate(genus   = word(sp_final, 1),
         species = word(sp_final, 2)) %>%
  filter(!is.na(genus),
         !is.na(species),
         !str_detect(species, "^(sp|spp|cf|aff)\\.?$")) %>%
  distinct(genus, species)

# Consulta à IUCN, espécie por espécie. O tryCatch evita que uma espécie
# não encontrada (erro HTTP 404) interrompa o loop. Fica só a avaliação
# mais recente (latest == TRUE), junto com o nome consultado.
resultados <- map2_dfr(menezes_validas$genus, menezes_validas$species, function(g, s) {
  tryCatch({
    res <- assessments_by_name(api, genus = g, species = s)
    if (nrow(res) > 0) {
      res %>%
        filter(latest == TRUE) %>%
        mutate(genus_query = g, species_query = s)
    } else {
      NULL
    }
  }, error = function(e) {
    message(paste("Não encontrado ou erro em:", g, s))
    NULL
  })
})

menezes_ameaçadas_iucn <- resultados %>%
  filter(red_list_category_code %in% c("EN", "VU", "CR"))

nrow(menezes_ameaçadas_iucn) # Conferência: nº de registros ameaçados na IUCN

## MMA (Portaria 2021) ----
# Atualiza a taxonomia da lista oficial para comparar com os mesmos nomes
mma <- read_csv2("Data/flora-ameacada-2021.csv")
mma_fb <- update_fb(mma$`Espécie (FB 2020)`)

menezes_ameaçadas_mma <- menezes_fb$All %>%
  filter(sp_final %in% mma_fb$Updated_Names)

nrow(menezes_ameaçadas_mma) # Conferência: nº de registros ameaçados no MMA

## Total ----
# Espécies ameaçadas em pelo menos uma das listas (sem repetir nomes)
n_ameaçadas <- n_distinct(c(menezes_ameaçadas_iucn$taxon_scientific_name,
                            menezes_ameaçadas_mma$sp_final))


# Espécies endêmicas ----
# Nativas, endêmicas do Brasil, só da Mata Atlântica e só de Restinga
n_endemicas <- menezes_fb$All %>%
  filter(origin     == "Native",
         endemism   == "Endemic",
         biome      == "Atlantic_Forest",
         vegetation == "Restinga") %>%
  nrow()


# Espécies arbóreas ou arbustivas ----
n_arboreas <- menezes_fb$All %>%
  filter(lifeForm %in% c("Shrub", "Shrub;Tree", "Tree")) %>%
  nrow()


# Valores retirados do artigo ----
# Estrutura comunitária e amplitude ecológica do componente lenhoso de uma
# floresta de restinga mal drenada no sudeste do Brasil.
# Acta bot. bras. 24(3): 825-839. 2010.
riqueza   <- 57
densidade <- 2446
altura    <- 8.5


# Tabela final ----
# Não mude a ordem das colunas: ela é usada no script de pré-processamento
menezes <- data.frame(riqueza   = riqueza,
                      altura    = altura,
                      densidade = densidade,
                      zoocoria  = n_zoocoria,
                      ameacada  = n_ameaçadas,
                      endemica  = n_endemicas,
                      arborea   = n_arboreas)

write_csv(menezes, "./Output/reference_restinga.csv")
