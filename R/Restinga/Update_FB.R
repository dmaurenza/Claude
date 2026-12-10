# Dados da Flora e Funga do Brasil ----
# Carrega a base completa da Flora do Brasil (pacote florabr) e define a
# função update_fb(), que atualiza os nomes das espécies (sinônimo -> nome aceito).

library(florabr)
library(tidyverse)

# Pasta onde a base da Flora do Brasil fica salva
my_dir_flora <- file.path("./Data/Florabr")
if (!dir.exists(my_dir_flora)) dir.create(my_dir_flora)

# Download da base: rodar só quando quiser trocar de versão
# get_florabr(output_dir = my_dir_flora, # pasta onde salvar os dados
#             data_version = "latest",   # versão mais recente disponível
#             overwrite = TRUE,
#             solve_discrepancy = TRUE,
#             verbose = TRUE)

# Leitura da versão 393.433 (strings vazias viram NA)
flora_base <- data.table::fread(
  file.path(my_dir_flora, "393.433", "CompleteBrazilianFlora.gz"),
  na.strings = c("", "NA")
)

# update_fb() ----
# Entrada: vetor com nomes científicos.
# Atenção: a função usa o objeto `flora_base` criado acima, que precisa
# existir no ambiente antes de ser chamada.
# Saída: lista com 3 elementos
#   $All           -> dados da Flora do Brasil para os nomes encontrados,
#                     com a coluna extra `sp_final` (nome atualizado)
#   $Updated_Names -> nomes atualizados em ordem alfabética (sort() descarta os NA)
#   $Not_Found     -> nomes ausentes da base + sinônimos sem nome aceito
update_fb <- function(data){

  # Busca os nomes na base
  sp_data <- florabr::subset_species(data = flora_base, species = data)

  # Nomes de entrada que não aparecem nem como espécie nem como nome aceito
  nomes_encontrados <- c(sp_data$species, sp_data$acceptedName)
  nao_encontrados <- data[!data %in% nomes_encontrados]

  # Nome final: sinônimo recebe o nome aceito; o resto, gênero + epíteto
  sp_data <- sp_data %>%
    mutate(sp_final = if_else(taxonomicStatus == "Synonym",
                              acceptedName,
                              paste(genus, specificEpithet)))

  # Sinônimos sem nome aceito (sp_final = NA) entram como não encontrados
  nao_encontrados <- c(nao_encontrados, sp_data$species[is.na(sp_data$sp_final)])

  list(All           = sp_data,
       Updated_Names = sort(sp_data$sp_final),
       Not_Found     = nao_encontrados)
}
