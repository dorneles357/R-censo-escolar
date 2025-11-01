# Definir as capitais do Sul para excluir
capitais_sul <- c("CURITIBA", "FLORIANÓPOLIS", "PORTO ALEGRE")
# Criar base do interior do Sul
df_interior_sul <- df |>
  dplyr::filter(NO_REGIAO == "Sul",
         !NO_MUNICIPIO %in% capitais_sul)

# Verificar quantas escolas temos
nrow(df_interior_sul)


# Características básicas das escolas do interior sulista
caracteristicas_basicas <- df_interior_sul |>
  dplyr::summarise(
    Total_Escolas = dplyr::n(),
    # Distribuição por estado
    PR = sum(SG_UF == "PR"),
    SC = sum(SG_UF == "SC"), 
    RS = sum(SG_UF == "RS"),
    # Dependência administrativa
    Estadual = sum(TP_DEPENDENCIA == 2, na.rm = TRUE),
    Municipal = sum(TP_DEPENDENCIA == 3, na.rm = TRUE),
    Privada = sum(TP_DEPENDENCIA == 4, na.rm = TRUE),
    # Localização
    Urbana = sum(TP_LOCALIZACAO == 1, na.rm = TRUE),
    Rural = sum(TP_LOCALIZACAO == 2, na.rm = TRUE)
  )

print(caracteristicas_basicas)

# Análise de infraestrutura básica
infraestrutura <- df_interior_sul |>
  dplyr::summarise(
    # Saneamento básico
    Agua_Rede_Publica = mean(IN_AGUA_REDE_PUBLICA, na.rm = TRUE),
    Esgoto_Rede_Publica = mean(IN_ESGOTO_REDE_PUBLICA, na.rm = TRUE),
    Energia_Rede_Publica = mean(IN_ENERGIA_REDE_PUBLICA, na.rm = TRUE),
    
    # Espaços educacionais
    Biblioteca = mean(IN_BIBLIOTECA, na.rm = TRUE),
    Laboratorio_Ciencias = mean(IN_LABORATORIO_CIENCIAS, na.rm = TRUE),
    Laboratorio_Informatica = mean(IN_LABORATORIO_INFORMATICA, na.rm = TRUE),
    Quadra_Esportes = mean(IN_QUADRA_ESPORTES, na.rm = TRUE),
    
    # Tecnologia
    Internet = mean(IN_INTERNET, na.rm = TRUE),
    Banda_Larga = mean(IN_BANDA_LARGA, na.rm = TRUE),
    Computadores = mean(IN_COMPUTADOR, na.rm = TRUE)
  ) |>
  round(3)

print(infraestrutura)


# Comparar infraestrutura por localização
infra_urbano_rural <- df_interior_sul |>
  dplyr::group_by(TP_LOCALIZACAO) |>
  dplyr::summarise(
    n_escolas = dplyr::n(),
    Biblioteca = mean(IN_BIBLIOTECA, na.rm = TRUE),
    Laboratorio_Informatica = mean(IN_LABORATORIO_INFORMATICA, na.rm = TRUE),
    Internet = mean(IN_INTERNET, na.rm = TRUE),
    Quadra_Esportes = mean(IN_QUADRA_ESPORTES, na.rm = TRUE),
    Agua_Rede_Publica = mean(IN_AGUA_REDE_PUBLICA, na.rm = TRUE)
  ) |>
  dplyr::mutate(TP_LOCALIZACAO = ifelse(TP_LOCALIZACAO == 1, "Urbana", "Rural"))

print(infra_urbano_rural)


# Comparar entre os três estados
por_estado <- df_interior_sul |>
  dplyr::group_by(SG_UF) |>
  dplyr::summarise(
    n_escolas = dplyr::n(),
    # Infraestrutura
    Biblioteca = mean(IN_BIBLIOTECA, na.rm = TRUE),
    Internet = mean(IN_INTERNET, na.rm = TRUE),
    Laboratorio_Informatica = mean(IN_LABORATORIO_INFORMATICA, na.rm = TRUE),
    # Perfil
    Proporcao_Rural = mean(TP_LOCALIZACAO == 2, na.rm = TRUE),
    Proporcao_Municipal = mean(TP_DEPENDENCIA == 3, na.rm = TRUE)
  ) |>
  dplyr::arrange(desc(n_escolas))

print(por_estado)


# Gráfico 1: Distribuição por estado e localização
ggplot2::ggplot(df_interior_sul, ggplot2::aes(x = SG_UF, fill = factor(TP_LOCALIZACAO))) +
  ggplot2::geom_bar(position = "dodge") +
  ggplot2::labs(title = "Distribuição de Escolas do Interior do Sul por Estado e Localização",
       x = "Estado", y = "Número de Escolas",
       fill = "Localização") +
  ggplot2::scale_fill_manual(values = c("1" = "blue", "2" = "green"),
                    labels = c("Urbana", "Rural"))

# Gráfico 2: Infraestrutura por estado
infra_estado <- df_interior_sul |>
  dplyr::group_by(SG_UF) |>
  dplyr::summarise(
    Biblioteca = mean(IN_BIBLIOTECA, na.rm = TRUE),
    Internet = mean(IN_INTERNET, na.rm = TRUE),
    Laboratorio_Informatica = mean(IN_LABORATORIO_INFORMATICA, na.rm = TRUE),
    Quadra_Esportes = mean(IN_QUADRA_ESPORTES, na.rm = TRUE)
  ) |>
  tidyr::pivot_longer(cols = -SG_UF, names_to = "Recurso", values_to = "Proporcao")

ggplot2::ggplot(infra_estado, ggplot2::aes(x = SG_UF, y = Proporcao, fill = Recurso)) +
  ggplot2::geom_col(position = "dodge") +
  ggplot2::labs(title = "Infraestrutura das Escolas do Interior do Sul por Estado",
       x = "Estado", y = "Proporção de Escolas com Recurso")



# Perfil das matrículas
matriculas <- df_interior_sul |>
  dplyr::summarise(
    Media_Matriculas = mean(QT_MAT_BAS, na.rm = TRUE),
    Mediana_Matriculas = median(QT_MAT_BAS, na.rm = TRUE),
    Total_Matriculas = sum(QT_MAT_BAS, na.rm = TRUE),
    # Por modalidade
    Proporcao_Infantil = sum(QT_MAT_INF, na.rm = TRUE) / sum(QT_MAT_BAS, na.rm = TRUE),
    Proporcao_Fundamental = sum(QT_MAT_FUND, na.rm = TRUE) / sum(QT_MAT_BAS, na.rm = TRUE),
    Proporcao_Medio = sum(QT_MAT_MED, na.rm = TRUE) / sum(QT_MAT_BAS, na.rm = TRUE)
  )

print(matriculas)


# Educação do campo e indígena
caracteristicas_especificas <- df_interior_sul |>
  dplyr::summarise(
    Educacao_Indigena = sum(IN_EDUCACAO_INDIGENA == 1, na.rm = TRUE),
    Area_Rural_Com_Internet = sum(TP_LOCALIZACAO == 2 & IN_INTERNET == 1, na.rm = TRUE),
    Escolas_Pequenas = sum(QT_MAT_BAS < 50, na.rm = TRUE),
    #Escolas_Multisseriadas = sum(IN_LOCALIZACAO_DIFERENCIADA == 3, na.rm = TRUE)
  )

print(caracteristicas_especificas)