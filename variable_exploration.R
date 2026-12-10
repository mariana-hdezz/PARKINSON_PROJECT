library(flextable)

# Demographic variables

metadata_demo <- metadata %>%
  select(identificador, edad, sexo, escolaridad, laboral, procedencia)

demo_table <- data.frame(Variable = names(metadata_demo),
                         Type = sapply(metadata_demo, class))

flextable(demo_table) %>%
  autofit()



# Disease parkinson disease characteristics

metadata_disease_char <- metadata %>%
  select(
    identificador,
    mc,
    diagnostico,
    edad_inicio,
    anos_evolucion,
    fenotipo,
    evolucion,
    evolucion_10,
    evolucion_15
  )

disease_char_table <- data.frame(Variable = names(metadata_disease_char),
                         Type = sapply(metadata_disease_char, class))

flextable(disease_char_table) %>%
  autofit()


# Disease onset variables

metadata_onset <- metadata %>%
  select(identificador,
         tipo_ep,
         tipo_epsimple,
         onset_group,
         early_event)

onset_table <- data.frame(Variable = names(metadata_onset),
                         Type = sapply(metadata_onset, class))

flextable(demo_table) %>%
  autofit()

# Treatment variables

metadata_tx <- metadata %>%
  select(identificador, ld, biperideno, anticolinergico, pmpx, ledd, dbs)

tx_table <- data.frame(Variable = names(metadata_tx),
                          Type = sapply(metadata_tx, class))

flextable(tx_table) %>%
  autofit()

# Comorbidities

metadata_comorb <- metadata %>%
  select(
    identificador,
    comorbilidad,
    tce,
    has,
    dm2,
    hipotiroidismo,
    evc,
    cardiopatia,
    neoplasia,
    saos,
    daltonismo
  )


comorb_table <- data.frame(Variable = names(metadata_comorb),
                           Type = sapply(metadata_comorb, class))

flextable(comorb_table) %>%
  autofit()


# Motor impairment

metadata_motor <- metadata %>%
  select(identificador, updrs3, estadio)

motor_table <- data.frame(Variable = names(metadata_motor),
                          Type = sapply(metadata_motor, class))

flextable(motor_table) %>%
  autofit()



# Cognitive performance

metadata_cog <- metadata %>%
  select(
    identificador,
    dig_dir_crudo,
    dig_dir_est,
    dig_inv_cru,
    dig_inv_est,
    rec_inm_libre,
    rec_inm_libre_est,
    rec_inm_claves,
    rec_inm_claves_est,
    rec_dif_libre,
    rec_dif_libre_est,
    rec_dif_claves,
    rec_dif_claves_est,
    apz_promedio,
    apz_promedio_est,
    curva_apz,
    apz_dif_crdo,
    apz_dif_est,
    trc,
    rompecabezas,
    rompecabez_est,
    abstraccion,
    abstraccion_est,
    denominacion,
    denominacion_est,
    vocabulario,
    vocabulario_est,
    fvf,
    fvf_est,
    fvs,
    fvs_est,
    tro,
    tmt_b,
    tmt_b_est
  )


cog_table <- data.frame(Variable = names(metadata_cog),
                        Type = sapply(metadata_cog, class))

flextable(cog_table) %>%
  autofit()


# Cognitive status and impairment

metadata_cog_status <- metadata %>%
  select(
    identificador,
    edo_cog_subjetivo,
    atencion_mt,
    memoria,
    f_visuoespaciales,
    f_ejecutivas,
    lenguaje,
    edo_cog2de,
    dcl,
    num_dominios2de,
    tipo_dcl2de
  )

cog_status_table <- data.frame(
  Variable = names(metadata_cog_status),
  Type = sapply(metadata_cog_status, class)
)

flextable(cog_status_table) %>%
  autofit()



# Cognitive status and impairment

metadata_cog_status <- metadata %>%
  select(
    identificador,
    edo_cog_subjetivo,
    atencion_mt,
    memoria,
    f_visuoespaciales,
    f_ejecutivas,
    lenguaje,
    edo_cog2de,
    dcl,
    num_dominios2de,
    tipo_dcl2de
  )

cog_status_table <- data.frame(
  Variable = names(metadata_cog_status),
  Type = sapply(metadata_cog_status, class)
)

flextable(cog_status_table) %>%
  autofit()


# Functional assessment

metadata_func <- metadata %>%
  select(identificador,
         sy_e,
         starts_with("brief_"),
         starts_with("abas_"))

metadata_fun_table <- data.frame(Variable = names(metadata_func),
                                 Type = sapply(metadata_func, class))

flextable(metadata_fun_table) %>%
  autofit()


# Depression and anxiety

metadata_affective <- metadata %>%
  select(identificador,
         idb,
         idb_categ,
         idb_categ_re,
         idea_suicida,
         starts_with("pas_"))

metadata_affective_table <- data.frame(Variable = names(metadata_affective),
                                 Type = sapply(metadata_affective, class))


flextable(metadata_affective_table) %>%
  autofit()


# Neuropsychiatric symptoms

metadata_psych <- metadata %>%
  select(
    identificador,
    delirios,
    alucinaciones,
    agitacion,
    depresion,
    ansiedad,
    regocijo,
    apatia,
    desinhibicion,
    irritabilidad,
    ama,
    sueno,
    apetito,
    inp_total
  )

metadata_psych_table <- data.frame(Variable = names(metadata_psych),
                                       Type = sapply(metadata_psych, class))

flextable(metadata_psych_table) %>%
  autofit()


# Impulse control disorders

metadata_tci <- metadata %>%
  select(identificador, tc_is, sdd, starts_with("tci_"))


metadata_tci_table <- data.frame(Variable = names(metadata_tci),
                                   Type = sapply(metadata_tci, class))

flextable(metadata_tci_table) %>%
  autofit()


sapply(metadata_func, class)

sapply(metadata_affective, class)

sapply(metadata_psych, class)

sapply(metadata_tci, class)
