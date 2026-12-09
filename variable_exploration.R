
# Demographic variables

metadata_demo <- metadata %>%
  select(identificador, edad, sexo, escolaridad, laboral, procedencia)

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


# Disease onset variables

metadata_onset <- metadata %>%
  select(identificador,
         tipo_ep,
         tipo_epsimple,
         onset_group,
         early_event)


# Treatment variables

metadata_tx <- metadata %>%
  select(identificador, ld, biperideno, anticolinergico, pmpx, ledd, dbs)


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


# Motor impairment

metadata_motor <- metadata %>%
  select(identificador, updrs3, estadio)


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


