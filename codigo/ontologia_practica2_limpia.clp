;;; ---------------------------------------------------------
;;; ontologia_practica2_limpia.clp
;;; Translated by owl2clips
;;; Translated to CLIPS from ontology ontologia_practica2_limpia.ttl
;;; :Date 29/11/2026 18:26:42

(defmodule MAIN (export ?ALL))

(defclass Ejercicio "Ejercicio puede (0..N) tener relaciones: contraindicado_para y recomendado_para, atributo nombre es el nombre limpio (sin _, etc)"
    (is-a USER)
    (role concrete)
    (pattern-match reactive)
    (multislot contraindicado_para
        (type INSTANCE)
        (create-accessor read-write))
    (multislot recomendado_para
        (type INSTANCE)
        (create-accessor read-write))
    (multislot trabaja_objetivo
        (type INSTANCE)
        (create-accessor read-write))
    (slot duracion_min
        (type INTEGER)
        (create-accessor read-write))
    (slot fase
        (type STRING)
        (create-accessor read-write))
    (slot intensidad
        (type STRING)
        (create-accessor read-write))
    (multislot material
        (type STRING)
        (create-accessor read-write))
    (slot nivel_minimo
        (type STRING)
        (create-accessor read-write))
    (slot nombre
        (type STRING)
        (create-accessor read-write))
)

(defclass ActividadComplementaria
    (is-a Ejercicio)
    (role concrete)
    (pattern-match reactive)
)

(defclass EjercicioAerobico
    (is-a Ejercicio)
    (role concrete)
    (pattern-match reactive)
)

(defclass EjercicioEquilibrio
    (is-a Ejercicio)
    (role concrete)
    (pattern-match reactive)
)

(defclass EjercicioFlexibilidad
    (is-a Ejercicio)
    (role concrete)
    (pattern-match reactive)
)

(defclass EjercicioFuerza
    (is-a Ejercicio)
    (role concrete)
    (pattern-match reactive)
)

(defclass Thing
    (is-a USER)
    (role concrete)
    (pattern-match reactive)
)

(defclass Objetivo
    (is-a Thing)
    (role concrete)
    (pattern-match reactive)
)

(defclass Condicion
    (is-a USER)
    (role concrete)
    (pattern-match reactive)
)

(defclass EnfermedadCronica
    (is-a Condicion)
    (role concrete)
    (pattern-match reactive)
)

(defclass LimitacionFisica
    (is-a Condicion)
    (role concrete)
    (pattern-match reactive)
)

(defclass Programa "nivel_programa admite: inicial/mejora/mantenimiento"
    (is-a USER)
    (role concrete)
    (pattern-match reactive)
    (multislot se_compone_de
        (type INSTANCE)
        (create-accessor read-write))
    (multislot tiene_objetivo
        (type INSTANCE)
        (create-accessor read-write))
    (slot nivel_programa
        (type STRING)
        (create-accessor read-write))
    (slot intensidad_maxima
        (type STRING)
        (create-accessor read-write))
    (slot num_dias
        (type INTEGER)
        (create-accessor read-write))
    (slot num_dias_max
        (type INTEGER)
        (create-accessor read-write))
    (slot duracion_sesion
        (type STRING)
        (create-accessor read-write))
)

(defclass Sesion "dia admite: 1..7"
    (is-a USER)
    (role concrete)
    (pattern-match reactive)
    (multislot tiene_calentamiento
        (type INSTANCE)
        (create-accessor read-write))
    (multislot tiene_complementario
        (type INSTANCE)
        (create-accessor read-write))
    (multislot tiene_enfriamiento
        (type INSTANCE)
        (create-accessor read-write))
    (multislot tiene_principal
        (type INSTANCE)
        (create-accessor read-write))
    (slot dia
        (type INTEGER)
        (create-accessor read-write))
    (slot duracion_total
        (type INTEGER)
        (create-accessor read-write))
    (slot duracion_sesion
        (type STRING)
        (create-accessor read-write))
)







(defclass Usuario "Usuario de la aplicación. Puede tener relación (0..N) padece_de (condición)"
    (is-a USER)
    (role concrete)
    (pattern-match reactive)
    (multislot padece_de
        (type INSTANCE)
        (create-accessor read-write))
    (multislot se_le_asigna
        (type INSTANCE)
        (create-accessor read-write))
    (slot caidas_previas
        (type SYMBOL)
        (create-accessor read-write))
    (slot dias_disponibles
        (type INTEGER)
        (create-accessor read-write))
    (slot edad
        (type INTEGER)
        (create-accessor read-write))
    (slot esfuerzo_percibido
        (type INTEGER)
        (create-accessor read-write))
    (slot dias_activos
        (type INTEGER)
        (create-accessor read-write))
    (slot meses_activo
        (type INTEGER)
        (create-accessor read-write))
    (slot peso
        (type INTEGER)
        (create-accessor read-write))
    (slot altura
        (type INTEGER)
        (create-accessor read-write))
    (slot inestabilidad_marcha
        (type SYMBOL)
        (create-accessor read-write))
    (slot mareo_al_levantarse
        (type SYMBOL)
        (create-accessor read-write))
    (multislot material_disponible
        (type STRING)
        (create-accessor read-write))
)


(definstances instances
    ([artrosis_rodilla] of LimitacionFisica
    )

    ([baile_suave] of ActividadComplementaria
         (contraindicado_para  [movilidad_reducida] [riesgo_caidas])
         (recomendado_para  [diabetes] [obesidad])
         (trabaja_objetivo  [equilibrio] [resistencia])
         (duracion_min  30)
         (fase  "complementaria")
         (intensidad  "moderada")
         (material  "ninguno")
         (nivel_minimo  "mejora")
         (nombre  "Baile suave")
    )

    ([banda_elastica_espalda] of EjercicioFuerza
         (recomendado_para  [dolor_lumbar] [osteoporosis])
         (trabaja_objetivo  [fortalecimiento_muscular])
         (duracion_min  15)
         (fase  "principal")
         (intensidad  "moderada")
         (material  "banda_elastica")
         (nivel_minimo  "mejora")
         (nombre  "Fortalecimiento de espalda con banda elástica")
    )

    ([bicicleta_estatica] of EjercicioAerobico
         (contraindicado_para  [dolor_lumbar])
         (recomendado_para  [artrosis_rodilla] [diabetes] [obesidad])
         (trabaja_objetivo  [resistencia])
         (duracion_min  20)
         (fase  "principal")
         (intensidad  "moderada")
         (material  "bicicleta")
         (nivel_minimo  "inicial")
         (nombre  "Bicicleta estática")
    )

    ([caminar_ritmo_moderado] of EjercicioAerobico
         (contraindicado_para  [movilidad_reducida])
         (recomendado_para  [diabetes] [enfermedad_cardiovascular] [hipertension] [obesidad])
         (trabaja_objetivo  [resistencia])
         (duracion_min  25)
         (fase  "principal")
         (intensidad  "moderada")
         (material  "ninguno")
         (nivel_minimo  "inicial")
         (nombre  "Caminar a ritmo moderado")
    )

    ([caminar_talon_punta] of EjercicioEquilibrio
         (contraindicado_para  [movilidad_reducida])
         (recomendado_para  [riesgo_caidas])
         (trabaja_objetivo  [equilibrio])
         (duracion_min  10)
         (fase  "principal")
         (intensidad  "moderada")
         (material  "ninguno")
         (nivel_minimo  "mejora")
         (nombre  "Caminar talón-punta")
    )

    ([diabetes] of EnfermedadCronica
    )

    ([dolor_lumbar] of LimitacionFisica
    )

    ([elevacion_brazos_pesas] of EjercicioFuerza
         (contraindicado_para  [hipertension] [enfermedad_cardiovascular])
         (recomendado_para  [movilidad_reducida] [osteoporosis])
         (trabaja_objetivo  [fortalecimiento_muscular])
         (duracion_min  15)
         (fase  "principal")
         (intensidad  "baja")
         (material  "pesas_ligeras")
         (nivel_minimo  "inicial")
         (nombre  "Elevación de brazos con pesas ligeras")
    )

    ([enfermedad_cardiovascular] of EnfermedadCronica
    )

    ([equilibrio] of Objetivo
    )

    ([equilibrio_apoyo_silla] of EjercicioEquilibrio
         (recomendado_para  [movilidad_reducida] [riesgo_caidas])
         (trabaja_objetivo  [equilibrio])
         (duracion_min  10)
         (fase  "principal")
         (intensidad  "baja")
         (material  "silla")
         (nivel_minimo  "inicial")
         (nombre  "Equilibrio con apoyo en silla")
    )

    ([estiramiento_piernas_sentado] of EjercicioFlexibilidad
         (recomendado_para  [dolor_lumbar] [movilidad_reducida])
         (trabaja_objetivo  [flexibilidad])
         (duracion_min  10)
         (fase  "enfriamiento")
         (intensidad  "baja")
         (material  "silla")
         (nivel_minimo  "inicial")
         (nombre  "Estiramiento de piernas sentado")
    )

    ([flexibilidad] of Objetivo
    )

    ([fortalecimiento_muscular] of Objetivo
    )

    ([hipertension] of EnfermedadCronica
    )

    ([jardineria_ligera] of ActividadComplementaria
         (contraindicado_para  [dolor_lumbar] [osteoporosis])
         (recomendado_para  [hipertension] )
         (trabaja_objetivo  [flexibilidad] [fortalecimiento_muscular])
         (duracion_min  30)
         (fase  "complementaria")
         (intensidad  "baja")
         (material  "ninguno")
         (nivel_minimo  "mejora")
         (nombre  "Jardinería ligera")
    )

    ([marcha_suave_sitio] of EjercicioAerobico
         (contraindicado_para  [movilidad_reducida])
         (recomendado_para  [diabetes] [hipertension])
         (trabaja_objetivo  [resistencia])
         (duracion_min  10)
         (fase  "calentamiento")
         (intensidad  "baja")
         (material  "ninguno")
         (nivel_minimo  "inicial")
         (nombre  "Marcha suave en el sitio")
    )

    ([movilidad_articular_suave] of EjercicioFlexibilidad
         (recomendado_para  [artrosis_rodilla] [movilidad_reducida])
         (trabaja_objetivo  [flexibilidad])
         (duracion_min  10)
         (fase  "calentamiento")
         (intensidad  "baja")
         (material  "ninguno")
         (nivel_minimo  "inicial")
         (nombre  "Movilidad articular suave")
    )

    ([movilidad_reducida] of LimitacionFisica
    )

    ([natacion_suave] of EjercicioAerobico
         (contraindicado_para  [problema_respiratorio])
         (recomendado_para  [artrosis_rodilla] [dolor_lumbar] [obesidad])
         (trabaja_objetivo  [flexibilidad] [resistencia])
         (duracion_min  30)
         (fase  "principal")
         (intensidad  "moderada")
         (material  "piscina")
         (nivel_minimo  "mejora")
         (nombre  "Natación suave")
    )

    ([obesidad] of EnfermedadCronica
    )

    ([osteoporosis] of EnfermedadCronica
    )

    ([paseo_social] of ActividadComplementaria
         (contraindicado_para  [movilidad_reducida])
         (recomendado_para  [diabetes] [enfermedad_cardiovascular] [obesidad])
         (trabaja_objetivo  [resistencia])
         (duracion_min  30)
         (fase  "complementaria")
         (intensidad  "baja")
         (material  "ninguno")
         (nivel_minimo  "mejora")
         (nombre  "Paseo social")
    )

    ([petanca] of ActividadComplementaria
         (recomendado_para  [hipertension] [movilidad_reducida])
         (trabaja_objetivo  [equilibrio] [flexibilidad])
         (duracion_min  40)
         (fase  "complementaria")
         (intensidad  "baja")
         (material  "ninguno")
         (nivel_minimo  "mejora")
         (nombre  "Petanca")
    )

    ([problema_respiratorio] of EnfermedadCronica
    )

    ([resistencia] of Objetivo
    )

    ([respiracion_relajacion] of EjercicioFlexibilidad
         (recomendado_para  [enfermedad_cardiovascular] [hipertension] [problema_respiratorio])
         (trabaja_objetivo  [flexibilidad])
         (duracion_min  10)
         (fase  "enfriamiento")
         (intensidad  "baja")
         (material  "ninguno")
         (nivel_minimo  "inicial")
         (nombre  "Respiración y relajación")
    )

    ([riesgo_caidas] of LimitacionFisica
    )

    ([sentadilla_en_silla] of EjercicioFuerza
         (contraindicado_para  [artrosis_rodilla])
         (recomendado_para  [movilidad_reducida] [osteoporosis])
         (trabaja_objetivo  [fortalecimiento_muscular])
         (duracion_min  15)
         (fase  "principal")
         (intensidad  "baja")
         (material  "silla")
         (nivel_minimo  "inicial")
         (nombre  "Sentadilla en silla")
    )

    ([taichi_suave] of ActividadComplementaria
         (recomendado_para  [artrosis_rodilla] [hipertension] [riesgo_caidas])
         (trabaja_objetivo  [equilibrio] [flexibilidad])
         (duracion_min  30)
         (fase  "complementaria")
         (intensidad  "baja")
         (material  "ninguno")
         (nivel_minimo  "mejora")
         (nombre  "Tai Chi suave")
    )

)
