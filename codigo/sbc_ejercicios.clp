;;; =========================================================
;;; PASO 1: MAIN, ADQUISICIÓN (PREGUNTAS) Y ANÁLISIS (ABSTRACCION)
;;; Compatible con CLIPS 6.4.2
;;; =========================================================


;; Plantilla intermedia para las hipótesis de la Clasificación Heurística
(deftemplate MAIN::perfil-abstracto
   (slot grupo-edad (type STRING) (default ""))
   (slot escala-borg (type STRING) (default ""))
   (slot nivel-forma (type STRING) (default ""))
   (slot obesidad-por-imc (type SYMBOL) (default FALSE))
   (slot limitacion-articular (type SYMBOL) (default FALSE))
   (slot limitacion-respiratoria (type SYMBOL) (default FALSE))
   (slot riesgo-cardiometabolico (type SYMBOL) (default FALSE))
   (slot riesgo-caidas (type SYMBOL) (default FALSE))
   (slot riesgo-caidas-alto (type SYMBOL) (default FALSE))
   (slot mareo-postural (type SYMBOL) (default FALSE))
   (slot fragilidad-muscular (type SYMBOL) (default FALSE))
   (slot carga-patologica (type STRING) (default ""))
   (slot categoria-peso (type STRING) (default ""))
   (multislot condiciones-activas(default (create$)))
)

;;-----------------------------------------------------------
;; FUNCIONES AUXILIARES DE ENTRADA (Validación robusta)
;;-----------------------------------------------------------

(deffunction MAIN::ask-question (?question $?allowed-values)
   (print ?question)
   (bind ?answer (read))
   (if (lexemep ?answer) then
      (bind ?answer (lowcase ?answer))
   )
   (while (not (member$ ?answer ?allowed-values)) do
      (println "  [!] Valor no valido. Opciones permitidas: " ?allowed-values)
      (print ?question)
      (bind ?answer (read))
      (if (lexemep ?answer) then
         (bind ?answer (lowcase ?answer))
      )
   )
   ?answer
)

(deffunction MAIN::yes-or-no-p (?question)
   (bind ?response (ask-question ?question si no s n))
   (if (or (eq ?response si) (eq ?response s))
      then TRUE
      else FALSE)
)

(deffunction MAIN::ask-int (?question ?min ?max)
   (print ?question)
   (bind ?answer (read))
   (while (or (not (integerp ?answer)) (< ?answer ?min) (> ?answer ?max)) do
      (println "  [!] Introduce un numero entero entre " ?min " y " ?max ".")
      (print ?question)
      (bind ?answer (read)))
   ?answer
)

;;-----------------------------------------------------------
;; CONTROL DE FLUJO EN MAIN
;;-----------------------------------------------------------

(defrule MAIN::iniciar-sistema
   (declare (salience 10))
   =>
   (println crlf "===============================================================")
   (println "   SISTEMA BASADO EN EL CONOCIMIENTO: EJERCICIO FISICO (>65)")
   (println "===============================================================" crlf)
   (focus PREGUNTAS ABSTRACCION CH FILTRADO PLANIFICACION SALIDA)
)

;;; =========================================================
;;; MÓDULO 1: PREGUNTAS (Adquisición de evidencias)
;;; =========================================================

(defmodule PREGUNTAS
   (import MAIN ?ALL)
   (export ?ALL)
)


(defrule PREGUNTAS::entrevistar-usuario
   (not (object (is-a Usuario)))
   =>
   ;; --- Datos personales ---
   (println "--- DATOS PERSONALES ---")
   (bind ?edad (ask-int "1. Edad (65-110): " 65 110))

   ;; --- Actividad fisica actual (se usa para inferir el nivel de forma, A4) ---
   (println crlf "--- ACTIVIDAD FISICA ACTUAL ---")
   (println "2. Cuantos dias a la semana hace al menos 20 minutos seguidos")
   (println "   de actividad fisica (caminar a buen ritmo, nadar, bici, gimnasia...)?")
   (bind ?dias-act (ask-int "   Dias (0-7): " 0 7))
   (if (> ?dias-act 0)
      then
         (println "3. Cuantos meses lleva haciendolo de forma regular?")
         (bind ?meses (ask-int "   Meses (0 si menos de un mes): " 0 600))
      else
         (bind ?meses 0))

   (println crlf "4. Cuantos dias a la semana puede dedicar al programa?")
   (bind ?dias (ask-int "   Dias (3-7): " 3 7))

   ;; --- Esfuerzo percibido (escala 1-10, A2) ---
   (println crlf "5. Cuando camina a su ritmo normal durante 10 minutos, cuanto esfuerzo siente?")
   (println "    1 = ninguno, como estar sentado")
   (println "    3 = muy suave, podria cantar")
   (println "    5 = moderado, podria hablar con frases completas pero no cantar")
   (println "    7 = intenso, solo podria decir frases cortas")
   (println "   10 = maximo, no podria continuar")
   (bind ?esfuerzo (ask-int "   Esfuerzo (1-10): " 1 10))

      ;; --- Equilibrio y estabilidad (riesgo de caidas, A8, A13, A14) ---
   (println crlf "--- EQUILIBRIO Y ESTABILIDAD ---")
   (println "6. En el ultimo ano, ha acabado alguna vez en el suelo sin querer")
   (println "   (por un tropiezo, un resbalon, un mareo...)?")
   (bind ?caidas (yes-or-no-p "   (si/no): "))
   (println "7. Cuando camina por casa o por la calle, siente que necesita agarrarse")
   (println "   a muebles, paredes o a otra persona para ir seguro/a?")
   (bind ?inestable (yes-or-no-p "   (si/no): "))
   (println "8. Le pasa a menudo que se marea o se le nubla la vista")
   (println "   al levantarse de la cama o de una silla?")
   (bind ?mareo (yes-or-no-p "   (si/no): "))

   ;; --- Peso y altura (IMC, A11) ---
   (println crlf "--- PESO Y ALTURA ---")
   (println "   Si no los sabe con seguridad, indique una estimacion.")
   (bind ?peso (ask-int "9. Peso en kg (30-250): " 30 250))
   (bind ?altura (ask-int "10. Altura en cm (120-220): " 120 220))

   ;; --- Patologias y limitaciones ---
   (println crlf "--- PATOLOGIAS Y LIMITACIONES ---")
   (println "11. Introduzca el numero de cada patologia que tenga, una por linea.")
   (println "   Cuando termine, introduzca 0.")
   (println "")
   (println "   1. Diabetes                     6. Problema respiratorio")
   (println "   2. Enfermedad cardiovascular    7. Artrosis de rodilla")
   (println "   3. Hipertension                 8. Dolor lumbar")
   (println "   4. Obesidad                     9. Movilidad reducida")
   (println "   5. Osteoporosis                 0. Terminar")
   (println "")

   (bind ?condiciones (create$))
   (bind ?opcion (ask-int "   Opcion (0 para terminar): " 0 9))
   (while (<> ?opcion 0) do
      (bind ?inst
         (switch ?opcion
            (case 1 then [diabetes])
            (case 2 then [enfermedad_cardiovascular])
            (case 3 then [hipertension])
            (case 4 then [obesidad])
            (case 5 then [osteoporosis])
            (case 6 then [problema_respiratorio])
            (case 7 then [artrosis_rodilla])
            (case 8 then [dolor_lumbar])
            (case 9 then [movilidad_reducida])))
      (if (not (member$ ?inst ?condiciones)) then
         (bind ?condiciones (create$ ?condiciones ?inst))
         (println "   -> Añadida: " ?inst))
      (bind ?opcion (ask-int "   Otra opcion (0 para terminar): " 0 9)))

   ;; --- Material disponible (poda por material, FILTRADO) ---
   (println crlf "--- MATERIAL ---")
   (println "12. Que material tiene o estaria dispuesto/a a conseguir?")
   (println "    Introduzca un numero por linea. Cuando termine, introduzca 0.")
   (println "    (Los ejercicios sin material o con una silla estan siempre disponibles.)")
   (println "")
   (println "   1. Banda elastica               3. Bicicleta estatica")
   (println "   2. Pesas ligeras                4. Acceso a piscina")
   (println "   0. Terminar")
   (println "")
   (bind ?material (create$ "ninguno" "silla"))
   (bind ?opcion (ask-int "   Opcion (0 para terminar): " 0 4))
   (while (<> ?opcion 0) do
      (bind ?m
         (switch ?opcion
            (case 1 then "banda_elastica")
            (case 2 then "pesas_ligeras")
            (case 3 then "bicicleta")
            (case 4 then "piscina")))
      (if (not (member$ ?m ?material)) then
         (bind ?material (create$ ?material ?m))
         (println "   -> Añadido: " ?m))
      (bind ?opcion (ask-int "   Otra opcion (0 para terminar): " 0 4)))


   (make-instance [usuario_actual] of Usuario
      (edad ?edad)
      (dias_activos ?dias-act)
      (meses_activo ?meses)
      (peso ?peso)
      (altura ?altura)
      (dias_disponibles ?dias)
      (esfuerzo_percibido ?esfuerzo)
      (caidas_previas ?caidas)
      (inestabilidad_marcha ?inestable)
      (mareo_al_levantarse ?mareo)
      (material_disponible ?material)
      (padece_de ?condiciones))

   (println crlf "[OK] Perfil de usuario registrado correctamente." crlf)
)

;;; =========================================================
;;; MÓDULO 2: ABSTRACCION
;;; =========================================================

(defmodule ABSTRACCION
   (import MAIN ?ALL)
   (export ?ALL))

;; --- FASE 2.1: ABSTRACCIÓN DE DATOS ---

(defrule ABSTRACCION::inicializar-perfil-abstracto
   (declare (salience 100))
   (object (is-a Usuario))
   (not (perfil-abstracto))
   =>
   (assert (perfil-abstracto))
)

;;; A1. grupo_edad
;;; 65-74 -> avanzada_ligera | 75-84 -> avanzada | >=85 -> muy_avanzada

(defrule ABSTRACCION::A1-grupo-edad-avanzada-ligera
   (declare (salience 50))
   ?u <- (object  (is-a Usuario)
                  (edad ?e&:(and (>= ?e 65) (<= ?e 74)))
         )
   ?p <- (perfil-abstracto (grupo-edad ""))
   =>
   (modify ?p 
      (grupo-edad "avanzada_ligera")
   )
)

(defrule ABSTRACCION::A1-grupo-edad-avanzada
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (edad ?e&:(and (>= ?e 75) (<= ?e 84)))
         )
   ?p <- (perfil-abstracto (grupo-edad ""))
   =>
   (modify ?p (grupo-edad "avanzada"))
)

(defrule ABSTRACCION::A1-grupo-edad-muy-avanzada
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (edad ?e&:(>= ?e 85))
         )
   ?p <- (perfil-abstracto (grupo-edad ""))
   =>
   (modify
    ?p (grupo-edad "muy_avanzada"))
)


;;; A2. nivel-borg
(defrule ABSTRACCION::A2-escala-borg-esfuerzo-minimo
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (esfuerzo_percibido ?b&:(and (>= ?b 1) (<= ?b 3)))
         )
   ?p <- (perfil-abstracto (escala-borg ""))
   =>
   (modify ?p (escala-borg "esfuerzo_minimo"))
)

(defrule ABSTRACCION::A2-escala-borg-esfuerzo-moderado
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (esfuerzo_percibido ?b&:(and (>= ?b 4) (<= ?b 6)))
         )
   ?p <- (perfil-abstracto (escala-borg ""))
   =>
   (modify ?p (escala-borg "esfuerzo_moderado"))
)

(defrule ABSTRACCION::A2-escala-borg-esfuerzo-elevado
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (esfuerzo_percibido ?b&:(and (>= ?b 7) (<= ?b 10)))
         )
   ?p <- (perfil-abstracto (escala-borg ""))
   =>
   (modify ?p (escala-borg "esfuerzo_elevado"))
)

;;; A3. carga_patologica
;;; 0-1 -> baja | 2-3 -> media | >=4 -> alta
(deffunction puntos-patologia (?p)
   (switch ?p
      (case [enfermedad_cardiovascular] then 3)
      (case [diabetes]                  then 2)
      (case [problema_respiratorio]     then 2)
      (case [movilidad_reducida]        then 2)
      (case [hipertension]              then 1)
      (case [obesidad]                  then 1)
      (case [osteoporosis]              then 1)
      (case [artrosis_rodilla]          then 1)
      (case [dolor_lumbar]              then 1)
      (default 0)
   )
)

(deffunction suma-puntos ($?lista)
   (bind ?total 0)
   (progn$ (?p ?lista)
      (bind ?total (+ ?total (puntos-patologia ?p))))
   ?total
)

(defrule ABSTRACCION::A3-carga-patologica-alta
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (padece_de $?pat))
   (test (>= (suma-puntos $?pat) 4))
   ?p <- (perfil-abstracto (carga-patologica ""))
   =>
   (modify ?p (carga-patologica "alta"))
)

(defrule ABSTRACCION::A3-carga-patologica-media
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (padece_de $?pat))
   (test (and (>= (suma-puntos $?pat) 2)
              (<  (suma-puntos $?pat) 4)))
   ?p <- (perfil-abstracto (carga-patologica ""))
   =>
   (modify ?p (carga-patologica "media"))
)

(defrule ABSTRACCION::A3-carga-patologica-baja
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (padece_de $?pat))
   (test (< (suma-puntos $?pat) 2))
   ?p <- (perfil-abstracto (carga-patologica ""))
   =>
   (modify ?p (carga-patologica "baja"))
)


;;; A4. nivel_forma
;;; Se infiere de la actividad que la persona hace realmente, no de una autoevaluacion.
;;; Fuente: Guia de prescripcion de EF en pacientes con riesgo cardiovascular (tabla X, ACSM):
;;;   - fase inicial: semanas 1 a 6; entrenar menos de 2 dias/semana no mejora la forma.
;;;   - fase de mejora: de la semana 6 a los 6 meses.
;;;   - fase de mantenimiento: a partir de los 6 meses, 4-5 sesiones/semana.
;;; Un esfuerzo percibido elevado al caminar fuerza el nivel inicial (criterio conservador).
(defrule ABSTRACCION::A4-nivel-forma-inicial
   (declare (salience 40))
   (object (is-a Usuario) (dias_activos ?d) (meses_activo ?m))
   ?p <- (perfil-abstracto (nivel-forma "") (escala-borg ?nb&~""))
   (test (or (eq ?nb "esfuerzo_elevado")
             (< ?d 2)
             (< ?m 2)))
   =>
   (modify ?p (nivel-forma "inicial"))
)

(defrule ABSTRACCION::A4-nivel-forma-mantenimiento
   (declare (salience 40))
   (object (is-a Usuario) (dias_activos ?d&:(>= ?d 4)) (meses_activo ?m&:(>= ?m 6)))
   ?p <- (perfil-abstracto (nivel-forma "") (escala-borg ?nb&~""&~"esfuerzo_elevado"))
   =>
   (modify ?p (nivel-forma "mantenimiento"))
)

(defrule ABSTRACCION::A4-nivel-forma-mejora
   (declare (salience 40))
   (object (is-a Usuario) (dias_activos ?d&:(>= ?d 2)) (meses_activo ?m&:(>= ?m 2)))
   ?p <- (perfil-abstracto (nivel-forma "") (escala-borg ?nb&~""&~"esfuerzo_elevado"))
   (test (or (< ?d 4) (< ?m 6)))
   =>
   (modify ?p (nivel-forma "mejora"))
)

;;; A5. limitacion_articular 
(defrule ABSTRACCION::A5-limitacion-articular
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (padece_de $?conds))
   (test (or (member$ [artrosis_rodilla] $?conds)
             (member$ [dolor_lumbar] $?conds)
             (member$ [movilidad_reducida] $?conds)))
   ?p <- (perfil-abstracto (limitacion-articular FALSE))
   =>
   (modify ?p (limitacion-articular TRUE))
)

;;; A6. riesgo_cardiometabolico 
(defrule ABSTRACCION::A6-riesgo-cardiometabolico
   (declare (salience 50))
   ?u <- (object (is-a Usuario)
                 (padece_de $?conds))
   (test (or (member$ [diabetes] $?conds)
             (member$ [enfermedad_cardiovascular] $?conds)
             (member$ [hipertension] $?conds)
             (member$ [obesidad] $?conds)))
   ?p <- (perfil-abstracto (riesgo-cardiometabolico FALSE))
   =>
   (modify ?p (riesgo-cardiometabolico TRUE))
)

;;; A7. fragilidad_muscular 
(defrule ABSTRACCION::A7-fragilidad-muscular
   (declare (salience 30))
   ?p <- (perfil-abstracto (nivel-forma ?nf&~"")
                           (grupo-edad ?ge)
                           (escala-borg ?nb&~"")
                           (limitacion-respiratoria ?lr)
                           (categoria-peso ?cpz&~"")
                           (fragilidad-muscular FALSE))
   (test (or (eq ?ge "muy_avanzada")
             ?lr
             (eq ?cpz "bajo_peso")
             (eq ?nb "esfuerzo_elevado")
             (and (eq ?ge "avanzada") (eq ?nf "inicial"))))
   =>
   (modify ?p (fragilidad-muscular TRUE))
)

;;; A8. riesgo_caidas
;;; Riesgo de caer o de sufrir consecuencias graves al caer.
;;; La osteoporosis no aumenta la probabilidad de caída, pero sí el riesgo
;;; de fractura, por lo que se aplican las mismas precauciones (criterio conservador).
(defrule ABSTRACCION::A8-riesgo-caidas
   (declare (salience 20))
   ?u <- (object  (is-a Usuario)
                  (caidas_previas ?c)
                  (inestabilidad_marcha ?inm)
                  (padece_de $?conds)
         )
   ?p <- (perfil-abstracto (mareo-postural ?mp)
                           (grupo-edad ?ge)
                           (fragilidad-muscular ?fm)
                           (limitacion-articular ?la)
                           (escala-borg ?nb)
                           (riesgo-caidas FALSE)
         )
   (test (or (eq ?c TRUE)
             (eq ?inm TRUE)
             ?mp
             (eq ?ge "muy_avanzada")
             (member$ [movilidad_reducida] $?conds)
             (member$ [osteoporosis] $?conds)
             (and ?fm ?la)
             (and (eq ?nb "esfuerzo_elevado") (neq ?ge "avanzada_ligera")))
         )
   (test (not (member$ [riesgo_caidas] $?conds)))
   =>
   (modify ?p
      (riesgo-caidas TRUE)
   )
)

;;;A9-condiciones-activas
(defrule ABSTRACCION::A9-condiciones-activas
   (declare (salience 10))
   (object  (is-a Usuario)
            (padece_de $?conds&:(> (length$ $?conds) 0))
   )
   ?p <- (perfil-abstracto (condiciones-activas ))
   =>
   (modify
       ?p 
      (condiciones-activas $?conds)
   )
)

(defrule ABSTRACCION::A9-condiciones-activas-riesgo-caidas
   (declare (salience 5))
   ?p <- (perfil-abstracto (condiciones-activas $?conds) (riesgo-caidas TRUE))
   (test (not (member$ [riesgo_caidas] $?conds)))
   =>
   (modify ?p (condiciones-activas (create$ $?conds [riesgo_caidas])))
)

;;; A10. limitacion_respiratoria
;;; Se activa si el usuario padece alguna enfermedad respiratoria.
;;; Para añadir nuevas (p. ej. [epoc]), basta con incluirlas en este test.
;;; Salience 50: debe dispararse antes que A7 (salience 30), que depende de ella.
(defrule ABSTRACCION::A10-limitacion-respiratoria
   (declare (salience 50))
   (object (is-a Usuario) (padece_de $?conds))
   (test (member$ [problema_respiratorio] $?conds))
   ?p <- (perfil-abstracto (limitacion-respiratoria FALSE))
   =>
   (modify ?p (limitacion-respiratoria TRUE))
)

;;; A11. categoria_peso (a partir del IMC)
;;; IMC = peso (kg) / altura (m)^2. Clasificacion del Consenso SEEDO 2000
;;; (Guia de prescripcion de EF en pacientes con riesgo cardiovascular, tabla XII).
(deffunction ABSTRACCION::calcular-imc (?peso ?altura-cm)
   (/ ?peso (** (/ ?altura-cm 100) 2)))

(deffunction ABSTRACCION::categoria-imc (?imc)
   (if (< ?imc 18.5) then (return "bajo_peso"))
   (if (< ?imc 25)   then (return "normopeso"))
   (if (< ?imc 30)   then (return "sobrepeso"))
   (if (< ?imc 35)   then (return "obesidad"))
   "obesidad_severa")

(defrule ABSTRACCION::A11-categoria-peso
   (declare (salience 70))
   (object (is-a Usuario) (peso ?kg) (altura ?cm))
   ?p <- (perfil-abstracto (categoria-peso ""))
   =>
   (modify ?p (categoria-peso (categoria-imc (calcular-imc ?kg ?cm))))
)

;;; A12. obesidad detectada por IMC
;;; La obesidad se define por un IMC >= 30, aunque el usuario no la haya declarado.
;;; Se añade a padece_de para que A3, A6, A9 y el filtrado la tengan en cuenta.
;;; Salience 60: antes de A3, A6 y A10 (50) y de A9 (10).
(defrule ABSTRACCION::A12-obesidad-por-imc
   (declare (salience 60))
   ?p <- (perfil-abstracto (categoria-peso "obesidad" | "obesidad_severa")
                            (obesidad-por-imc FALSE))
   ?u <- (object (is-a Usuario) (padece_de $?conds))
   (test (not (member$ [obesidad] $?conds)))
   =>
   (modify-instance ?u (padece_de (create$ $?conds [obesidad])))
   (modify ?p (obesidad-por-imc TRUE))
)

;;; A13. mareo-postural
;;; Mareo o vision borrosa al levantarse: es el sintoma tipico de la hipotension
;;; ortostatica. No se diagnostica; se trata como una limitacion que hay que
;;; tener en cuenta (causa de caidas, cambios de postura lentos, vuelta a la calma).
;;; Salience 50: antes de A8 (20), que la usa.
(defrule ABSTRACCION::A13-mareo-postural
   (declare (salience 50))
   (object (is-a Usuario) (mareo_al_levantarse TRUE))
   ?p <- (perfil-abstracto (mareo-postural FALSE))
   =>
   (modify ?p (mareo-postural TRUE))
)

;;; A14. riesgo_caidas_alto
;;; El riesgo de caidas aumenta con el numero de factores (cribado STEADI).
;;; Con 2 o mas factores se considera alto.
(deffunction ABSTRACCION::b2i (?x) (if ?x then 1 else 0))

(defrule ABSTRACCION::A14-riesgo-caidas-alto
   (declare (salience 15))
   (object (is-a Usuario)
           (caidas_previas ?c)
           (inestabilidad_marcha ?inm)
           (padece_de $?conds))
   ?p <- (perfil-abstracto (grupo-edad ?ge&~"")
                           (mareo-postural ?mp)
                           (riesgo-caidas-alto FALSE))
   (test (>= (+ (b2i (eq ?c TRUE))
                (b2i (eq ?inm TRUE))
                (b2i ?mp)
                (b2i (eq ?ge "muy_avanzada"))
                (b2i (member$ [movilidad_reducida] $?conds))
                (b2i (member$ [osteoporosis] $?conds)))
             2))
   =>
   (modify ?p (riesgo-caidas-alto TRUE))
)


;;; =========================================================
;;; MÓDULO 3: CLASIFICACIÓN HEURÍSTICA (CH) (Nivel, Intensidad y Objetivos)
;;; =========================================================

(defmodule CH
   (import MAIN ?ALL)
   (export ?ALL))

;;; CH1. nivel_programa
(defrule CH::CH1-nivel-programa
   (declare (salience 50))
   ?u <- (object (is-a Usuario))
   (perfil-abstracto (nivel-forma ?niv&~""))
   (not (object (is-a Programa)))
   =>
   (make-instance [programa] of Programa (nivel_programa ?niv))
   (modify-instance ?u (se_le_asigna [programa]))
)


;;;CH2. intensidad_maxima
(defrule CH::CH2-intensidad-maxima-baja
   (declare (salience 50))
   (object (is-a Programa)
           (intensidad_maxima "")
   )
   (perfil-abstracto (nivel-forma ?niv&~"")
                     (escala-borg ?eb&~"")
                     (carga-patologica ?cp&~"")
                     (grupo-edad ?ge&~"")
                     (riesgo-cardiometabolico ?rc)
                     (riesgo-caidas ?rca)
                     (riesgo-caidas-alto ?rcaa)
                     (limitacion-respiratoria ?lr)
                     (categoria-peso ?cpz))
   (test (or (eq ?cp "alta")
             ?rcaa
             (eq ?cpz "obesidad_severa")
             (and (eq ?cpz "obesidad") (eq ?niv "inicial"))
             (eq ?eb "esfuerzo_elevado")
             (eq ?ge "muy_avanzada")
             (and ?lr (neq ?eb "esfuerzo_minimo"))
             (and (eq ?cp "media") ?rc (eq ?eb "esfuerzo_moderado"))
             (and (eq ?niv "inicial") (or (neq ?eb "esfuerzo_minimo") (neq ?cp "baja") ?rca))))
   =>
   (modify-instance [programa]
      (intensidad_maxima "baja"))
)

(defrule CH::CH2-intensidad-maxima-moderada
   (declare (salience 40))
   (object (is-a Programa)
           (intensidad_maxima ?imax&"")
   )
   =>
   (modify-instance [programa] (intensidad_maxima "moderada"))
)

;;;CH3. duracion_sesion
(defrule CH::CH3-duracion-sesion-corta
   (declare (salience 50))
   (object (is-a Programa)
           (duracion_sesion "")
   )
   (perfil-abstracto (carga-patologica ?cp&~"")
                     (escala-borg ?eb&~"")
                     (grupo-edad ?ge&~"")
                     (limitacion-respiratoria ?lr))
   (test (or (eq ?cp "alta")
             (eq ?eb "esfuerzo_elevado")
             (eq ?ge "muy_avanzada")
             (and ?lr (neq ?eb "esfuerzo_minimo"))))
   =>
   (modify-instance [programa] (duracion_sesion "corta"))
)

(defrule CH::CH3-duracion-sesion-larga
   (declare (salience 50))
   (object (is-a Programa)
           (duracion_sesion "")
   )
   (perfil-abstracto (carga-patologica ?cp&~"")
                     (escala-borg ?eb&~"")
                     (grupo-edad ?ge&~"")
                     (nivel-forma ?niv&~"")
                     (riesgo-caidas ?rca))
   (test (and  (neq ?niv "inicial")
               (eq ?eb "esfuerzo_minimo")
               (eq ?cp "baja")
               (eq ?ge "avanzada_ligera")
               (not ?rca)
         )
   )
   =>
   (modify-instance [programa] (duracion_sesion "larga"))
)

(defrule CH::CH3-duracion-sesion-media
   (declare (salience 40))
   (object (is-a Programa)
            (duracion_sesion ?dur&"")
   )
   =>
   (modify-instance [programa] (duracion_sesion "media"))
)


;;;CH4. num_dias_max

(defrule CH::CH4-num-dias-max-3
   (declare (salience 50))
   (object (is-a Programa) (num_dias_max 0))
   (perfil-abstracto (carga-patologica ?cp&~"")
                     (grupo-edad ?ge&~"")
                     (escala-borg ?eb&~"")
   )  
  (test (or (eq ?cp "alta")
            (eq ?ge "muy_avanzada")
            (eq ?eb "esfuerzo_elevado")
         )
   )
   =>
   (modify-instance [programa] (num_dias_max 3))
)

(defrule CH::CH4-num-dias-max-4
   (declare (salience 45))
   (object (is-a Programa) (num_dias_max 0))
   (perfil-abstracto (nivel-forma ?nf&~"")
                     (carga-patologica ?cp&~"")
                     (grupo-edad ?ge&~"")
   )  
  (test (or (eq ?nf "inicial") 
            (eq ?cp "media")
            (eq ?ge "avanzada")
         )
   )
   =>
   (modify-instance [programa] (num_dias_max 4))
)

(defrule CH::CH4-num-dias-max-6
   (declare (salience 40))
   ?pr <- (object (is-a Programa) (num_dias_max 0))
   (perfil-abstracto (nivel-forma ?nf&~"")
                     (carga-patologica ?cp&~"")
                     (grupo-edad ?ge&~"")
                     (escala-borg ?eb&~"")
                     (riesgo-caidas ?rca))
   (test (and (eq ?nf "mantenimiento")
             (eq ?cp "baja")
             (eq ?ge "avanzada_ligera")
             (eq ?eb "esfuerzo_minimo")
             (not ?rca)))
   =>
   (modify-instance ?pr (num_dias_max 6))
)

(defrule CH::CH4-num-dias-max-5
   (declare (salience 35))
   (object (is-a Programa)
           (num_dias_max ?ndm))
   (test (eq ?ndm 0))
   =>
   (modify-instance [programa]
      (num_dias_max 5)
   )
)

;;; CH5. Objetivos

(defrule CH::CH5-objetivo-fortalecimiento-muscular
   (declare (salience 30))
   (not (objetivos-recortados))
   ?pr <- (object (is-a Programa) (tiene_objetivo $?objs))
   (test (not (member$ [fortalecimiento_muscular] $?objs)))
   =>
   (modify-instance ?pr (tiene_objetivo (create$ ?objs [fortalecimiento_muscular])))
)

(defrule CH::CH5-objetivo-equilibrio-prevencion
   (declare (salience 40))
   (not (objetivos-recortados))
   ?pr <- (object (is-a Programa) (tiene_objetivo $?objs))
   (perfil-abstracto (riesgo-caidas TRUE))
   (test (not (member$ [equilibrio] $?objs)))
   =>
   (modify-instance ?pr (tiene_objetivo (create$ ?objs [equilibrio])))
)

(defrule CH::CH5-objetivo-resistencia
   (declare (salience 20))
   (not (objetivos-recortados))
   ?pr <- (object (is-a Programa) (tiene_objetivo $?objs))
     (perfil-abstracto (nivel-forma ?niv&~"")
                     (riesgo-cardiometabolico ?rcm)
                     (categoria-peso ?cpz)
   )
   (test (and  (or   (eq ?rcm TRUE)
                     (eq ?cpz "sobrepeso")
                     (neq ?niv "inicial")
               )
               (not (member$ [resistencia] $?objs))
         )
   )
   =>
   (modify-instance ?pr (tiene_objetivo (create$ ?objs [resistencia])))
)

(defrule CH::CH5-objetivo-equilibrio-mantenimiento
   (declare (salience 10))
   (not (objetivos-recortados))
   ?pr <- (object (is-a Programa) (tiene_objetivo $?objs))
   (perfil-abstracto (nivel-forma ?niv&~""))
   (test (and (eq ?niv "mantenimiento")
               (not (member$ [equilibrio] $?objs))
         )
   )
   =>
   (modify-instance ?pr (tiene_objetivo (create$ ?objs [equilibrio])))
)


(defrule CH::CH5-objetivo-flexibilidad
   (declare (salience 0))
   (not (objetivos-recortados))
   ?pr <- (object (is-a Programa) (tiene_objetivo $?objs))
   (perfil-abstracto (limitacion-articular ?la)
                     (grupo-edad ?ge&~"")
                     (nivel-forma ?niv&~"")
   )
   (test (and  (or   ?la
                     (neq ?ge "avanzada_ligera")
                     (eq ?niv "mantenimiento")
               )
               (not (member$ [flexibilidad] $?objs))
         )
   )
   =>
   (modify-instance ?pr (tiene_objetivo (create$ ?objs [flexibilidad])))
)


(defrule CH::CH5-recortar-objetivos-corta
   (declare (salience -5))
   ?pr <- (object (is-a Programa)
                 (tiene_objetivo $?objs)
                 (duracion_sesion ?dur))
   (test (and (eq ?dur "corta")
              (> (length$ $?objs) 2)))
   =>
   (modify-instance ?pr (tiene_objetivo (subseq$ $?objs 1 2)))
   (assert (objetivos-recortados))
)

(defrule CH::CH5-recortar-objetivos-general
   (declare (salience -10))
   ?pr <- (object (is-a Programa) (tiene_objetivo $?objs))
   (test (> (length$ $?objs) 3))
   =>
   (modify-instance ?pr (tiene_objetivo (subseq$ $?objs 1 3)))
      (assert (objetivos-recortados))
)




;;; =========================================================
;;; MÓDULO 4: FILTRADO (Poda de contraindicaciones y valoración)
;;; =========================================================


;;; funciones auxiliares para la planificación de sesiones y control de cupos
(deffunction MAIN::ord-nivel (?n)
   (switch ?n (case "inicial" then 1) (case "mejora" then 2) (case "mantenimiento" then 3) (default 0)))

(deffunction MAIN::ord-intensidad (?i)
   (switch ?i (case "baja" then 1) (case "moderada" then 2) (default 3)))

(deffunction MAIN::tope-total (?ds)
   (switch ?ds (case "corta" then 35) (case "media" then 65) (case "larga" then 90) (default 65)))

(deffunction MAIN::tope-central (?ds) (- (tope-total ?ds) 20))

(deffunction MAIN::tope-principal (?ds)
   (switch ?ds (case "corta" then 15) (case "media" then 25) (case "larga" then 45) (default 25)))

(deffunction MAIN::max-complementarias (?niv)
   (switch ?niv (case "mejora" then 1) (case "mantenimiento" then 2) (default 0)))

(deffunction MAIN::toca-complementaria (?niv ?nd ?d ?cs ?ds)
   (and (neq ?ds "corta") (>= ?nd 4) (evenp ?d) (< ?cs (max-complementarias ?niv))))

(deffunction MAIN::cupo-principales (?niv ?toca)
   (switch ?toca
      (case TRUE then 1)
      (default (switch ?niv (case "inicial" then 1) (case "mejora" then 2) (default 3)))))

(deffunction MAIN::cabe-principal (?dur-act ?dur ?niv ?nd ?d ?cs ?ds)
   (<= (+ (- ?dur-act 10) ?dur)
       (min (tope-principal ?ds)
            (switch (toca-complementaria ?niv ?nd ?d ?cs ?ds)
               (case TRUE then (- (tope-central ?ds) 30))
               (default 999)))))

(deffunction MAIN::contar-coincidencias (?lista1 ?lista2)
   (bind ?count 0)
   (progn$ (?elem ?lista1)
      (if (member$ ?elem ?lista2) then
         (bind ?count (+ ?count 1))))
   ?count
)

;; Plantilla para los candidatos válidos tras la poda médica
(deftemplate MAIN::ejercicio-candidato
   (slot ejercicio (type INSTANCE))
   (slot nombre (type STRING))
   (slot fase (type STRING))
   (slot duracion (type INTEGER))
   (slot puntuacion (type INTEGER) (default 0))
   (slot veces-usado (type INTEGER) (default 0))
   (slot ultimo-dia (type INTEGER) (default -1))
)

;; Plantilla de control para la construcción paso a paso de sesiones
(deftemplate MAIN::estado-planificacion
   (slot dia-actual (type INTEGER) (default 1))
   (slot fase-actual (type STRING) (default "crear-sesion"))
   (slot principales-asignados (type INTEGER) (default 0))
   (slot complementarias-semana (type INTEGER) (default 0))
)


(defmodule FILTRADO
   (import MAIN ?ALL)
   (export ?ALL))

;; Material: un ejercicio esta disponible si todo el material que necesita
;; lo tiene (o lo conseguiria) el usuario.
;;; Cobertura de objetivos: objetivos del programa que ya trabaja algun
;;; ejercicio principal o complementario de las sesiones creadas.
(deffunction MAIN::objetivos-cubiertos ()
   (bind ?res (create$))
   (do-for-all-instances ((?s Sesion)) TRUE
      (progn$ (?e (create$ (send ?s get-tiene_principal) (send ?s get-tiene_complementario)))
         (bind ?res (create$ ?res (send ?e get-trabaja_objetivo)))))
   ?res)

;;; +100 si el ejercicio trabaja un objetivo del programa que aun no se ha
;;; trabajado en la semana. Garantiza que cada objetivo aparece al menos una vez
;;; (si queda algun ejercicio apto para el); una vez cubiertos, decide la puntuacion normal.
(deffunction MAIN::bono-cobertura (?ej)
   (bind ?cub (objetivos-cubiertos))
   (progn$ (?o (send [programa] get-tiene_objetivo))
      (if (and (not (member$ ?o ?cub))
               (member$ ?o (send ?ej get-trabaja_objetivo)))
         then (return 100)))
   0)

(deffunction MAIN::material-ok (?necesario ?disponible)
   (= (contar-coincidencias ?necesario ?disponible) (length$ ?necesario)))

;; Regla informativa: registra los ejercicios descartados por falta de material
(defrule FILTRADO::notificar-material-no-disponible
   (declare (salience 30))
   (object (is-a Usuario) (material_disponible $?disp))
   (object (is-a Ejercicio) (nombre ?nom) (material $?nec))
   (test (not (material-ok ?nec ?disp)))
   =>
   (println "[FILTRADO] Excluido '" ?nom "' por material no disponible.")
)

;; Regla informativa: registra los ejercicios descartados por contraindicación médica
(defrule FILTRADO::notificar-contraindicacion
   (declare (salience 30))
   (perfil-abstracto (condiciones-activas $?conds))
   (object (is-a Ejercicio)
           (nombre ?nom)
           (contraindicado_para $?contra))
   (test (> (contar-coincidencias $?contra $?conds) 0))
   =>
   (println "[FILTRADO] Excluido '" ?nom "' por contraindicacion medica.")
)

;; Proponer y puntuar ejercicios seguros y compatibles con el nivel
(defrule FILTRADO::seleccionar-y-puntuar-candidatos
   (declare (salience 20))
   (object (is-a Usuario) (material_disponible $?disp))
   (perfil-abstracto (condiciones-activas $?conds))
   (object  (is-a Programa)
            (nivel_programa ?niv&~"")
            (tiene_objetivo $?objs-prog) 
            (intensidad_maxima ?imax&~"")
   )
   ?ej <- (object (is-a Ejercicio)
                  (nombre ?nom)
                  (fase ?fase)
                  (duracion_min ?dur)
                  (intensidad ?int)
                  (nivel_minimo ?nmin)
                  (contraindicado_para $?contra)
                  (recomendado_para $?recom)
                  (trabaja_objetivo $?objs-ej)
                  (material $?mat))

   ;; 1. Poda por seguridad médica
   (test (= (contar-coincidencias $?contra $?conds) 0))

   ;; 2. Poda por intensidad máxima permitida
   (test (and   (<= (ord-intensidad ?int) (ord-intensidad ?imax))
               (or   (not (member$ [riesgo_caidas] $?conds))
                     (not (member$ [equilibrio] $?objs-ej))
                     (eq ?int "baja")
               )
         )
   )
   ;; 3. Poda por nivel mínimo exigido
   (test (<= (ord-nivel ?nmin) (ord-nivel ?niv)))

   ;; 4. Poda por material disponible
   (test (material-ok ?mat ?disp))
   (not (ejercicio-candidato (ejercicio ?ej)))
   =>
   ;; Evaluación heurística de afinidad terapéutica
   (bind ?bonus-cond (* 15 (contar-coincidencias $?recom $?conds)))
   (bind ?bonus-obj (* 10 (contar-coincidencias $?objs-ej $?objs-prog)))
   (bind ?score (+ 10 ?bonus-cond ?bonus-obj))


   (assert (ejercicio-candidato
              (ejercicio ?ej)
              (nombre ?nom)
              (fase ?fase)
              (duracion ?dur)
              (puntuacion ?score)))


)

(defrule FILTRADO::resumen-filtrado
   (declare (salience 5))
   =>
   (bind ?total (length$ (find-all-facts ((?f ejercicio-candidato)) TRUE)))
   (println "[FILTRADO] Catalogo depurado: " ?total " ejercicios aptos disponibles." crlf))

;;; =========================================================
;;; MÓDULO 5: PLANIFICACION (Método constructivo: Proponer y Aplicar)
;;; =========================================================

(defmodule PLANIFICACION
   (import MAIN ?ALL)
   (export ?ALL))

(defrule PLANIFICACION::iniciar-planificacion
   (declare (salience 50))
   (object (is-a Programa))
   (not (estado-planificacion))
   =>
   (assert (estado-planificacion
              (dia-actual 1)
              (fase-actual "crear-sesion")
              (principales-asignados 0)
              (complementarias-semana 0)))
)

(defrule PLANIFICACION::R1-R2-dias-y-duracion
   (declare (salience 60))
   (object (is-a Usuario) (dias_disponibles ?disp))
   ?pr <- (object (is-a Programa) 
                  (num_dias_max ?mx&:(> ?mx 0))
                  (duracion_sesion ?ds&~"") 
                  (num_dias 0)
                  (nivel_programa ?niv)
            )
   =>
   (modify-instance ?pr (num_dias (min ?mx ?disp)))
   (println "[PLANIFICACION] Programa generado -> Nivel: " ?niv " | Dias/semana: " (min ?mx ?disp)
            " (maximo " ?mx ", disponibles " ?disp ")" crlf)
)

;; Paso 4.1: Crear la instancia Sesion del día actual y vincularla al Programa
(defrule PLANIFICACION::crear-sesion-dia
   (declare (salience 40))
   ?prog <- (object (is-a Programa) (num_dias ?max-dias) (se_compone_de $?sesiones))
   ?est <- (estado-planificacion (dia-actual ?d&:(<= ?d ?max-dias))
                                 (fase-actual "crear-sesion"))
   =>
   (bind ?s-id (symbol-to-instance-name (sym-cat "sesion_" ?d)))
   (make-instance ?s-id of Sesion
      (dia ?d)
      (duracion_total 0))
   (slot-insert$ ?prog se_compone_de (+ 1 (length$ $?sesiones)) ?s-id)
   (modify ?est (fase-actual "calentamiento")
                (principales-asignados 0))
)

;; Paso 4.2: Asignar Calentamiento (1 ejercicio de 10 min, priorizando variedad)
(defrule PLANIFICACION::asignar-calentamiento
   (declare (salience 30))
   ?est <- (estado-planificacion (dia-actual ?d) (fase-actual "calentamiento"))
   ?ses <- (object (is-a Sesion) (dia ?d) (duracion_total ?dur-act))
   ?c1 <- (ejercicio-candidato (ejercicio ?ej)
                               (fase "calentamiento")
                               (duracion ?dur)
                               (puntuacion ?p1)
                               (veces-usado ?u1)
                               (ultimo-dia ?ud1))
   ;; Selección del mejor candidato penalizando repetición en días consecutivos
   (not (ejercicio-candidato
           (fase "calentamiento")
           (puntuacion ?p2)
           (veces-usado ?u2)
           (ultimo-dia ?ud2&:(> (- ?p2 (* 5 ?u2) (if (= ?ud2 (- ?d 1)) then 25 else 0))
                                (- ?p1 (* 5 ?u1) (if (= ?ud1 (- ?d 1)) then 25 else 0))))))
   =>
   (slot-insert$ ?ses tiene_calentamiento 1 ?ej)
   (send ?ses put-duracion_total (+ ?dur-act ?dur))
   (modify ?c1 (veces-usado (+ ?u1 1)) (ultimo-dia ?d))
   (modify ?est (fase-actual "principal"))
)

;; Paso 4.3: Asignar Ejercicios Principales (1 en inicial, 2 en mejora, 3 en mantenimiento;
;;           si el día llevará actividad complementaria, reserva 30 min extra para ella)
(defrule PLANIFICACION::asignar-principal
   (declare (salience 25))
   ?est <- (estado-planificacion (dia-actual ?d)
                                 (fase-actual "principal")
                                 (principales-asignados ?asig)
                                 (complementarias-semana ?comp-sem))
   (object (is-a Programa)
           (nivel_programa ?niv&~"")
           (num_dias ?numd)
           (duracion_sesion ?ds&~""))
   ?ses <- (object (is-a Sesion)
                   (dia ?d)
                   (duracion_total ?dur-act)
                   (tiene_principal $?ya-asig))
   ;; Verificar cupo de ejercicios principales usando las funciones auxiliares
   (test (< ?asig (cupo-principales ?niv (toca-complementaria ?niv ?numd ?d ?comp-sem ?ds))))
   ?c1 <- (ejercicio-candidato (ejercicio ?ej)
                               (fase "principal")
                               (duracion ?dur)
                               (puntuacion ?p1)
                               (veces-usado ?u1)
                               (ultimo-dia ?ud1))
   (test (not (member$ ?ej $?ya-asig)))
   ;; Verificar que cabe en el tiempo de bloque principal (ajustado si hoy toca complementaria)
   (test (cabe-principal ?dur-act ?dur ?niv ?numd ?d ?comp-sem ?ds))
   ;; Elegir el candidato válido con mayor puntuación efectiva (penalizando repetición y uso ayer,
;; y priorizando los que trabajan un objetivo del programa aún no cubierto en la semana)
   (not (ejercicio-candidato
           (ejercicio ?ej2&:(not (member$ ?ej2 $?ya-asig)))
           (fase "principal")
           (duracion ?dur2&:(cabe-principal ?dur-act ?dur2 ?niv ?numd ?d ?comp-sem ?ds))
           (puntuacion ?p2)
           (veces-usado ?u2)
           (ultimo-dia ?ud2&:(> (+ (- ?p2 (* 5 ?u2) (if (= ?ud2 (- ?d 1)) then 25 else 0)) (bono-cobertura ?ej2))
                                (+ (- ?p1 (* 5 ?u1) (if (= ?ud1 (- ?d 1)) then 25 else 0)) (bono-cobertura ?ej))))))
   =>
   (slot-insert$ ?ses tiene_principal (+ 1 (length$ $?ya-asig)) ?ej)
   (send ?ses put-duracion_total (+ ?dur-act ?dur))
   (modify ?c1 (veces-usado (+ ?u1 1)) (ultimo-dia ?d))
   (modify ?est (principales-asignados (+ ?asig 1)))
)

;; Pasar a enfriamiento cuando se completa el bloque principal o no caben más ejercicios
(defrule PLANIFICACION::cerrar-principal
   (declare (salience 20))
   ?est <- (estado-planificacion (fase-actual "principal"))
   =>
   (modify ?est (fase-actual "enfriamiento"))
)

;; Paso 4.4: Asignar Enfriamiento (1 ejercicio de 10 min)
(defrule PLANIFICACION::asignar-enfriamiento
   (declare (salience 18))
   ?est <- (estado-planificacion (dia-actual ?d) (fase-actual "enfriamiento"))
   ?ses <- (object (is-a Sesion) (dia ?d) (duracion_total ?dur-act))
   ?c1 <- (ejercicio-candidato (ejercicio ?ej)
                               (fase "enfriamiento")
                               (duracion ?dur)
                               (puntuacion ?p1)
                               (veces-usado ?u1)
                               (ultimo-dia ?ud1))
   (not (ejercicio-candidato
           (fase "enfriamiento")
           (puntuacion ?p2)
           (veces-usado ?u2)
           (ultimo-dia ?ud2&:(> (- ?p2 (* 5 ?u2) (if (= ?ud2 (- ?d 1)) then 25 else 0))
                                (- ?p1 (* 5 ?u1) (if (= ?ud1 (- ?d 1)) then 25 else 0))))))
   =>
   (slot-insert$ ?ses tiene_enfriamiento 1 ?ej)
   (send ?ses put-duracion_total (+ ?dur-act ?dur))
   (modify ?c1 (veces-usado (+ ?u1 1)) (ultimo-dia ?d))
   (modify ?est (fase-actual "complementaria"))
)

;; Paso 4.5: Asignar Actividad Complementaria (en mejora/mantenimiento con >= 4 días)
(defrule PLANIFICACION::asignar-complementaria
   (declare (salience 15))
   ?est <- (estado-planificacion (dia-actual ?d)
                                 (fase-actual "complementaria")
                                 (complementarias-semana ?comp-sem))
   (object (is-a Programa)
           (nivel_programa ?niv&~"")
           (num_dias ?numd)
           (duracion_sesion ?ds&~""))
   (test (toca-complementaria ?niv ?numd ?d ?comp-sem ?ds))
   ?ses <- (object (is-a Sesion)
                   (dia ?d)
                   (duracion_total ?dur-act))
   ?c1 <- (ejercicio-candidato (ejercicio ?ej)
                               (fase "complementaria")
                               (duracion ?dur&:(<= (+ ?dur-act ?dur) (tope-total ?ds)))
                               (puntuacion ?p1)
                               (veces-usado ?u1)
                               (ultimo-dia ?ud1))
   (not (ejercicio-candidato
           (fase "complementaria")
           (duracion ?dur2&:(<= (+ ?dur-act ?dur2) (tope-total ?ds)))
           (puntuacion ?p2)
           (veces-usado ?u2)
           (ultimo-dia ?ud2&:(> (- ?p2 (* 5 ?u2) (if (= ?ud2 (- ?d 1)) then 25 else 0))
                                (- ?p1 (* 5 ?u1) (if (= ?ud1 (- ?d 1)) then 25 else 0))))))
   =>
   (slot-insert$ ?ses tiene_complementario 1 ?ej)
   (send ?ses put-duracion_total (+ ?dur-act ?dur))
   (modify ?c1 (veces-usado (+ ?u1 1)) (ultimo-dia ?d))
   (modify ?est (complementarias-semana (+ ?comp-sem 1))
                (dia-actual (+ ?d 1))
                (fase-actual "crear-sesion"))
)

;; Avanzar al siguiente día si no corresponde actividad complementaria
(defrule PLANIFICACION::avanzar-dia-sin-complementaria
   (declare (salience 10))
   ?est <- (estado-planificacion (dia-actual ?d) (fase-actual "complementaria"))
   =>
   (modify ?est (dia-actual (+ ?d 1))
                (fase-actual "crear-sesion"))
)

;; Finalizar planificación cuando se han construido todos los días del programa
(defrule PLANIFICACION::finalizar-planificacion
   (declare (salience 45))
   (object (is-a Programa) (num_dias ?max-dias))
   ?est <- (estado-planificacion (dia-actual ?d&:(> ?d ?max-dias))
                                 (fase-actual ~"finalizado"))
   =>
   (modify ?est (fase-actual "finalizado"))
   (println "[PLANIFICACION] Rutina semanal de " ?max-dias " dias ensamblada correctamente." crlf)
)

;;; =========================================================
;;; MÓDULO 6 - SALIDA (Presentación del plan semanal)
;;; =========================================================

(deffunction MAIN::reemplazar-guiones (?texto)
   (bind ?str (str-cat ?texto))
   (while (neq (bind ?pos (str-index "_" ?str)) FALSE) do
      (bind ?antes (if (> ?pos 1) then (sub-string 1 (- ?pos 1) ?str) else ""))
      (bind ?despues (if (< ?pos (str-length ?str)) then (sub-string (+ ?pos 1) (str-length ?str) ?str) else ""))
      (bind ?str (str-cat ?antes " " ?despues)))
   ?str
)

(deffunction MAIN::formatear-lista (?lista)
   (if (= (length$ ?lista) 0) then
      (return "ninguno"))
   (bind ?res "")
   (bind ?primero TRUE)
   (progn$ (?item ?lista)
      (bind ?limpio (reemplazar-guiones ?item))
      (if ?primero
         then (bind ?res ?limpio)
              (bind ?primero FALSE)
         else (bind ?res (str-cat ?res ", " ?limpio))))
   ?res
)

;;; ---------------------------------------------------------
;;; REFINAMIENTO: dosis y esfuerzo objetivo de cada ejercicio
;;; ---------------------------------------------------------

;;; Dosis segun el tipo de ejercicio, la fase y el nivel del programa.
;;; Fuerza y equilibrio: SEGG (8-15 repeticiones, 2 series) y EFS (empezar con
;;; 1 serie de 12-15 repeticiones y progresar). Estiramientos: SEGG (mantener
;;; 10-30 s, repetir 3-5 veces). Aerobico en nivel inicial: RCV (forma
;;; discontinua, con pausas, si la capacidad es baja).
(deffunction MAIN::dosis-ejercicio (?ej ?niv)
   (bind ?fase (send ?ej get-fase))
   (bind ?cl (class ?ej))
   (if (eq ?fase "calentamiento") then (return "movimientos suaves y continuos"))
   (if (eq ?fase "complementaria") then (return "a ritmo comodo, sin forzar"))
   (if (eq ?cl EjercicioFuerza) then
      (return (switch ?niv
                 (case "inicial" then "1 serie de 10-15 repeticiones")
                 (case "mejora"  then "2 series de 10-12 repeticiones")
                 (default             "2-3 series de 8-12 repeticiones"))))
   (if (eq ?cl EjercicioEquilibrio) then
      (return (switch ?niv
                 (case "inicial" then "2 series de 8 repeticiones (por lado si es a una pierna)")
                 (case "mejora"  then "2 series de 10-12 repeticiones (por lado si es a una pierna)")
                 (default             "2 series de 12-15 repeticiones (por lado si es a una pierna)"))))
   (if (eq ?cl EjercicioFlexibilidad) then
      (if (or (str-index "Respiraci" (send ?ej get-nombre))
              (str-index "Relajaci" (send ?ej get-nombre)))
         then (return "a ritmo lento, respirando profundamente")
         else (return "mantener cada posicion 10-30 s, repetir 3-5 veces")))
   (if (eq ?fase "enfriamiento") then (return "bajando el ritmo poco a poco"))
   (if (or (eq ?niv "inicial")
           (neq (str-index "con pausas" (send ?ej get-nombre)) FALSE))
      then "en tramos de 5 min con pausas si lo necesita"
      else "de forma continua"))

;;; Esfuerzo objetivo en la misma escala 1-10 de la pregunta 5
;;; (3 = muy suave, 5 = moderado). Se toma la intensidad menor entre la del
;;; ejercicio y la maxima del programa. En nivel inicial se baja un punto
;;; (RCV: empezar un 10 % por debajo del minimo de la prescripcion).
(deffunction MAIN::esfuerzo-objetivo (?ej ?niv ?imax)
   (bind ?fase (send ?ej get-fase))
   (if (or (eq ?fase "calentamiento") (eq ?fase "enfriamiento")) then (return "2-3"))
   (bind ?i (min (ord-intensidad (send ?ej get-intensidad)) (ord-intensidad ?imax)))
   (if (eq ?niv "inicial")
      then (if (= ?i 1) then "3" else "4-5")
      else (if (= ?i 1) then "3-4" else "5-6")))

;;; Texto legible de las categorias internas del perfil abstracto.
(deffunction MAIN::texto-categoria (?c)
   (switch ?c
      (case "esfuerzo_minimo"   then "minimo (1-3)")
      (case "esfuerzo_moderado" then "moderado (4-6)")
      (case "esfuerzo_elevado"  then "elevado (7-10)")
      (case "avanzada_ligera"   then "65-74 anos")
      (case "avanzada"          then "75-84 anos")
      (case "muy_avanzada"      then "85 anos o mas")
      (case "bajo_peso"         then "bajo peso")
      (case "obesidad_severa"   then "obesidad severa")
      (default (reemplazar-guiones ?c))))

;;; Elementos de ?lista que tambien estan en ?ref (para explicar la eleccion).
(deffunction MAIN::interseccion (?lista ?ref)
   (bind ?res (create$))
   (progn$ (?x ?lista)
      (if (member$ ?x ?ref) then (bind ?res (create$ ?res ?x))))
   ?res)

;;; Por que se ha elegido un ejercicio: objetivos del programa que trabaja
;;; y condiciones del usuario para las que esta recomendado.
(deffunction MAIN::motivo-ejercicio (?ej ?objs ?conds)
   (bind ?o (interseccion (send ?ej get-trabaja_objetivo) ?objs))
   (bind ?r (interseccion (send ?ej get-recomendado_para) ?conds))
   (bind ?txt "")
   (if (> (length$ ?o) 0) then (bind ?txt (str-cat "trabaja " (formatear-lista ?o))))
   (if (> (length$ ?r) 0) then
      (bind ?txt (str-cat ?txt (if (> (length$ ?o) 0) then "; " else "")
                          "recomendado para " (formatear-lista ?r))))
   ?txt)

(deffunction MAIN::imprimir-bloque (?lista-ejercicios ?etiqueta ?niv ?imax ?objs ?conds)
   (progn$ (?ej ?lista-ejercicios)
      (println "   " ?etiqueta ": " (send ?ej get-nombre))
      (println "                     " (send ?ej get-duracion_min) " min | "
               (dosis-ejercicio ?ej ?niv)
               " | esfuerzo " (esfuerzo-objetivo ?ej ?niv ?imax) "/10"
               " | material: " (formatear-lista (send ?ej get-material)))
      (bind ?m (motivo-ejercicio ?ej ?objs ?conds))
      (if (neq ?m "")
         then (println "                     Motivo: " ?m)))
)

(defmodule SALIDA
   (import MAIN ?ALL))

(defrule SALIDA::mostrar-programa-personalizado
   (declare (salience 10))
   (object (is-a Usuario)
           (edad ?edad)
           (dias_activos ?dact)
           (caidas_previas ?caidas)
           (inestabilidad_marcha ?inm)
           (mareo_al_levantarse ?mar)
           (meses_activo ?mact)
           (peso ?kg)
           (altura ?cm)
           (padece_de $?conds))
   (object (is-a Programa)
           (nivel_programa ?nprog)
           (intensidad_maxima ?imax)
           (duracion_sesion ?dses)
           (num_dias ?ndias)
           (tiene_objetivo $?objs)
           (se_compone_de $?sesiones))
   (perfil-abstracto (grupo-edad ?ge)
                     (escala-borg ?borg)
                     (obesidad-por-imc ?ob-imc)
                     (carga-patologica ?cp)
                     (categoria-peso ?cpz)
                     (riesgo-caidas ?rca)
                     (riesgo-caidas-alto ?rcaa)
                     (fragilidad-muscular ?frag)
                     (condiciones-activas $?cact))
   =>
   (bind ?imc (/ (round (* 10 (/ ?kg (* (/ ?cm 100) (/ ?cm 100))))) 10))
   (println "===============================================================")
   (println "          PROGRAMA PERSONALIZADO DE ACTIVIDAD FISICA")
   (println "===============================================================")
   (println "DATOS DEL USUARIO:")
   (println "  - Edad: " ?edad " anos (" (texto-categoria ?ge) ")")
   (if (= ?dact 0)
      then (println "  - Actividad actual: no hace actividad regular")
      else (println "  - Actividad actual: " ?dact " dias/semana desde hace " ?mact " meses"))
   (println "  - Esfuerzo percibido: " (texto-categoria ?borg))
   (println "  - Caidas en el ultimo ano: " (if (eq ?caidas TRUE) then "si" else "no")
            " | Se agarra al caminar: " (if (eq ?inm TRUE) then "si" else "no")
            " | Mareo al levantarse: " (if (eq ?mar TRUE) then "si" else "no"))
   (bind ?conds-decl (if ?ob-imc
      then (delete-member$ $?conds [obesidad])
      else $?conds))
   (println "  - Condiciones declaradas: " (formatear-lista ?conds-decl))
   (println crlf "PERFIL INFERIDO (abstraccion):")
   (println "  - IMC: " ?imc " (" (texto-categoria ?cpz) ")")
   (println "  - Condiciones consideradas: " (formatear-lista $?cact))
   (println "  - Carga patologica: " ?cp)
   (println "  - Riesgo de caidas: "
            (if ?rcaa then "ALTO (dos o mas factores)" else (if ?rca then "si" else "no")))
   (println "  - Fragilidad muscular: " (if ?frag then "si" else "no"))
   
   (println crlf "SOLUCION ABSTRACTA (asociacion heuristica):")
   (println "  - Nivel del programa: " (upcase ?nprog))
   (println "  - Intensidad maxima: " ?imax " | Sesiones: " ?dses
            " (hasta " (tope-total ?dses) " min)")
   (println "  - Frecuencia: " ?ndias " dias/semana, con al menos un dia de descanso")
   (println "  - Objetivos, por prioridad: " (formatear-lista $?objs))
   (println "---------------------------------------------------------------")
   (println "  - Esfuerzo objetivo en escala 1-10 (3 = muy suave, podria cantar;")
   (println "    5 = moderado, podria hablar pero no cantar)")

   (bind ?total 0)
   (progn$ (?ses $?sesiones)
      (bind ?dia (send ?ses get-dia))
      (bind ?dtot (send ?ses get-duracion_total))
      (bind ?total (+ ?total ?dtot))
      (println crlf "DIA " ?dia " (" ?dtot " minutos)")
      (imprimir-bloque (send ?ses get-tiene_calentamiento)  "[Calentamiento] " ?nprog ?imax $?objs $?cact)
      (imprimir-bloque (send ?ses get-tiene_principal)      "[Principal]     " ?nprog ?imax $?objs $?cact)
      (imprimir-bloque (send ?ses get-tiene_complementario) "[Complementario]" ?nprog ?imax $?objs $?cact)
      (imprimir-bloque (send ?ses get-tiene_enfriamiento)   "[Enfriamiento]  " ?nprog ?imax $?objs $?cact))
   (println crlf "TOTAL SEMANAL: " ?total " minutos en " ?ndias " dias.")
)

(defrule SALIDA::inicio-advertencia-general
   (declare (salience 5))
   =>
   (println crlf "===============================================================")
   (println "RECOMENDACIONES:")
)

(defrule SALIDA::fin-advertencia-general
   (declare (salience -5))
   =>
   (println "  - Detenga la sesion si el esfuerzo percibido")
   (println "    es elevado o aparecen mareos o falta de aire.")
   (println crlf "===============================================================")
)


(defrule SALIDA::advertencia-ok-medico
   (declare (salience 0))
   (object (is-a Usuario)
           (caidas_previas ?caidas)
           (padece_de $?conds))
   (perfil-abstracto (escala-borg ?borg) (riesgo-caidas-alto ?rcaa))
   (test ( or  (member$ [enfermedad_cardiovascular] ?conds)
               (member$ [diabetes] ?conds)
               (eq ?borg "esfuerzo_elevado")
               (eq ?caidas TRUE)
               ?rcaa
         )
   )
   =>
   (println "  - Requiere visto bueno medico antes de empezar.")
)

(defrule SALIDA::advertencia-mareos
   (declare (salience 0))
   (perfil-abstracto (mareo-postural TRUE))
   =>
   (println "  - Levantese en dos tiempos (sentado unos segundos antes de ponerse de pie),")
   (println "    no omita nunca la vuelta a la calma y beba agua durante la sesion.")
)


(defrule SALIDA::advertencia-glucemia
   (declare (salience 0))
   (object (is-a Usuario)
           (padece_de $?conds))
   (test (member$ [diabetes] ?conds))
   =>
   (println "  - Controlar glucemia antes y despues; llevar azucar de accion rapida.")
)
