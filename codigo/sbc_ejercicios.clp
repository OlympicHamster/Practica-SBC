;;; =========================================================
;;; PASO 1: MAIN, ADQUISICIÓN (PREGUNTAS) Y ANÁLISIS (ABSTRACCION)
;;; Compatible con CLIPS 6.4.2
;;; =========================================================

;; Plantilla intermedia para las hipótesis de la Clasificación Heurística
(deftemplate MAIN::perfil-abstracto
   (slot nivel (type STRING) (default "inicial"))
   (slot nivel-asignado (type SYMBOL) (default FALSE))
   (slot intensidad-max (type STRING) (default "baja"))
   (slot num-dias (type INTEGER) (default 3))
   (slot duracion-min (type INTEGER) (default 30))
   (slot duracion-max (type INTEGER) (default 45))
   (multislot objetivos (type INSTANCE)))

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
   ?answer)

(deffunction MAIN::yes-or-no-p (?question)
   (bind ?response (ask-question ?question si no s n))
   (if (or (eq ?response si) (eq ?response s))
      then TRUE
      else FALSE))

(deffunction MAIN::ask-int (?question ?min ?max)
   (print ?question)
   (bind ?answer (read))
   (while (or (not (integerp ?answer)) (< ?answer ?min) (> ?answer ?max)) do
      (println "  [!] Introduce un numero entero entre " ?min " y " ?max ".")
      (print ?question)
      (bind ?answer (read)))
   ?answer)

;;-----------------------------------------------------------
;; CONTROL DE FLUJO EN MAIN
;;-----------------------------------------------------------

(defrule MAIN::iniciar-sistema
   (declare (salience 10))
   =>
   (println crlf "===============================================================")
   (println "   SISTEMA BASADO EN EL CONOCIMIENTO: EJERCICIO FISICO (>65)")
   (println "===============================================================" crlf)
   (focus PREGUNTAS ABSTRACCION FILTRADO PLANIFICACION SALIDA))

;;; =========================================================
;;; MÓDULO 1: PREGUNTAS (Adquisición de evidencias)
;;; =========================================================

(defmodule PREGUNTAS
   (import MAIN ?ALL)
   (export ?ALL))

(defrule PREGUNTAS::entrevistar-usuario
   (not (object (is-a Usuario)))
   =>
   (bind ?edad (ask-int "1. Edad del usuario (65-110): " 65 110))
   (bind ?forma (ask-question "2. Nivel de forma actual (inicial / mejora / mantenimiento): "
                              inicial mejora mantenimiento))
   (bind ?dias (ask-int "3. Dias disponibles a la semana (3-7): " 3 7))
   (bind ?borg (ask-int "4. Esfuerzo percibido habitual en escala de Borg (6=reposo, 12=ligero, 14+=intenso) [6-20]: " 6 20))
   (bind ?caidas (yes-or-no-p "5. Ha sufrido caidas en el ultimo año? (si/no): "))

   (println crlf "6. Seleccione las patologias o limitaciones del usuario (introduzca el numero y pulse Enter):")
   (println "   1. Diabetes                                       6. Problema respiratorio")
   (println "   2. Enfermedad cardiovascular        7. Artrosis de rodilla")
   (println "   3. Hipertension                                 8. Dolor lumbar")
   (println "   4. Obesidad                                      9. Movilidad reducida")
   (println "   5. Osteoporosis                                0. Finalizar seleccion")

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
         (println "   -> Anadida: " ?inst))
      (bind ?opcion (ask-int "   Otra opcion (0 para terminar): " 0 9)))

   (make-instance [usuario_actual] of Usuario
      (edad ?edad)
      (nivel_forma (str-cat ?forma))
      (dias_disponibles ?dias)
      (escala_borg ?borg)
      (caidas_previas ?caidas)
      (padece_de ?condiciones))

   (println crlf "[OK] Perfil de usuario registrado correctamente." crlf))

;;; =========================================================
;;; MÓDULO 2: ABSTRACCION (Análisis - Clasificación Heurística)
;;; =========================================================

(defmodule ABSTRACCION
   (import MAIN ?ALL)
   (export ?ALL))

;; --- FASE 2.1: ABSTRACCIÓN DE DATOS ---
;; riesgo-caidas:every user who is 80+ or has had falls
(defrule ABSTRACCION::inferir-riesgo-caidas
   (declare (salience 30))
      ?u <- (object  (is-a Usuario)
                     (edad ?e)
                     (caidas_previas ?c)
                     (padece_de $?conds)
            )
   (test (or (eq ?c TRUE) (>= ?e 80)))
   (test (not (member$ [riesgo_caidas] $?conds)))
   =>
   (slot-insert$ ?u padece_de 1 [riesgo_caidas])
   (println "[ABSTRACCION] Detectado riesgo de caidas (edad >= 80 o caidas previas)."))

(defrule ABSTRACCION::inicializar-perfil-abstracto
   (declare (salience 25))
   (object (is-a Usuario))
   (not (perfil-abstracto))
   =>
   (assert (perfil-abstracto)))

;; --- FASE 2.2: ASOCIACIÓN HEURÍSTICA (Nivel e Intensidad) ---
;; problem bc it sets already the duration when this is supposed to be only abstract solution
;; sets a base program for users of level "inicial", Borg score >= 14, age is >= 80.
;; this program has nivel inicial, intensidad max baja and duration 30-45min
(defrule ABSTRACCION::nivel-conservador-inicial
   (declare (salience 20))
   (object (is-a Usuario) (edad ?e) (nivel_forma ?nf) (escala_borg ?b))
   (test (or (eq ?nf "inicial") (>= ?b 14) (>= ?e 80)))
   ?p <- (perfil-abstracto (nivel-asignado FALSE))
   =>
   (modify ?p (nivel "inicial")
              (nivel-asignado TRUE)
              (intensidad-max "baja")
              (duracion-min 30)
              (duracion-max 45)
   )
)

;; sets a base program for users age < 80, 
(defrule ABSTRACCION::nivel-mejora
   (declare (salience 20))
   (object  (is-a Usuario) 
            (edad ?e&:(< ?e 80)) 
            (nivel_forma "mejora") 
            (escala_borg ?b&:(< ?b 14))
   )
   ?p <- (perfil-abstracto (nivel-asignado FALSE))
   =>
   (modify ?p (nivel "mejora")
              (nivel-asignado TRUE)
              (intensidad-max "moderada")
              (duracion-min 45)
              (duracion-max 75)
   )
)

(defrule ABSTRACCION::nivel-mantenimiento
   (declare (salience 20))
   (object (is-a Usuario) 
            (edad ?e&:(< ?e 80)) 
            (nivel_forma "mantenimiento") 
            (escala_borg ?b&:(< ?b 14)))
   ?p <- (perfil-abstracto (nivel-asignado FALSE))
   =>
   (modify ?p (nivel "mantenimiento")
              (nivel-asignado TRUE)
              (intensidad-max "moderada")
              (duracion-min 50)
              (duracion-max 90)))

;; --- FASE 2.2: ASOCIACIÓN HEURÍSTICA (Objetivos Terapéuticos) ---

(defrule ABSTRACCION::objetivo-equilibrio
   (declare (salience 15))
   (object  (is-a Usuario) 
            (padece_de $? [riesgo_caidas] $?)
   )
   ?p <- (perfil-abstracto (objetivos $?objs))
   (test (not (member$ [equilibrio] $?objs)))
   =>
   (modify ?p (objetivos (create$ $?objs [equilibrio])))
)

(defrule ABSTRACCION::objetivo-resistencia
   (declare (salience 15))
   (object (is-a Usuario)
           (padece_de $? ?c&:(member$ ?c (create$ [diabetes] [obesidad] [enfermedad_cardiovascular] [hipertension])) $?))
   ?p <- (perfil-abstracto (objetivos $?objs))
   (test (not (member$ [resistencia] $?objs)))
   =>
   (modify ?p (objetivos (create$ $?objs [resistencia]))))

(defrule ABSTRACCION::objetivo-fuerza
   (declare (salience 15))
   (object (is-a Usuario) (padece_de $? [osteoporosis] $?))
   ?p <- (perfil-abstracto (objetivos $?objs))
   (test (not (member$ [fortalecimiento_muscular] $?objs)))
   =>
   (modify ?p (objetivos (create$ $?objs [fortalecimiento_muscular]))))

(defrule ABSTRACCION::objetivo-flexibilidad
   (declare (salience 15))
   (object (is-a Usuario)
           (padece_de $? ?c&:(member$ ?c (create$ [artrosis_rodilla] [dolor_lumbar] [movilidad_reducida])) $?))
   ?p <- (perfil-abstracto (objetivos $?objs))
   (test (not (member$ [flexibilidad] $?objs)))
   =>
   (modify ?p (objetivos (create$ $?objs [flexibilidad]))))

(defrule ABSTRACCION::objetivos-por-defecto
   (declare (salience 10))
   ?p <- (perfil-abstracto (objetivos))
   =>
   (modify ?p (objetivos (create$ [resistencia] [fortalecimiento_muscular]))))

;; --- FASE 2.3: REFINAMIENTO Y CREACIÓN DEL PROGRAMA ---

(defrule ABSTRACCION::refinar-y-crear-programa
   (declare (salience 5))
   ?u <- (object (is-a Usuario) (dias_disponibles ?disp))
   ?p <- (perfil-abstracto (nivel ?niv) (objetivos $?objs))
   (not (object (is-a Programa)))
   =>
   (bind ?dias-final (max 3 ?disp))
   (if (and (eq ?niv "inicial") (> ?dias-final 4)) then (bind ?dias-final 4))
   (if (and (eq ?niv "mejora") (> ?dias-final 5)) then (bind ?dias-final 5))
   (if (and (eq ?niv "mantenimiento") (> ?dias-final 6)) then (bind ?dias-final 6))

   (make-instance [programa_actual] of Programa
      (nivel_programa ?niv)
      (num_dias ?dias-final)
      (tiene_objetivo $?objs))

   (send ?u put-se_le_asigna (create$ [programa_actual]))
   (println "[ABSTRACCION] Programa generado -> Nivel: " ?niv
            " | Dias/semana: " ?dias-final
            " | Objetivos: " $?objs crlf))

;;; =========================================================
;;; PASO 2: SÍNTESIS - FILTRADO Y PLANIFICACIÓN CONSTRUCTIVA
;;; =========================================================

;; Plantilla para los candidatos válidos tras la poda médica
(deftemplate MAIN::ejercicio-candidato
   (slot ejercicio (type INSTANCE))
   (slot nombre (type STRING))
   (slot fase (type STRING))
   (slot duracion (type INTEGER))
   (slot puntuacion (type INTEGER) (default 0))
   (slot veces-usado (type INTEGER) (default 0))
   (slot ultimo-dia (type INTEGER) (default -1)))

;; Plantilla de control para la construcción paso a paso de sesiones
(deftemplate MAIN::estado-planificacion
   (slot dia-actual (type INTEGER) (default 1))
   (slot fase-actual (type STRING) (default "crear-sesion"))
   (slot principales-asignados (type INTEGER) (default 0))
   (slot complementarias-semana (type INTEGER) (default 0)))

;; Función auxiliar: cuenta cuántos elementos de ?lista1 están en ?lista2
(deffunction MAIN::contar-coincidencias (?lista1 ?lista2)
   (bind ?count 0)
   (progn$ (?elem ?lista1)
      (if (member$ ?elem ?lista2) then
         (bind ?count (+ ?count 1))))
   ?count)

;;; =========================================================
;;; MÓDULO 3: FILTRADO (Poda de contraindicaciones y valoración)
;;; =========================================================

(defmodule FILTRADO
   (import MAIN ?ALL)
   (export ?ALL))

;; Regla informativa: registra los ejercicios descartados por contraindicación médica
(defrule FILTRADO::notificar-contraindicacion
   (declare (salience 30))
   (object (is-a Usuario) (padece_de $?conds))
   (object (is-a Ejercicio)
           (nombre ?nom)
           (contraindicado_para $?contra))
   (test (> (contar-coincidencias $?contra $?conds) 0))
   =>
   (println "[FILTRADO] Excluido '" ?nom "' por contraindicacion medica."))

;; Proponer y puntuar ejercicios seguros y compatibles con el nivel
(defrule FILTRADO::seleccionar-y-puntuar-candidatos
   (declare (salience 20))
   (object (is-a Usuario) (padece_de $?conds))
   (perfil-abstracto (nivel ?niv)
                     (intensidad-max ?imax)
                     (objetivos $?objs-prog))
   ?ej <- (object (is-a Ejercicio)
                  (nombre ?nom)
                  (fase ?fase)
                  (duracion_min ?dur)
                  (intensidad ?int)
                  (nivel_minimo ?nmin)
                  (contraindicado_para $?contra)
                  (recomendado_para $?recom)
                  (trabaja_objetivo $?objs-ej))
   ;; 1. Poda por seguridad médica
   (test (= (contar-coincidencias $?contra $?conds) 0))
   ;; 2. Poda por intensidad máxima permitida
   (test (or (eq ?imax "moderada") (eq ?int "baja")))
   ;; 3. Poda por nivel mínimo exigido
   (test (or (neq ?niv "inicial") (eq ?nmin "inicial")))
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
              (puntuacion ?score))))

(defrule FILTRADO::resumen-filtrado
   (declare (salience 5))
   =>
   (bind ?total (length$ (find-all-facts ((?f ejercicio-candidato)) TRUE)))
   (println "[FILTRADO] Catalogo depurado: " ?total " ejercicios aptos disponibles." crlf))

;;; =========================================================
;;; MÓDULO 4: PLANIFICACION (Método constructivo: Proponer y Aplicar)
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
              (complementarias-semana 0))))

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
                (principales-asignados 0)))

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
   (modify ?est (fase-actual "principal")))

;; Paso 4.3: Asignar Ejercicios Principales (1 en inicial, 2 en mejora, 3 en mantenimiento;
;;           si el día llevará actividad complementaria, reserva 30 min extra para ella)
(defrule PLANIFICACION::asignar-principal
   (declare (salience 25))
   ?est <- (estado-planificacion (dia-actual ?d)
                                 (fase-actual "principal")
                                 (principales-asignados ?asig)
                                 (complementarias-semana ?comp-sem))
   (perfil-abstracto (nivel ?niv) (duracion-max ?dmax))
   (object (is-a Programa) (num_dias ?num-dias))
   ?ses <- (object (is-a Sesion)
                   (dia ?d)
                   (duracion_total ?dur-act)
                   (tiene_principal $?ya-asig))
   ;; Determinar si hoy toca actividad complementaria y cuál es el cupo de principales
   (test (< ?asig
            (if (eq ?niv "inicial") then 1
             else (if (and (>= ?num-dias 4)
                           (evenp ?d)
                           (< ?comp-sem (if (eq ?niv "mejora") then 1 else 2)))
                   then 1
                   else (if (eq ?niv "mejora") then 2 else 3)))))
   ?c1 <- (ejercicio-candidato (ejercicio ?ej)
                               (fase "principal")
                               (duracion ?dur)
                               (puntuacion ?p1)
                               (veces-usado ?u1)
                               (ultimo-dia ?ud1))
   (test (not (member$ ?ej $?ya-asig)))
   ;; Reservar 10 min de enfriamiento + 30 min extra si hoy toca complementaria
   (test (<= (+ ?dur-act ?dur
                (if (and (neq ?niv "inicial")
                         (>= ?num-dias 4)
                         (evenp ?d)
                         (< ?comp-sem (if (eq ?niv "mejora") then 1 else 2)))
                    then 40
                    else 10))
             ?dmax))
   (not (ejercicio-candidato
           (ejercicio ?ej2&:(not (member$ ?ej2 $?ya-asig)))
           (fase "principal")
           (duracion ?dur2&:(<= (+ ?dur-act ?dur2
                                   (if (and (neq ?niv "inicial")
                                            (>= ?num-dias 4)
                                            (evenp ?d)
                                            (< ?comp-sem (if (eq ?niv "mejora") then 1 else 2)))
                                       then 40
                                       else 10))
                                ?dmax))
           (puntuacion ?p2)
           (veces-usado ?u2)
           (ultimo-dia ?ud2&:(> (- ?p2 (* 5 ?u2) (if (= ?ud2 (- ?d 1)) then 25 else 0))
                                (- ?p1 (* 5 ?u1) (if (= ?ud1 (- ?d 1)) then 25 else 0))))))
   =>
   (slot-insert$ ?ses tiene_principal (+ 1 (length$ $?ya-asig)) ?ej)
   (send ?ses put-duracion_total (+ ?dur-act ?dur))
   (modify ?c1 (veces-usado (+ ?u1 1)) (ultimo-dia ?d))
   (modify ?est (principales-asignados (+ ?asig 1))))

;; Pasar a enfriamiento cuando se completa el bloque principal o no caben más ejercicios
(defrule PLANIFICACION::cerrar-principal
   (declare (salience 20))
   ?est <- (estado-planificacion (fase-actual "principal"))
   =>
   (modify ?est (fase-actual "enfriamiento")))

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
   (modify ?est (fase-actual "complementaria")))

;; Paso 4.5: Asignar Actividad Complementaria (en mejora/mantenimiento con >= 4 días)
(defrule PLANIFICACION::asignar-complementaria
   (declare (salience 15))
   ?est <- (estado-planificacion (dia-actual ?d)
                                 (fase-actual "complementaria")
                                 (complementarias-semana ?comp-sem))
   (perfil-abstracto (nivel ?niv&~"inicial") (duracion-max ?dmax))
   (object (is-a Programa) (num_dias ?num-dias&:(>= ?num-dias 4)))
   (test (evenp ?d))
   (test (< ?comp-sem (if (eq ?niv "mejora") then 1 else 2)))
   ?ses <- (object (is-a Sesion) (dia ?d) (duracion_total ?dur-act))
   ?c1 <- (ejercicio-candidato (ejercicio ?ej)
                               (fase "complementaria")
                               (duracion ?dur&:(<= (+ ?dur-act ?dur) ?dmax))
                               (puntuacion ?p1)
                               (veces-usado ?u1)
                               (ultimo-dia ?ud1))
   (not (ejercicio-candidato
           (fase "complementaria")
           (duracion ?dur2&:(<= (+ ?dur-act ?dur2) ?dmax))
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
                (fase-actual "crear-sesion")))

;; Avanzar al siguiente día si no corresponde actividad complementaria
(defrule PLANIFICACION::avanzar-dia-sin-complementaria
   (declare (salience 10))
   ?est <- (estado-planificacion (dia-actual ?d) (fase-actual "complementaria"))
   =>
   (modify ?est (dia-actual (+ ?d 1))
                (fase-actual "crear-sesion")))

;; Finalizar planificación cuando se han construido todos los días del programa
(defrule PLANIFICACION::finalizar-planificacion
   (declare (salience 45))
   (object (is-a Programa) (num_dias ?max-dias))
   ?est <- (estado-planificacion (dia-actual ?d&:(> ?d ?max-dias))
                                 (fase-actual ~"finalizado"))
   =>
   (modify ?est (fase-actual "finalizado"))
   (println "[PLANIFICACION] Rutina semanal de " ?max-dias " dias ensamblada correctamente." crlf))

;;; =========================================================
;;; PASO 3: MÓDULO 5 - SALIDA (Presentación del plan semanal)
;;; =========================================================

(deffunction MAIN::reemplazar-guiones (?texto)
   (bind ?str (str-cat ?texto))
   (while (neq (bind ?pos (str-index "_" ?str)) FALSE) do
      (bind ?antes (if (> ?pos 1) then (sub-string 1 (- ?pos 1) ?str) else ""))
      (bind ?despues (if (< ?pos (str-length ?str)) then (sub-string (+ ?pos 1) (str-length ?str) ?str) else ""))
      (bind ?str (str-cat ?antes " " ?despues)))
   ?str)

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
   ?res)

(deffunction MAIN::imprimir-bloque (?lista-ejercicios ?etiqueta)
   (progn$ (?ej ?lista-ejercicios)
      (bind ?nom (send ?ej get-nombre))
      (bind ?dur (send ?ej get-duracion_min))
      (bind ?int (send ?ej get-intensidad))
      (bind ?mat (formatear-lista (send ?ej get-material)))
      (println "   " ?etiqueta ": " ?nom
               " (" ?dur " min | intensidad: " ?int
               " | material: " ?mat ")")))

(defmodule SALIDA
   (import MAIN ?ALL))

(defrule SALIDA::mostrar-programa-personalizado
   (declare (salience 10))
   (object (is-a Usuario)
           (edad ?edad)
           (nivel_forma ?nforma)
           (escala_borg ?borg)
           (caidas_previas ?caidas)
           (padece_de $?conds))
   (object (is-a Programa)
           (nivel_programa ?nprog)
           (num_dias ?ndias)
           (tiene_objetivo $?objs)
           (se_compone_de $?sesiones))
   =>
   (println "===============================================================")
   (println "          PROGRAMA PERSONALIZADO DE ACTIVIDAD FISICA")
   (println "===============================================================")
   (println "PERFIL DEL PACIENTE:")
   (println "  - Edad: " ?edad " anos | Forma declarada: " ?nforma " | Borg: " ?borg "/20")
   (println "  - Caidas previas: " (if (eq ?caidas TRUE) then "Si" else "No"))
   (println "  - Condiciones clinicas activas: " (formatear-lista $?conds))
   (println crlf "PRESCRIPCION DEL PROGRAMA:")
   (println "  - Nivel asignado: " (upcase ?nprog))
   (println "  - Frecuencia: " ?ndias " dias/semana")
   (println "  - Objetivos terapeuticos: " (formatear-lista $?objs))
   (println "---------------------------------------------------------------")

   (progn$ (?ses $?sesiones)
      (bind ?dia (send ?ses get-dia))
      (bind ?dtot (send ?ses get-duracion_total))
      (println crlf "DIA " ?dia " (Duracion total: " ?dtot " minutos)")
      (imprimir-bloque (send ?ses get-tiene_calentamiento) "[Calentamiento] ")
      (imprimir-bloque (send ?ses get-tiene_principal)     "[Principal]     ")
      (imprimir-bloque (send ?ses get-tiene_complementario) "[Complementario]")
      (imprimir-bloque (send ?ses get-tiene_enfriamiento)  "[Enfriamiento]  "))

   (println crlf "===============================================================")
   (println "  Recomendacion: Detenga la sesion si el esfuerzo percibido")
   (println "  supera el nivel 14 en la escala de Borg o aparece mareo.")
   (println "===============================================================" crlf))