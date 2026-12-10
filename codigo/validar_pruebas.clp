;;; =========================================================
;;; SCRIPT DE VALIDACION AUTOMATICA (Juegos de prueba T1-T8)
;;; Compatible con CLIPS 6.4.2
;;; =========================================================

(deffunction MAIN::check-eq (?etiqueta ?actual ?esperado)
   (if (eq ?actual ?esperado)
      then (return 0)
      else
         (println "   [FAIL] " ?etiqueta " -> obtenido: " ?actual " | esperado: " ?esperado)
         (return 1)))

(deffunction MAIN::check-true (?etiqueta ?condicion ?detalle)
   (if ?condicion
      then (return 0)
      else
         (println "   [FAIL] " ?etiqueta " -> " ?detalle)
         (return 1)))

(deffunction MAIN::verificar-caso
   (?id ?niv-esp ?imax-esp ?dses-esp ?ndias-esp ?cp-esp ?peso-esp
    ?rca-esp ?rcaa-esp ?ncomp-esp ?objs-esp)
   (bind ?errs 0)

   ;; 1. Comprobar existencia de [programa] y (perfil-abstracto)
   (if (not (instance-existp [programa])) then
      (println "   [FAIL] No se ha creado la instancia [programa].")
      (return 1))

   (bind ?pfs (find-fact ((?p perfil-abstracto)) TRUE))
   (if (= (length$ ?pfs) 0) then
      (println "   [FAIL] No existe el hecho (perfil-abstracto).")
      (return 1))
   (bind ?pf (nth$ 1 ?pfs))

   ;; Lectura del estado final
   (bind ?disp     (send [usuario_actual] get-dias_disponibles))
   (bind ?mat-usr  (send [usuario_actual] get-material_disponible))
   (bind ?cact     (fact-slot-value ?pf condiciones-activas))
   (bind ?cp       (fact-slot-value ?pf carga-patologica))
   (bind ?peso     (fact-slot-value ?pf categoria-peso))
   (bind ?rca      (fact-slot-value ?pf riesgo-caidas))
   (bind ?rcaa     (fact-slot-value ?pf riesgo-caidas-alto))
   (bind ?niv      (send [programa] get-nivel_programa))
   (bind ?imax     (send [programa] get-intensidad_maxima))
   (bind ?dses     (send [programa] get-duracion_sesion))
   (bind ?ndias    (send [programa] get-num_dias))
   (bind ?objs     (send [programa] get-tiene_objetivo))
   (bind ?sesiones (send [programa] get-se_compone_de))

   ;; 2. Verificacion de ABSTRACCION y CH (esperado vs obtenido)
   (bind ?errs (+ ?errs (check-eq "nivel_programa"     ?niv   ?niv-esp)))
   (bind ?errs (+ ?errs (check-eq "intensidad_maxima"  ?imax  ?imax-esp)))
   (bind ?errs (+ ?errs (check-eq "duracion_sesion"    ?dses  ?dses-esp)))
   (bind ?errs (+ ?errs (check-eq "num_dias"           ?ndias ?ndias-esp)))
   (bind ?errs (+ ?errs (check-eq "carga-patologica"   ?cp    ?cp-esp)))
   (bind ?errs (+ ?errs (check-eq "categoria-peso"     ?peso  ?peso-esp)))
   (bind ?errs (+ ?errs (check-eq "riesgo-caidas"      ?rca   ?rca-esp)))
   (bind ?errs (+ ?errs (check-eq "riesgo-caidas-alto" ?rcaa  ?rcaa-esp)))
   (bind ?errs (+ ?errs (check-eq "tiene_objetivo"     ?objs  ?objs-esp)))

   ;; Regla A12: si IMC >= 30 debe figurar [obesidad] en condiciones-activas
    (if (or (eq ?peso "obesidad") (eq ?peso "obesidad_severa")) then
        (bind ?errs (+ ?errs
            (check-true "A12 obesidad por IMC"
                        (neq (member$ [obesidad] ?cact) FALSE)
                        "IMC >= 30 pero [obesidad] no esta en condiciones-activas"))))
    

    ;; Todas las condiciones de Usuario.padece_de deben estar en condiciones-activas
    (progn$ (?pc (send [usuario_actual] get-padece_de))
        (bind ?errs (+ ?errs
            (check-true "A9 condicion en condiciones-activas"
                        (neq (member$ ?pc ?cact) FALSE)
                        (str-cat "falta " ?pc " en condiciones-activas")))))

   ;; 3. Invariantes globales de PLANIFICACION y seguridad clinica
   (bind ?errs (+ ?errs (check-eq "sesiones creadas" (length$ ?sesiones) ?ndias)))
   (bind ?errs (+ ?errs (check-true "rango dias (3-6)"
                                    (and (>= ?ndias 3) (<= ?ndias 6))
                                    (str-cat "num_dias=" ?ndias))))
   (bind ?errs (+ ?errs (check-true "no supera dias disponibles"
                                    (<= ?ndias ?disp)
                                    (str-cat ?ndias " > " ?disp))))

   (bind ?ncomp 0)
   (bind ?tope (tope-total ?dses))

   (progn$ (?s ?sesiones)
      (bind ?dia    (send ?s get-dia))
      (bind ?dtot   (send ?s get-duracion_total))
      (bind ?cal    (send ?s get-tiene_calentamiento))
      (bind ?princs (send ?s get-tiene_principal))
      (bind ?enf    (send ?s get-tiene_enfriamiento))
      (bind ?comp   (send ?s get-tiene_complementario))
      (bind ?todos  (create$ ?cal ?princs ?enf ?comp))

      ;; Estructura basica de sesion
      (bind ?errs (+ ?errs (check-eq (str-cat "Dia " ?dia " calentamientos") (length$ ?cal) 1)))
      (bind ?errs (+ ?errs (check-eq (str-cat "Dia " ?dia " enfriamientos")  (length$ ?enf) 1)))
      (bind ?errs (+ ?errs (check-true (str-cat "Dia " ?dia " minimo 1 principal")
                                       (>= (length$ ?princs) 1)
                                       "sin ejercicios principales")))

      ;; Sin duplicados en bloque principal
      (bind ?vistos (create$))
      (progn$ (?ep ?princs)
         (if (neq (member$ ?ep ?vistos) FALSE) then
            (println "   [FAIL] Dia " ?dia ": ejercicio principal duplicado " (send ?ep get-nombre))
            (bind ?errs (+ ?errs 1)))
         (bind ?vistos (create$ ?vistos ?ep)))

      ;; Reglas de actividad complementaria
      (if (> (length$ ?comp) 0) then
         (bind ?ncomp (+ ?ncomp (length$ ?comp)))
         (bind ?errs (+ ?errs (check-true (str-cat "Dia " ?dia " complementaria en dia par")
                                          (evenp ?dia)
                                          "asignada en dia impar")))
         (bind ?errs (+ ?errs (check-eq (str-cat "Dia " ?dia " 1 principal con complementaria")
                                        (length$ ?princs) 1)))
         (bind ?errs (+ ?errs (check-true (str-cat "Dia " ?dia " complementaria permitida")
                                          (and (neq ?dses "corta") (>= ?ndias 4))
                                          "no deberia haber complementaria en sesion corta o <4 dias"))))

      ;; Suma de duraciones y limites temporales
      (bind ?suma-dur 0)
      (progn$ (?e ?todos)
         (bind ?nom-e (send ?e get-nombre))
         (bind ?suma-dur (+ ?suma-dur (send ?e get-duracion_min)))

         ;; Seguridad medica (0 contraindicaciones)
         (bind ?errs (+ ?errs
            (check-eq (str-cat "Dia " ?dia " contraindicacion en " ?nom-e)
                      (contar-coincidencias (send ?e get-contraindicado_para) ?cact)
                      0)))

         ;; Material disponible
         (bind ?errs (+ ?errs
            (check-true (str-cat "Dia " ?dia " material de " ?nom-e)
                        (material-ok (send ?e get-material) ?mat-usr)
                        (str-cat "requiere " (formatear-lista (send ?e get-material))))))

         ;; Nivel e intensidad permitidos
         (bind ?errs (+ ?errs
            (check-true (str-cat "Dia " ?dia " nivel de " ?nom-e)
                        (<= (ord-nivel (send ?e get-nivel_minimo)) (ord-nivel ?niv))
                        (str-cat (send ?e get-nivel_minimo) " > " ?niv))))
         (bind ?errs (+ ?errs
            (check-true (str-cat "Dia " ?dia " intensidad de " ?nom-e)
                        (<= (ord-intensidad (send ?e get-intensidad)) (ord-intensidad ?imax))
                        (str-cat (send ?e get-intensidad) " > " ?imax))))

         ;; Equilibrio solo intensidad baja con riesgo de caidas
         (if (and (neq (member$ [riesgo_caidas] ?cact) FALSE)
                  (neq (member$ [equilibrio] (send ?e get-trabaja_objetivo)) FALSE)) then
            (bind ?errs (+ ?errs
               (check-eq (str-cat "Dia " ?dia " equilibrio baja intensidad en " ?nom-e)
                         (send ?e get-intensidad)
                         "baja")))))

      (bind ?errs (+ ?errs (check-eq (str-cat "Dia " ?dia " coherencia duracion_total")
                                     ?dtot ?suma-dur)))
      (bind ?errs (+ ?errs (check-true (str-cat "Dia " ?dia " duracion en rango [30.." ?tope "]")
                                       (and (>= ?dtot 30) (<= ?dtot ?tope))
                                       (str-cat "duracion_total=" ?dtot)))))

   (bind ?errs (+ ?errs (check-eq "total complementarias semana" ?ncomp ?ncomp-esp)))
   ?errs)

(deffunction MAIN::probar-caso
   (?id ?desc ?edad ?dact ?mact ?ddisp ?esf ?caid ?inm ?mar ?kg ?cm ?conds ?mats
    ?niv-esp ?imax-esp ?dses-esp ?ndias-esp ?cp-esp ?peso-esp
    ?rca-esp ?rcaa-esp ?ncomp-esp ?objs-esp)
   (println crlf "###############################################################")
   (println ">>> EJECUTANDO " ?id ": " ?desc)
   (println "###############################################################")
   (reset)
   (make-instance [usuario_actual] of Usuario
      (edad ?edad)
      (dias_activos ?dact)
      (meses_activo ?mact)
      (dias_disponibles ?ddisp)
      (esfuerzo_percibido ?esf)
      (caidas_previas ?caid)
      (inestabilidad_marcha ?inm)
      (mareo_al_levantarse ?mar)
      (peso ?kg)
      (altura ?cm)
      (padece_de ?conds)
      (material_disponible ?mats))
   (run)
   (bind ?errs (verificar-caso ?id ?niv-esp ?imax-esp ?dses-esp ?ndias-esp
                               ?cp-esp ?peso-esp ?rca-esp ?rcaa-esp ?ncomp-esp ?objs-esp))
   (if (= ?errs 0)
      then
         (println "[OK] " ?id " SUPERADO (0 errores de verificacion)." crlf)
         (return TRUE)
      else
         (println "[ERROR] " ?id " FALLIDO (" ?errs " error/es detectado/s)." crlf)
         (return FALSE)))

(deffunction MAIN::ejecutar-bateria-pruebas ()
   (bind ?ok 0)
   (bind ?fail 0)

   ;; T1: Base inicial (desarrollo)
   (if (probar-caso "T1" "Base sedentario (nivel inicial)"
          67 0 0 4 3 FALSE FALSE FALSE 72 170
          (create$)
          (create$ "ninguno" "silla")
          "inicial" "moderada" "media" 4 "baja" "normopeso" FALSE FALSE 0
          (create$ [fortalecimiento_muscular]))
      then (bind ?ok (+ ?ok 1)) else (bind ?fail (+ ?fail 1)))

   ;; T2: Base mejora (desarrollo)
   (if (probar-caso "T2" "Base activo reciente (nivel mejora)"
          68 3 4 5 4 FALSE FALSE FALSE 70 168
          (create$)
          (create$ "ninguno" "silla" "banda_elastica" "pesas_ligeras")
          "mejora" "moderada" "media" 5 "baja" "normopeso" FALSE FALSE 1
          (create$ [fortalecimiento_muscular] [resistencia]))
      then (bind ?ok (+ ?ok 1)) else (bind ?fail (+ ?fail 1)))

   ;; T3: Base mantenimiento (desarrollo, acotado a 6 dias)
   (if (probar-caso "T3" "Base activo consolidado (mantenimiento, tope 6 dias)"
          66 5 12 7 2 FALSE FALSE FALSE 68 172
          (create$)
          (create$ "ninguno" "silla" "banda_elastica" "pesas_ligeras" "bicicleta" "piscina")
          "mantenimiento" "moderada" "larga" 6 "baja" "normopeso" FALSE FALSE 2
          (create$ [fortalecimiento_muscular] [resistencia] [equilibrio]))
      then (bind ?ok (+ ?ok 1)) else (bind ?fail (+ ?fail 1)))

   ;; T4: Patologias especificas (diabetes + artrosis de rodilla)
   (if (probar-caso "T4" "Patologias especificas (diabetes + artrosis de rodilla)"
          72 3 8 4 5 FALSE FALSE FALSE 78 165
          (create$ [diabetes] [artrosis_rodilla])
          (create$ "ninguno" "silla" "banda_elastica" "bicicleta" "piscina")
          "mejora" "baja" "media" 4 "media" "sobrepeso" FALSE FALSE 1
          (create$ [fortalecimiento_muscular] [resistencia] [flexibilidad]))
      then (bind ?ok (+ ?ok 1)) else (bind ?fail (+ ?fail 1)))

   ;; T5: Caso complejo (87 anos, bajo peso, carga alta, riesgo caidas alto)
   (if (probar-caso "T5" "Caso complejo (87 anos, bajo peso, multimorbilidad)"
          87 2 10 5 5 TRUE TRUE TRUE 50 168
          (create$ [enfermedad_cardiovascular] [osteoporosis] [movilidad_reducida])
          (create$ "ninguno" "silla" "banda_elastica")
          "mejora" "baja" "corta" 3 "alta" "bajo_peso" TRUE TRUE 0
          (create$ [equilibrio] [fortalecimiento_muscular]))
      then (bind ?ok (+ ?ok 1)) else (bind ?fail (+ ?fail 1)))

   ;; T6: Informacion implicita (obesidad por IMC, Borg 7, inestabilidad + mareo)
   (if (probar-caso "T6" "Informacion implicita (IMC >= 35, Borg 7, riesgo alto sin caidas)"
          71 4 12 5 7 FALSE TRUE TRUE 98 165
          (create$)
          (create$ "ninguno" "silla" "pesas_ligeras" "piscina")
          "inicial" "baja" "corta" 3 "baja" "obesidad_severa" TRUE TRUE 0
          (create$ [equilibrio] [fortalecimiento_muscular]))
      then (bind ?ok (+ ?ok 1)) else (bind ?fail (+ ?fail 1)))

   ;; T7: Contraste A (5 meses de actividad + osteoporosis -> mejora)
   (if (probar-caso "T7" "Contraste A (5 meses de actividad + osteoporosis -> mejora)"
          70 4 5 5 3 FALSE FALSE FALSE 70 170
          (create$ [osteoporosis])
          (create$ "ninguno" "silla" "banda_elastica" "pesas_ligeras")
          "mejora" "moderada" "media" 5 "baja" "normopeso" TRUE FALSE 1
          (create$ [equilibrio] [fortalecimiento_muscular] [resistencia]))
      then (bind ?ok (+ ?ok 1)) else (bind ?fail (+ ?fail 1)))

   ;; T8: Contraste B (6 meses de actividad + osteoporosis -> mantenimiento)
   (if (probar-caso "T8" "Contraste B (6 meses de actividad + osteoporosis -> mantenimiento)"
          70 4 6 5 3 FALSE FALSE FALSE 70 170
          (create$ [osteoporosis])
          (create$ "ninguno" "silla" "banda_elastica" "pesas_ligeras")
          "mantenimiento" "moderada" "media" 5 "baja" "normopeso" TRUE FALSE 2
          (create$ [equilibrio] [fortalecimiento_muscular] [resistencia]))
      then (bind ?ok (+ ?ok 1)) else (bind ?fail (+ ?fail 1)))

   (println "===============================================================")
   (println "RESUMEN BATERIA DE PRUEBAS: " ?ok " SUPERADAS | " ?fail " FALLIDAS")
   (println "==============================================================="))