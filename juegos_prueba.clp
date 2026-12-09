;;; =====================================================================
;;; juegos_prueba.clp - Bateria de juegos de prueba (1..8)
;;; Orden de carga:
;;;   comun.clp -> ontologia.clp -> preguntas.clp -> salud.clp ->
;;;   planificacion.clp -> salida.clp -> main.clp -> juegos_prueba.clp
;;;
;;; Uso en CLIPS:
;;;   (reset)
;;;   (cargar-caso 1)   ;; 1..8
;;;   (run)
;;; =====================================================================

;;; Identificador del caso de prueba cargado actualmente (0 si no se ha
;;; llamado a cargar-caso tras un (reset)). Permite probar diferentes pruebas.
(defglobal ?*caso-activo* = 0)

;;; Posiciona el hecho de control 'estado' en la fase indicada ('?fase')
;;; para iniciar o aislar pruebas a partir de una fase concreta del flujo
;;; (preguntas, evaluacion, seleccion, planificacion o salida).
;;; Si ya existe al menos un hecho 'estado', actualiza su slot 'fase';
;;; si no existe ninguno, crea uno nuevo con dicha fase.
(deffunction prueba-ir-a-fase (?fase)
    (if (any-factp ((?e estado)) TRUE) then
        (do-for-all-facts ((?e estado)) TRUE
        (modify ?e (fase ?fase)))
    else
        (assert (estado (fase ?fase)))))

;;; ---------------------------------------------------------------------
;;; Caso 1: Perfil moderado estandar (68 años, forma media, 0 caidas)
;;; ---------------------------------------------------------------------
(deffunction caso-1-moderado-estandar ()
    (bind ?*caso-activo* 1)
    (assert (perfil-usuario
            (edad 68)
            (nivel-forma medio)
            (nivel-programa mejora)
            (borg 12)
            (historial-caidas 0)
            (movilidad normal)
            (condiciones Condicion_Diabetes Condicion_Obesidad_Sobrepeso)))
    (assert (objetivo-prioritario (nombre Resistencia) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Fuerza) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Equilibrio) (prioridad 1)))
    (assert (objetivo-prioritario (nombre Flexibilidad) (prioridad 1)))
    (prueba-ir-a-fase seleccion))

;;; -----------------------------------------------------------------------
;;; Caso 2: Sedentario, Borg >= 15 y patologia respiratoria/cardiovascular
;;; -----------------------------------------------------------------------
(deffunction caso-2-sedentario-borg-alto ()
    (bind ?*caso-activo* 2)
    (assert (perfil-usuario
            (edad 72)
            (nivel-forma sedentario)
            (nivel-programa inicial)
            (borg 16)
            (historial-caidas 0)
            (movilidad normal)
            (condiciones Condicion_Respiratoria Condicion_Cardiovascular_Hipertension)))
    (assert (objetivo-prioritario (nombre Resistencia) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Fuerza) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Equilibrio) (prioridad 1)))
    (assert (objetivo-prioritario (nombre Flexibilidad) (prioridad 1)))
    (prueba-ir-a-fase seleccion))

;;; ---------------------------------------------------------------------
;;; Caso 3: Caidas recurrentes (3 caidas) con movilidad normal
;;; ---------------------------------------------------------------------
(deffunction caso-3-caidas-recurrentes ()
    (bind ?*caso-activo* 3)
    (assert (perfil-usuario
            (edad 80)
            (nivel-forma medio)
            (nivel-programa mejora)
            (borg 12)
            (historial-caidas 3)
            (movilidad normal)
            (condiciones Condicion_Historial_Caidas Condicion_Osteoporosis)))
    (assert (objetivo-prioritario (nombre Resistencia) (prioridad 1)))
    (assert (objetivo-prioritario (nombre Fuerza) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Equilibrio) (prioridad 3)))
    (assert (objetivo-prioritario (nombre Flexibilidad) (prioridad 1)))
    (prueba-ir-a-fase seleccion))

;;; ---------------------------------------------------------------------
;;; Caso 4: >= 5 caidas y movilidad severa (85 años)
;;; ---------------------------------------------------------------------
(deffunction caso-4-caidas-muy-frecuentes-movilidad-severa ()
    (bind ?*caso-activo* 4)
    (assert (perfil-usuario
            (edad 85)
            (nivel-forma sedentario)
            (nivel-programa inicial)
            (borg 15)
            (historial-caidas 6)
            (movilidad severa)
            (condiciones Condicion_Historial_Caidas
                        Condicion_Problemas_Movilidad
                        Condicion_Musculoesqueletica)))
    (assert (objetivo-prioritario (nombre Resistencia) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Fuerza) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Equilibrio) (prioridad 3)))
    (assert (objetivo-prioritario (nombre Flexibilidad) (prioridad 2)))
    (prueba-ir-a-fase seleccion))

;;; ---------------------------------------------------------------------
;;; Caso 5: Plan aplazado por cribado previo (PAR-Q positivo)
;;; ---------------------------------------------------------------------
(deffunction caso-5-plan-aplazado-cribado ()
    (bind ?*caso-activo* 5)
    (assert (cribado-previo (motivos pecho-esfuerzo medicacion)))
    (prueba-ir-a-fase salida))

;;; ---------------------------------------------------------------------
;;; Caso 6: Flujo desde fase EVALUACION con Borg = -1 (no valorado)
;;; ---------------------------------------------------------------------
(deffunction caso-6-evaluacion-y-borg-desconocido ()
    (bind ?*caso-activo* 6)
    (assert (perfil-usuario
            (edad 77)
            (nivel-forma bajo)
            (nivel-programa pendiente)
            (borg -1)
            (historial-caidas 1)
            (movilidad reducida)
            (condiciones Condicion_Osteoporosis
                        Condicion_Historial_Caidas
                        Condicion_Problemas_Movilidad)))
    (prueba-ir-a-fase evaluacion))

;;; ---------------------------------------------------------------------
;;; Caso 7: Flujo completo desde fase PREGUNTAS
;;; ---------------------------------------------------------------------
(deffunction caso-7-flujo-completo-preguntas ()
    (bind ?*caso-activo* 7)
    (prueba-ir-a-fase preguntas))

;;; ---------------------------------------------------------------------
;;; Caso 8: Adulto mayor activo sin caidas ni limitaciones (plan amplio)
;;; ---------------------------------------------------------------------
(deffunction caso-8-plan-amplio-activo ()
    (bind ?*caso-activo* 8)
    (assert (perfil-usuario
            (edad 67)
            (nivel-forma alto)
            (nivel-programa mantenimiento)
            (borg 11)
            (historial-caidas 0)
            (movilidad normal)
            (condiciones)))
    (assert (objetivo-prioritario (nombre Resistencia) (prioridad 3)))
    (assert (objetivo-prioritario (nombre Fuerza) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Equilibrio) (prioridad 2)))
    (assert (objetivo-prioritario (nombre Flexibilidad) (prioridad 2)))
    (prueba-ir-a-fase seleccion))

;;; ---------------------------------------------------------------------
;;; Selector central de casos (llamar siempre despues de (reset))
;;; Funcionamiento: Selecciona y ejecuta la función correspondiente al
;;; número de caso indicado (`?num`, del 1 al 8) tras haber realizado un
;;; '(reset)'.
;;; Si el número está fuera de rango, informa y devuelve FALSE;
;;; en caso válido, imprime la confirmación y devuelve TRUE.
;;; ---------------------------------------------------------------------
(deffunction cargar-caso (?num)
    (switch ?num
        (case 1 then (caso-1-moderado-estandar))
        (case 2 then (caso-2-sedentario-borg-alto))
        (case 3 then (caso-3-caidas-recurrentes))
        (case 4 then (caso-4-caidas-muy-frecuentes-movilidad-severa))
        (case 5 then (caso-5-plan-aplazado-cribado))
        (case 6 then (caso-6-evaluacion-y-borg-desconocido))
        (case 7 then (caso-7-flujo-completo-preguntas))
        (case 8 then (caso-8-plan-amplio-activo))
        (default
            (printout t "[PRUEBAS] Caso no valido: " ?num ". Usa un numero del 1 al 8." crlf)
            (return FALSE)))
    (printout t "[PRUEBAS] Cargado caso " ?num crlf)
    TRUE)