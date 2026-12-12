;;; =====================================================================
;;; MODULO SALUD (salud.clp) - Evaluacion, seleccion y adaptacion
;;; Cargar despues de comun.clp y ontologia.clp.
;;; =====================================================================

;;; PLANTILLAS:
;;; Plantillas creadas para almacenar resultados intermedios

;;; Copia del perfil del usuario en la fase de 'seleccion'.
(deftemplate perfil-recibido-seleccion
    (slot edad (type INTEGER))
    (slot nivel-forma (type SYMBOL))
    (slot borg (type INTEGER))
    (slot historial-caidas (type INTEGER))
    (slot movilidad (type SYMBOL))
    (multislot condiciones (type SYMBOL)))

;;; Resultado de la evaluacion inicial y de seguridad de cada ejercicio.
(deftemplate ejercicio-evaluado
    (slot ejercicio (type INSTANCE))
    (slot nombre (type SYMBOL))
    (slot estado-adecuacion
        (type SYMBOL)
        (allowed-symbols adecuado condicionado no-adecuado))
    (slot motivo (type STRING)))

;;; Resumen del respaldo del ejercicio en la ontologia ('indicado_para').
(deftemplate respaldo-ontologico-ejercicio
    (slot nombre (type SYMBOL))
    (slot indicado-por-condicion (type SYMBOL) (allowed-symbols si no))
    (multislot condiciones-indicadas (type SYMBOL)))

;;; Precauciones adicionales detectadas por esfuerzo (Borg), caidas o movilidad.
(deftemplate precaucion-ejercicio
    (slot nombre (type SYMBOL))
    (slot tipo-precaucion (type SYMBOL))
    (slot detalle (type STRING)))

;;; Adaptacion final de ejercicios validos (no-adecuado).
(deftemplate ejercicio-priorizado
    (slot ejercicio (type INSTANCE))
    (slot nombre (type SYMBOL))
    (slot estado-adecuacion (type SYMBOL))
    (slot alineacion-objetivo
        (type SYMBOL)
        (allowed-symbols objetivo-prioritario objetivo-secundario))
    (slot respaldo-condicion
        (type SYMBOL)
        (allowed-symbols indicado-por-condicion sin-indicacion-especifica))
    (slot nivel-cautela
        (type SYMBOL)
        (allowed-symbols sin-precaucion con-precaucion))
    (slot categoria-preferencia
        (type SYMBOL)
        (allowed-symbols preferente condicionado-o-secundario respaldo))
    (multislot objetivos-cubiertos (type SYMBOL))
    (slot duracion-adaptada (type INTEGER))
    (slot intensidad-adaptada (type SYMBOL))
    (slot pauta-adaptacion (type STRING)))

;;; Recepcion del perfil en fase seleccion
;;; Copia el hecho 'perfil-usuario' a 'perfil-recibido-seleccion' una sola vez
;;; al entrar en la fase 'seleccion' para operar dentro del modulo de salud.
(defrule salud-recibir-perfil
    (declare (salience 40)) ; Se pone 40 para tener el perfil antes de evaluar los ejercicios  
    (estado (fase seleccion))
    (perfil-usuario (edad ?edad)
                    (nivel-forma ?nf)
                    (borg ?borg)
                    (historial-caidas ?caidas)
                    (movilidad ?mov)
                    (condiciones $?conds))
    (not (perfil-recibido-seleccion)) 
    =>
    (assert (perfil-recibido-seleccion
            (edad ?edad)
            (nivel-forma ?nf)
            (borg ?borg)
            (historial-caidas ?caidas)
            (movilidad ?mov)
            (condiciones ?conds))))

;;; EVALUACION INICIAL de adecuacion (forma y movilidad severa)
;;; Descarta de entrada ejercicios de intensidad alta cuando el nivel de forma
;;; es 'sedentario' o 'bajo' (salience 32 > 30 para aplicarse antes de la regla base).
(defrule salud-marcar-no-adecuado-por-forma
    (declare (salience 32))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (nivel-forma ?nf&:(or (eq ?nf sedentario) (eq ?nf bajo))))
    ?inst <- (object (is-a Ejercicio)
                     (nombre_ejercicio ?nombre)
                     (intensidad alta))
    (not (ejercicio-evaluado (nombre ?nombre)))
    =>
    (assert (ejercicio-evaluado
            (ejercicio ?inst)
            (nombre ?nombre)
            (estado-adecuacion no-adecuado)
            (motivo "Intensidad alta no adecuada inicialmente para nivel de forma sedentario o bajo."))))

;;; Descarta ejercicios con mayor exigencia de equilibrio, marcha o desplazamiento
;;; cuando la movilidad del perfil es 'severa'.

(defrule salud-marcar-no-adecuado-por-movilidad-severa
    (declare (salience 31))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (movilidad severa))
    ?inst <- (object (is-a Ejercicio)
             (nombre_ejercicio ?nombre&:(or (eq ?nombre Caminar_Paso_Ligero)
                                            (eq ?nombre Caminar_Talon_Punta)
                                            (eq ?nombre Apoyo_Unipodal_Asistido)
                                            (eq ?nombre Sentarse_Levantarse_Sin_Manos)
                                            (eq ?nombre Natacion))))
    (not (ejercicio-evaluado (nombre ?nombre)))
    =>
    (assert (ejercicio-evaluado
            (ejercicio ?inst)
            (nombre ?nombre)
            (estado-adecuacion no-adecuado)
            (motivo "Exigencia de movilidad/equilibrio elevada para movilidad severa."))))

;;; Marca como 'adecuado' los ejercicios de 'Ejercicio' que no hayan sido evaluados
;;; ni excluidos por las reglas de forma fisica baja/sedentaria o movilidad severa.

(defrule salud-evaluar-ejercicio-adecuado
    (declare (salience 30))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (nivel-forma ?nf) (movilidad ?mov))
    ?inst <- (object (is-a Ejercicio)
                     (nombre_ejercicio ?nombre)
                     (intensidad ?int)
                     (dificultad ?dif))
    (not (ejercicio-evaluado (nombre ?nombre)))

    ; Evita solaparse con la exclusion por forma fisica e intensidad alta
    (test (not (and (or (eq ?nf sedentario) (eq ?nf bajo)) (eq ?int alta))))

    ;; Evita solaparse con la exclusion por movilidad severa en ejercicios exigentes
    (test (not (and (eq ?mov severa)
                    (or (eq ?nombre Caminar_Paso_Ligero)
                        (eq ?nombre Caminar_Talon_Punta)
                        (eq ?nombre Apoyo_Unipodal_Asistido)
                        (eq ?nombre Sentarse_Levantarse_Sin_Manos)
                        (eq ?nombre Natacion)))))
    =>
    (assert (ejercicio-evaluado
            (ejercicio ?inst)
            (nombre ?nombre)
            (estado-adecuacion adecuado)
            (motivo (str-cat "Compatible con forma=" ?nf
                             ", movilidad=" ?mov
                             ", intensidad=" ?int
                             ", dificultad=" ?dif)))))

;;; RESTRICCIONES DE LA ONTOLOGIA Y DE CLIPS:

;;; Comprueba si el ejercicio tiene indicacion directa en la ontologia
;;; ('indicado_para') para alguna de las condiciones del perfil del usuario.

(defrule salud-aplicar-indicaciones-ontologia
    (declare (salience 25))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (condiciones $?conds))
    ?inst <- (object (is-a Ejercicio)
                     (nombre_ejercicio ?nombre)
                     (indicado_para $?inds))
    (not (respaldo-ontologico-ejercicio (nombre ?nombre)))
    =>
    (bind ?coincidencias (create$))
    (bind ?inds-names (create$))
    (foreach ?i ?inds
        (bind ?inds-names (create$ ?inds-names (instance-name ?i))))
    (foreach ?c ?conds
        (bind ?inst-cond (condicion-a-instancia ?c))
        (if (neq ?inst-cond FALSE) then
        (if (member$ (instance-name ?inst-cond) ?inds-names) then
        (bind ?coincidencias (create$ ?coincidencias ?c)))))
    (bind ?es-ind (if (> (length$ ?coincidencias) 0) then si else no))
    (assert (respaldo-ontologico-ejercicio
            (nombre ?nombre)
            (indicado-por-condicion ?es-ind)
            (condiciones-indicadas ?coincidencias))))

;;; Comprueba contraindicaciones de la ontologia.
;;; Si el ejercicio esta contraindicado para una condicion del perfil y aun no
;;; esta descartado, pasa su estado de adecuacion a 'no-adecuado'.
(defrule salud-restringir-contraindicado-ontologia
    (declare (salience 29))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (condiciones $?conds))
    (object (is-a Ejercicio)
            (nombre_ejercicio ?nombre)
            (contraindicado_para $?contras))
    (test (> (length$ ?contras) 0))
    ?ev <- (ejercicio-evaluado (nombre ?nombre)
                               (estado-adecuacion ?est&~no-adecuado))
    =>
    (bind ?excluir FALSE)
    (foreach ?c ?conds
        (bind ?inst-cond (condicion-a-instancia ?c))
        (if (and (neq ?inst-cond FALSE)
                 (member$ ?inst-cond ?contras)) then
        (bind ?excluir TRUE)))
    (if ?excluir then
        (modify ?ev
        (estado-adecuacion no-adecuado)
        (motivo "Contraindicado para una condicion declarada en el perfil."))))

;;; CAIDAS:
;;; 0 caidas: no hay restriccion por caidas.
;;; 1 caida: se permiten ejercicios, con precauciones en los exigentes 
;;; (se muestra la precaucion en una parte posterior del codigo).
;;; 2-4 caidas: se excluyen ejercicios con mayor exigencia de equilibrio.
;;; 5 o mas: solo se mantienen cuatro ejercicios sencillos con silla.

;;; Entre 2 y 4 caidas: descartar cinco actividades exigentes
;;; de equilibrio o desplazamiento si aun no estaban excluidas.
(defrule salud-restringir-caidas-recurrentes
    (declare (salience 24))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (historial-caidas ?caidas&:(>= ?caidas 2)))
    (test (<= ?caidas 4))
    ?ev <- (ejercicio-evaluado
           (nombre ?nombre&:(member$ ?nombre
           (create$ Caminar_Paso_Ligero Caminar_Talon_Punta
                Apoyo_Unipodal_Asistido Sentarse_Levantarse_Sin_Manos
                Natacion)))
           (estado-adecuacion ?est&~no-adecuado))
    =>
    (modify ?ev
        (estado-adecuacion no-adecuado)
        (motivo (str-cat "Excluido por " ?caidas
                         " caidas: ejercicio de equilibrio/desplazamiento exigente."))))

;;; 5 o mas caidas: excluye todo ejercicio que no pertenezca a la lista
;;; cerrada de cuatro ejercicios sencillos realizados en silla estable.
(defrule salud-restringir-caidas-muy-frecuentes
    (declare (salience 24))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (historial-caidas ?caidas&:(>= ?caidas 5)))
    ?ev <- (ejercicio-evaluado
           (nombre ?nombre)
           (estado-adecuacion ?est&~no-adecuado))
    (test (not (member$ ?nombre
          (create$ Movilidad_Tobillos Extension_Rodilla
                   Estiramiento_Isquiotibiales Estiramiento_Tobillos))))
    =>
    (modify ?ev
        (estado-adecuacion no-adecuado)
        (motivo (str-cat "Excluido por " ?caidas
                         " caidas: solo se conservan ejercicios sencillos con silla."))))

;;; PRECAUCIONES:
;;; Reglas de seguridad que condicionan ejercicios o emiten avisos en 'seleccion'.

;;; Condiciona los ejercicios no descartados cuando el esfuerzo percibido es alto (Borg >= 15).
(defrule salud-precaucion-borg-elevado
    (declare (salience 20))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (borg ?borg&:(>= ?borg 15)))
    ?ev <- (ejercicio-evaluado (nombre ?nombre)
                               (estado-adecuacion ?est&~no-adecuado))
    (not (precaucion-ejercicio (nombre ?nombre) (tipo-precaucion esfuerzo-borg)))
    =>
    (assert (precaucion-ejercicio
        (nombre ?nombre)
        (tipo-precaucion esfuerzo-borg)
        (detalle (str-cat "Esfuerzo percibido elevado (Borg=" ?borg
                          "): controlar fatiga y ajustar ritmo/intensidad."))))
    (modify ?ev
        (estado-adecuacion condicionado)
        (motivo (str-cat "Condicionado por Borg=" ?borg " (evitar fatiga excesiva)."))))

;;; Con 5 o mas caidas, incluso los cuatro ejercicios conservadores
;;; requieren precaucion. No se etiquetan como totalmente adecuados.
(defrule salud-precaucion-caidas-muy-frecuentes
    (declare (salience 21))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (historial-caidas ?caidas&:(>= ?caidas 5)))
    ?ev <- (ejercicio-evaluado (nombre ?nombre)
                               (estado-adecuacion adecuado))
    (not (precaucion-ejercicio
            (nombre ?nombre) (tipo-precaucion caidas-muy-frecuentes)))
    =>
    (assert (precaucion-ejercicio
        (nombre ?nombre)
        (tipo-precaucion caidas-muy-frecuentes)
        (detalle (str-cat ?caidas
          " caidas en 12 meses: ejercicio conservador con silla estable; "
          "recomendable valoracion profesional antes de realizarlo."))))
    (modify ?ev
      (estado-adecuacion condicionado)
      (motivo "Ejercicio sencillo condicionado por caidas muy frecuentes.")))

;;; Aplica la 'precaucion_movilidad' de la instancia cuando hay caidas (> 0)
;;; o movilidad distinta de 'normal' y el ejercicio aun no esta excluido.
(defrule salud-precaucion-caidas-y-movilidad
    (declare (salience 20))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (historial-caidas ?caidas)
                               (movilidad ?mov))
    (test (or (> ?caidas 0) (neq ?mov normal)))
    (object (is-a Ejercicio) (nombre_ejercicio ?nombre)
            (precaucion_movilidad ?detalle&~""))
    ?ev <- (ejercicio-evaluado (nombre ?nombre)
                               (estado-adecuacion ?est&~no-adecuado))
    (not (precaucion-ejercicio (nombre ?nombre) (tipo-precaucion caidas-movilidad)))
    =>
    (assert (precaucion-ejercicio
            (nombre ?nombre)
            (tipo-precaucion caidas-movilidad)
            (detalle ?detalle)))
    (modify ?ev
            (estado-adecuacion condicionado)
            (motivo (str-cat "Condicionado por caidas=" ?caidas
                             " / movilidad=" ?mov "."))))

;;; Emite un aviso general de seguridad si hay Borg >= 15, caidas previas o movilidad severa.
(defrule salud-aviso-seguridad-perfil
    (declare (salience 19))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (borg ?borg)
                               (historial-caidas ?caidas)
                               (movilidad ?mov))
    (test (or (>= ?borg 15) (> ?caidas 0) (eq ?mov severa)))
    (not (incidencia (origen seleccion) (mensaje ?m&:(str-index "Precaucion de seguridad" ?m))))
    =>
    (assert (incidencia
            (origen seleccion)
            (gravedad aviso)
            (mensaje (str-cat "Precaucion de seguridad: borg=" ?borg
                              ", historial-caidas=" ?caidas
                              ", movilidad=" ?mov
                              ". Evitar fatiga y dolor, comprobar apoyo/entorno y revisar medicacion/sintomas.")))))

;;; Aviso escalonado cuando hay 2 o mas caidas.
;;; No se hacen preguntas adicionales ni se crean nuevos estados.
(defrule salud-aviso-caidas-recurrentes
    (declare (salience 19))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (historial-caidas ?caidas&:(>= ?caidas 2)))
    (not (incidencia (origen seleccion)
         (mensaje ?m&:(str-index "Aviso por caidas recurrentes:" ?m))))
    =>
    (bind ?detalle
        (if (>= ?caidas 5) then
          "5 o mas caidas: solo ejercicios conservadores con silla; aconsejable valoracion profesional antes de realizarlos."
        else
          "2 a 4 caidas: se excluyen ejercicios exigentes de equilibrio y desplazamiento."))
    (assert (incidencia
        (origen seleccion)
        (gravedad aviso)
        (mensaje (str-cat "Aviso por caidas recurrentes: "
                          ?caidas " caidas. " ?detalle)))))

;;; PRIORIZACION:
;;; Clasifica cada ejercicio valido segun objetivos,
;;; la ontologia y precauciones para asignar una categoria.
(defrule salud-priorizar-ejercicios-objetivos
    (declare (salience 15))
    (estado (fase seleccion))
    ?ev <- (ejercicio-evaluado (ejercicio ?inst)
                               (nombre ?nombre)
                               (estado-adecuacion ?est&~no-adecuado))
    (object (is-a Ejercicio)
            (nombre_ejercicio ?nombre)
            (trabaja_objetivo $?objs)
            (intensidad ?int-base)
            (duracion_recomendada ?dur-base))
    (not (ejercicio-priorizado (nombre ?nombre)))
    =>
    ;; Recoger los nombres simbolicos de objetivos que trabaja el ejercicio
    (bind ?objs-ej (create$))
    (bind ?objs-names (create$))
    (foreach ?o ?objs
        (bind ?objs-names (create$ ?objs-names (instance-name ?o))))
    (do-for-all-instances ((?obj-inst Objetivo_Ejercicio))
        TRUE
        (if (member$ (instance-name ?obj-inst) ?objs-names) then
            (bind ?objs-ej (create$ ?objs-ej ?obj-inst:nombre_objetivo))))

    ;; Determinar si cubre algun objetivo prioritario relevante (prioridad >= 2)
    (bind ?cubre-prioritario FALSE)
    (do-for-all-facts ((?op objetivo-prioritario))
        (>= ?op:prioridad 2)
        (if (member$ ?op:nombre ?objs-ej) then
            (bind ?cubre-prioritario TRUE)))

    (bind ?alineacion (if ?cubre-prioritario
                          then objetivo-prioritario
                          else objetivo-secundario))

    ;; Comprobar si tiene indicacion directa en la ontologia para el perfil
    (bind ?tiene-ind FALSE)
    (do-for-all-facts ((?ro respaldo-ontologico-ejercicio))
        (eq ?ro:nombre ?nombre)
        (if (eq ?ro:indicado-por-condicion si) then
            (bind ?tiene-ind TRUE)))

    (bind ?respaldo (if ?tiene-ind
                        then indicado-por-condicion
                        else sin-indicacion-especifica))

    ;; Comprobar si existen precauciones activas para el ejercicio
    (bind ?tiene-prec FALSE)
    (do-for-all-facts ((?pr precaucion-ejercicio))
        (eq ?pr:nombre ?nombre)
        (bind ?tiene-prec TRUE))
    (bind ?cautela (if ?tiene-prec
                        then con-precaucion
                        else sin-precaucion))
    ;; Asignar categoria global de preferencia
    (bind ?categoria
        (if (and (eq ?est adecuado)
                 (eq ?alineacion objetivo-prioritario)
                 (eq ?cautela sin-precaucion))
            then preferente
            else (if (or (and (eq ?alineacion objetivo-prioritario)
                              (eq ?cautela con-precaucion))
                         (and (eq ?est adecuado)
                              (eq ?cautela sin-precaucion)))
                    then condicionado-o-secundario
                    else respaldo)))
    ;; Registrar el 'ejercicio-priorizado' con valores base iniciales
    (assert (ejercicio-priorizado
            (ejercicio ?inst)
            (nombre ?nombre)
            (estado-adecuacion ?est)
            (alineacion-objetivo ?alineacion)
            (respaldo-condicion ?respaldo)
            (nivel-cautela ?cautela)
            (categoria-preferencia ?categoria)
            (objetivos-cubiertos ?objs-ej)
            (duracion-adaptada (integer ?dur-base))
            (intensidad-adaptada ?int-base)
            (pauta-adaptacion "Pauta base inicial."))))

;;; ADAPTACION DE INTENSIDAD Y DURACION
;;; Ajusta intensidad, duracion entera y texto de pauta sobre cada
;;; 'ejercicio-priorizado' segun forma fisica, Borg y precauciones.

;;; Rebaja intensidad/duracion y añade pauta gradual si la forma es
;;; 'sedentario' o 'bajo', o si el esfuerzo percibido es elevado ('borg >= 15').
(defrule salud-adaptar-forma-baja-o-borg-alto
    (declare (salience 10))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (nivel-forma ?nf)
                               (borg ?borg))
    (test (or (eq ?nf sedentario) (eq ?nf bajo) (>= ?borg 15)))
    ?ep <- (ejercicio-priorizado (nombre ?nombre)
                                 (duracion-adaptada ?dur-act)
                                 (intensidad-adaptada ?int-act)
                                 (pauta-adaptacion ?pauta-act))
    (test (not (str-index "progresion gradual" ?pauta-act)))
    =>
    (bind ?nueva-int (if (or (eq ?nf sedentario) (>= ?borg 15))
                        then baja
                        else ?int-act))
    (bind ?nueva-dur (if (or (eq ?nf sedentario) (>= ?borg 15))
                        then (min ?dur-act 10)
                        else (min ?dur-act 15)))
    (bind ?nueva-pauta (str-cat ?pauta-act
                            " Aplicar progresion gradual y control de esfuerzo (borg="
                            ?borg ", forma=" ?nf "), evitando fatiga o dolor."))
    (modify ?ep
        (intensidad-adaptada ?nueva-int)
        (duracion-adaptada (integer ?nueva-dur))
        (pauta-adaptacion ?nueva-pauta)))

;;; Añade los detalles de todas las 'precaucion-ejercicio' asociadas al
;;; ejercicio cuando su 'nivel-cautela' es 'con-precaucion'.
(defrule salud-adaptar-pauta-por-precaucion
    (declare (salience 9))
    (estado (fase seleccion))
    ?ep <- (ejercicio-priorizado (nombre ?nombre)
                                 (nivel-cautela con-precaucion)
                                 (pauta-adaptacion ?pauta-act))
    (test (not (str-index "precaucion activa" ?pauta-act)))
    =>
    (bind ?detalles "")
    (do-for-all-facts ((?pr precaucion-ejercicio))
        (eq ?pr:nombre ?nombre)
        (bind ?detalles (str-cat ?detalles " [" ?pr:detalle "]")))
    (modify ?ep
        (pauta-adaptacion (str-cat ?pauta-act
                          " Requiere precaucion activa:" ?detalles))))

;;; Añade pauta de ritmo moderado y progresion controlada para perfiles de
;;; forma 'medio' o 'alto' con 'borg' menor que 15 en ejercicios 'adecuado'.
(defrule salud-adaptar-forma-media-alta
    (declare (salience 8))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (nivel-forma ?nf&:(or (eq ?nf medio) (eq ?nf alto)))
                               (borg ?borg))
    (test (and (>= ?borg 0) (< ?borg 15)))
    ?ep <- (ejercicio-priorizado (nombre ?nombre)
                                 (estado-adecuacion adecuado)
                                 (pauta-adaptacion ?pauta-act))
    (test (not (str-index "ritmo moderado" ?pauta-act)))
    =>
    (modify ?ep
        (pauta-adaptacion (str-cat ?pauta-act
                            " Mantener ritmo moderado y progresion controlada (borg="
                              ?borg ", forma=" ?nf ")."))))

;;; GENERACION DE CANDIDATOS
;;; Transforma cada ejercicio priorizado y adaptado
;;; que siga siendo valido en un hecho 'ejercicio-candidato'
;;; listo para la planificacion.

(defrule salud-generar-candidato
    ;; Prioridad baja (5) para ejecutarse tras la priorizacion (15) y la
    ;; adaptacion de intensidad, duracion y pauta (10..8), pero antes del
    ;; cierre de fase (-10).

    (declare (salience 5))
    (estado (fase seleccion))
    (ejercicio-priorizado
        (ejercicio ?inst)
        (nombre ?nombre)
        (estado-adecuacion ?est&~no-adecuado)
        (objetivos-cubiertos $?objs)
        (duracion-adaptada ?dur)
        (intensidad-adaptada ?int))
    (test (> (length$ ?objs) 0))
    (not (ejercicio-candidato (nombre ?nombre)))
    =>
    (bind ?objetivo (nth$ 1 ?objs))
    (bind ?prio 1)
    (do-for-all-facts ((?op objetivo-prioritario))
        (eq ?op:nombre ?objetivo)
        (bind ?prio ?op:prioridad))
    (bind ?clase (class ?inst))
    (bind ?fase
        (if (eq ?clase Ejercicio_Calentamiento) then
            calentamiento
        else
            (if (eq ?clase Ejercicio_Flexibilidad) then
                vuelta_calma
            else
                principal)))

    (assert (ejercicio-candidato
            (nombre ?nombre)
            (objetivo ?objetivo)
            (fase ?fase)
            (duracion ?dur)
            (intensidad ?int)
            (repeticiones 0)
            (prioridad ?prio))))

;;; FINALIZACION
;;; Finalizar la fase solo cuando existan candidatos
;;; Cierra `seleccion` pasando a `planificacion` si hay candidatos,
;;; o registra una incidencia de error bloqueando el avance si no hay ninguno.

(defrule salud-finalizar-seleccion-con-candidatos
    (declare (salience -10))
    ?st <- (estado (fase seleccion))
    (exists (ejercicio-candidato))
    =>
    (modify ?st (fase planificacion)))

(defrule salud-finalizar-seleccion-sin-candidatos
    (declare (salience -10))
    (estado (fase seleccion))
    (not (ejercicio-candidato))
    (not (incidencia (origen seleccion)
                     (mensaje ?m&:(str-index "Sin ejercicios candidatos" ?m))))
    =>
    (assert (incidencia
            (origen seleccion)
            (gravedad error)
            (mensaje "Sin ejercicios candidatos validos tras la evaluacion y seguridad; no se avanza a planificacion."))))
