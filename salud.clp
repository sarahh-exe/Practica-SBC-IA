;;; =====================================================================
;;; MODULO SALUD (salud.clp) - Evaluacion, seleccion y adaptacion
;;; Cargar despues de comun.clp y ontologia.clp.
;;; Requiere: historial-caidas INTEGER en comun.clp.
;;; Usa: condicion-a-instancia, definida en ontologia.clp.
;;; Genera candidatos segun la plantilla ejercicio-candidato de comun.clp.
;;; IMPORTANTE: las contraindicaciones de la ontologia siguen pendientes.
;;; Los limites por numero de caidas son heuristicas para esta practica,
;;; no una evaluacion medica ni una garantia de seguridad.
;;; =====================================================================

(deftemplate perfil-recibido-seleccion
  (slot edad (type INTEGER))
  (slot nivel-forma (type SYMBOL))
  (slot borg (type INTEGER))
  (slot historial-caidas (type INTEGER))
  (slot movilidad (type SYMBOL))
  (multislot condiciones (type SYMBOL)))

(deftemplate ejercicio-evaluado
  (slot ejercicio (type INSTANCE))
  (slot nombre (type SYMBOL))
  (slot estado-adecuacion
     (type SYMBOL)
     (allowed-symbols adecuado condicionado no-adecuado))
  (slot motivo (type STRING)))

(deftemplate respaldo-ontologico-ejercicio
  (slot nombre (type SYMBOL))
  (slot indicado-por-condicion (type SYMBOL) (allowed-symbols si no))
  (multislot condiciones-indicadas (type SYMBOL)))

(deftemplate precaucion-ejercicio
  (slot nombre (type SYMBOL))
  (slot tipo-precaucion (type SYMBOL))
  (slot detalle (type STRING)))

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

;;; La conversion entre condiciones de perfil e instancias se realiza
;;; mediante condicion-a-instancia, definida en ontologia.clp.

;;; ---------------------------------------------------------------------
;;; 1. Recepcion del perfil en fase seleccion
;;; ---------------------------------------------------------------------
(defrule salud-recibir-perfil
  (declare (salience 40))
  ?st <- (estado (fase seleccion))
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

;;; ---------------------------------------------------------------------
;;; 2. Evaluacion inicial de adecuacion (forma y movilidad severa)
;;; ---------------------------------------------------------------------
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

(defrule salud-evaluar-ejercicio-adecuado
  (declare (salience 30))
  (estado (fase seleccion))
  (perfil-recibido-seleccion (nivel-forma ?nf)
                                 (movilidad ?mov))
  ?inst <- (object (is-a Ejercicio)
                   (nombre_ejercicio ?nombre)
                   (intensidad ?int)
                   (dificultad ?dif))
  (not (ejercicio-evaluado (nombre ?nombre)))
  (test (not (and (or (eq ?nf sedentario) (eq ?nf bajo))
                  (eq ?int alta))))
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

;;; ---------------------------------------------------------------------
;;; 3. Indicaciones ontologicas + restricciones/exclusiones en CLIPS
;;; ---------------------------------------------------------------------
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

;;; Comprobar contraindicaciones de la ontologia (si estan informadas)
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

;;; ---------------------------------------------------------------------
;;; CAIDAS - Criterios sencillos para la practica (NO criterios clinicos)
;;; 0 caidas: no hay restriccion adicional por caidas.
;;; 1 caida: se permiten ejercicios, con precauciones en los exigentes.
;;; 2-4 caidas: se excluyen ejercicios con mayor exigencia de equilibrio.
;;; 5 o mas: solo se mantienen cuatro ejercicios sencillos con silla.
;;; Estos limites son convenciones academicas, no umbrales clinicos.
;;; ---------------------------------------------------------------------

;;; Entre 2 y 4 caidas: descartar cinco actividades exigentes.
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

;;; Cinco o mas caidas: conservar solo ejercicios sencillos realizables
;;; sentado y con silla estable, segun el catalogo actual.
;;; La lista cerrada evita aceptar automaticamente futuros ejercicios.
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

;;; ---------------------------------------------------------------------
;;; 4. Precauciones justificadas por las fuentes
;;; ---------------------------------------------------------------------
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

(defrule salud-precaucion-caidas-y-movilidad
  (declare (salience 20))
  (estado (fase seleccion))
  (perfil-recibido-seleccion (historial-caidas ?caidas)
                                 (movilidad ?mov))
  (test (or (> ?caidas 0) (neq ?mov normal)))
  ?ev <- (ejercicio-evaluado (nombre ?nombre&:(or (eq ?nombre Caminar)
                                                  (eq ?nombre Caminar_Paso_Ligero)
                                                  (eq ?nombre Caminar_Talon_Punta)
                                                  (eq ?nombre Apoyo_Unipodal_Asistido)
                                                  (eq ?nombre Sentarse_Levantarse_Sin_Manos)
                                                  (eq ?nombre Natacion)
                                                  (eq ?nombre Elevacion_Lateral_Pierna)
                                                  (eq ?nombre Elevacion_Talones)
                                                  (eq ?nombre Sentarse_Levantarse)))
                             (estado-adecuacion ?est&~no-adecuado))
  (not (precaucion-ejercicio (nombre ?nombre) (tipo-precaucion caidas-movilidad)))
  =>
  (assert (precaucion-ejercicio
            (nombre ?nombre)
            (tipo-precaucion caidas-movilidad)
            (detalle (str-cat "Precaucion por caidas=" ?caidas
                              " / movilidad=" ?mov
                              ": entorno despejado, apoyo seguro y evitar giros bruscos."))))
  (modify ?ev
          (estado-adecuacion condicionado)
          (motivo (str-cat "Condicionado por caidas=" ?caidas
                           " / movilidad=" ?mov "."))))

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
                        ?caidas " caidas. " ?detalle))))
  (printout t "[SALUD] AVISO: " ?detalle crlf))

;;; ---------------------------------------------------------------------
;;; 5. Priorizacion cualitativa (sin puntuaciones numericas)
;;; ---------------------------------------------------------------------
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
  (bind ?objs-ej (create$))
  (bind ?objs-names (create$))
  (foreach ?o ?objs
    (bind ?objs-names (create$ ?objs-names (instance-name ?o))))
  (do-for-all-instances ((?obj-inst Objetivo_Ejercicio))
    TRUE
    (if (member$ (instance-name ?obj-inst) ?objs-names) then
      (bind ?objs-ej (create$ ?objs-ej ?obj-inst:nombre_objetivo))))

  (bind ?cubre-prioritario FALSE)
  (do-for-all-facts ((?op objetivo-prioritario))
    (>= ?op:prioridad 2)
    (if (member$ ?op:nombre ?objs-ej) then
      (bind ?cubre-prioritario TRUE)))

  (bind ?alineacion (if ?cubre-prioritario
                       then objetivo-prioritario
                       else objetivo-secundario))

  (bind ?tiene-ind FALSE)
  (do-for-all-facts ((?ro respaldo-ontologico-ejercicio))
    (eq ?ro:nombre ?nombre)
    (if (eq ?ro:indicado-por-condicion si) then
      (bind ?tiene-ind TRUE)))

  (bind ?respaldo (if ?tiene-ind
                      then indicado-por-condicion
                      else sin-indicacion-especifica))

  (bind ?tiene-prec FALSE)
  (do-for-all-facts ((?pr precaucion-ejercicio))
    (eq ?pr:nombre ?nombre)
    (bind ?tiene-prec TRUE))

  (bind ?cautela (if ?tiene-prec
                    then con-precaucion
                    else sin-precaucion))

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

;;; ---------------------------------------------------------------------
;;; 6. Adaptacion de intensidad y duracion (duracion en INTEGER)
;;; ---------------------------------------------------------------------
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
                                     " Requiere precaucion activa:"
                                     ?detalles))))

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

 ;;; ---------------------------------------------------------------------
;;; 7. Generacion de candidatos usando la plantilla de comun.clp
;;; ---------------------------------------------------------------------
;;; En la ontologia actual, calentamiento = Ejercicio_Calentamiento,
;;; vuelta_calma = Ejercicio_Flexibilidad, resto = principal.
;;; Esta distribucion de fases debe acordarse con planificacion.clp.
(defrule salud-generar-candidato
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
  ; Cada ejercicio de la ontologia actual trabaja un objetivo.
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

;;; ---------------------------------------------------------------------
;;; 8. Finalizar la fase solo cuando existan candidatos
;;; ---------------------------------------------------------------------
(defrule salud-finalizar-seleccion-con-candidatos
  (declare (salience -10))
  ?st <- (estado (fase seleccion))
  (exists (ejercicio-candidato))
  =>
  (modify ?st (fase planificacion))
  (printout t "[SALUD] Seleccion finalizada. Pasando a planificacion." crlf))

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
