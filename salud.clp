;;; =====================================================================
;;; salud.clp - Seleccion, seguridad, priorizacion y candidatos
;;; Cargar DESPUES de comun.clp y ontologia.clp.
;;; =====================================================================

(deftemplate perfil-recibido-seleccion
    (slot edad (type INTEGER))
    (slot nivel-forma (type SYMBOL))
    (slot nivel-programa (type SYMBOL))
    (slot borg (type INTEGER))
    (slot historial-caidas (type SYMBOL))
    (slot movilidad (type SYMBOL))
    (multislot condiciones (type SYMBOL)))

;;; ---------------------------------------------------------------------
;;; 1. Recibir el perfil creado por el companero 1
;;; ---------------------------------------------------------------------
(defrule salud-recibir-perfil
(declare (salience 50))
(estado (fase seleccion))
(evaluacion-completa)
(perfil-usuario (edad ?edad)
            (nivel-forma ?nf)
            (nivel-programa ?np)
            (borg ?borg)
            (historial-caidas ?caidas)
            (movilidad ?mov)
            (condiciones $?conds))
(not (perfil-recibido-seleccion))
=>
(assert (perfil-recibido-seleccion
        (edad ?edad)
        (nivel-forma ?nf)
        (nivel-programa ?np)
        (borg ?borg)
        (historial-caidas ?caidas)
        (movilidad ?mov)
        (condiciones ?conds)))
(printout t "[SALUD] Perfil recibido: edad=" ?edad
        " | forma=" ?nf
        " | programa=" ?np
        " | borg=" ?borg
        " | caidas=" ?caidas
        " | movilidad=" ?mov
        " | condiciones=" ?conds crlf))

(defrule salud-avisar-edad-fuera-rango
(declare (salience 45))
(estado (fase seleccion))
(perfil-recibido-seleccion (edad ?edad&:(< ?edad 65)))
(not (incidencia (origen seleccion) (mensaje ?m&:(str-index "65" ?m))))
=>
(assert (incidencia
        (origen seleccion)
        (gravedad aviso)
        (mensaje "La edad del perfil es inferior a 65 anos; revisar criterio del dominio."))))

;;; ----------------------------------------------------------------------------------
;;; 2. Determinar ejercicios adecuados segun forma fisica, enfermedades y limitaciones
;;; ----------------------------------------------------------------------------------
(deftemplate ejercicio-evaluado
(slot ejercicio (type INSTANCE))
(slot nombre (type SYMBOL))
(slot estado-adecuacion
    (type SYMBOL)
    (allowed-symbols adecuado condicionado no-adecuado))
(slot motivo (type STRING)))

;;; Regla base: marca como adecuados los ejercicios compatibles con el perfil inicial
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

;; Si es sedentario o bajo, no marcamos como 'adecuado' directo ejercicios de intensidad alta
(test (not (and (or (eq ?nf sedentario) (eq ?nf bajo))
                (eq ?int alta))))

;; Si la movilidad es severa, excluimos actividades de alta exigencia/desplazamiento exigente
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

;;; Regla de exclusion por forma fisica baja/sedentaria ante intensidad alta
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

;;; Regla de exclusion por movilidad severa en ejercicios exigentes de equilibrio/marcha/natacion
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

;;; ---------------------------------------------------------------------
;;; 3. Aplicar las indicaciones y contraindicaciones respaldadas por la ontologia
;;; ---------------------------------------------------------------------
(deftemplate respaldo-ontologico-ejercicio
    (slot nombre (type SYMBOL))
    (slot indicado-por-condicion (type SYMBOL) (allowed-symbols si no))
    (slot contraindicado-por-ontologia (type SYMBOL) (allowed-symbols si no))
    (multislot condiciones-indicadas (type SYMBOL))
    (multislot condiciones-contraindicadas (type SYMBOL)))

;;; Regla A: detecta si el ejercicio esta indicado para alguna condicion del perfil
(defrule salud-aplicar-indicaciones-ontologia
    (declare (salience 25))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (condiciones $?conds))
    ?inst <- (object (is-a Ejercicio)
                    (nombre_ejercicio ?nombre)
                    (indicado_para $?inds)
                    (contraindicado_para $?contras))
    (not (respaldo-ontologico-ejercicio (nombre ?nombre)))
    =>
    (bind ?coincidencias-ind (create$))
    (foreach ?c ?conds
        (if (member$ ?c ?inds) then
        (bind ?coincidencias-ind (create$ ?coincidencias-ind ?c))))
    (bind ?coincidencias-contra (create$))
    (foreach ?c ?conds
        (if (member$ ?c ?contras) then
        (bind ?coincidencias-contra (create$ ?coincidencias-contra ?c))))
    (bind ?es-ind (if (> (length$ ?coincidencias-ind) 0) then si else no))
    (bind ?es-contra (if (> (length$ ?coincidencias-contra) 0) then si else no))
    (assert (respaldo-ontologico-ejercicio
                (nombre ?nombre)
                (indicado-por-condicion ?es-ind)
                (contraindicado-por-ontologia ?es-contra)
                (condiciones-indicadas ?coincidencias-ind)
                (condiciones-contraindicadas ?coincidencias-contra))))

;;; Regla B: contraindicaciones/exclusiones segun perfil y ejercicio
(defrule salud-marcar-contraindicado-clips-caidas-exigentes
    (declare (salience 24))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (historial-caidas si)
                                (movilidad ?mov))
    ?ev <- (ejercicio-evaluado (nombre ?nombre&:(or (eq ?nombre Caminar_Talon_Punta)
                                                (eq ?nombre Apoyo_Unipodal_Asistido)
                                                (eq ?nombre Sentarse_Levantarse_Sin_Manos)
                                                (eq ?nombre Natacion)))
                            (estado-adecuacion ?est&~no-adecuado))
    =>
    (modify ?ev
        (estado-adecuacion no-adecuado)
        (motivo (str-cat "Restriccion por historial de caidas (movilidad=" ?mov ") en ejercicio exigente."))))

;;; ---------------------------------------------------------------------
;;; 4. Gestionar precauciones adicionales justificadas por las fuentes
;;; ---------------------------------------------------------------------
(deftemplate precaucion-ejercicio
    (slot nombre (type SYMBOL))
    (slot tipo-precaucion (type SYMBOL))
    (slot detalle (type STRING)))

;;; Precaucion por esfuerzo percibido elevado (Borg >= 15) o fatiga
(defrule salud-precaucion-borg-elevado
    (declare (salience 20))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (borg ?borg&:(>= ?borg 15)))
    ?ev <- (ejercicio-evaluado (nombre ?nombre)
                                (estado-adecuacion adecuado))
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

;;; Precaucion por historial de caidas o movilidad reducida en ejercicios de equilibrio/desplazamiento
(defrule salud-precaucion-caidas-y-movilidad
(declare (salience 20))
(estado (fase seleccion))
(perfil-recibido-seleccion (historial-caidas ?caidas)
                                (movilidad ?mov))
(test (or (eq ?caidas si) (eq ?mov reducida)))
?ev <- (ejercicio-evaluado (nombre ?nombre&:(or (eq ?nombre Caminar)
                                                (eq ?nombre Caminar_Paso_Ligero)
                                                (eq ?nombre Caminar_Talon_Punta)
                                                (eq ?nombre Apoyo_Unipodal_Asistido)
                                                (eq ?nombre Elevacion_Lateral_Pierna)
                                                (eq ?nombre Elevacion_Talones)
                                                (eq ?nombre Sentarse_Levantarse)
                                                (eq ?nombre Sentarse_Levantarse_Sin_Manos)))
                            (estado-adecuacion adecuado))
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

;;; Aviso general de seguridad para el perfil cuando hay caidas o Borg alto
(defrule salud-aviso-seguridad-perfil
    (declare (salience 19))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (borg ?borg)
                                (historial-caidas ?caidas)
                                (movilidad ?mov))
    (test (or (>= ?borg 15) (eq ?caidas si) (eq ?mov severa)))
    (not (incidencia (origen seleccion) (mensaje ?m&:(str-index "Precaucion de seguridad" ?m))))
    =>
    (assert (incidencia
                (origen seleccion)
                (gravedad aviso)
                (mensaje (str-cat "Precaucion de seguridad: borg=" ?borg
                                ", historial-caidas=" ?caidas
                                ", movilidad=" ?mov
                                ". Evitar fatiga y dolor, comprobar apoyo/entorno y revisar medicacion/sintomas.")))))

;;; ---------------------------------------------------------------------
;;; 5. Priorizar los ejercicios que contribuyen a los objetivos seleccionados
;;;    (evaluacion cualitativa por reglas, sin puntuacion numerica)
;;; ---------------------------------------------------------------------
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
    (slot duracion-adaptada (type STRING))
    (slot intensidad-adaptada (type SYMBOL))
    (slot pauta-adaptacion (type STRING)))

;;; 5a. Clasificar cualitativamente cada ejercicio no descartado
(defrule salud-priorizar-ejercicios-objetivos
    (declare (salience 15))
    (estado (fase seleccion))
    ?ev <- (ejercicio-evaluado (ejercicio ?inst)
                            (nombre ?nombre)
                            (estado-adecuacion ?est&~no-adecuado))
    (object (NAME ?inst)
        (trabaja_objetivo $?objs)
        (intensidad ?int-base)
        (duracion_recomendada ?dur-base))
    (not (ejercicio-priorizado (nombre ?nombre)))
    =>
    ;; Recoger nombres de objetivos cubiertos por el ejercicio
    (bind ?objs-ej (create$))
    (do-for-all-instances ((?obj-inst Objetivo_Ejercicio))
        TRUE
        (if (member$ ?obj-inst ?objs) then
            (bind ?objs-ej (create$ ?objs-ej ?obj-inst:nombre_objetivo))))

;; Comprobar si alguno de los objetivos del ejercicio es prioritario para el usuario
(bind ?cubre-prioritario FALSE)
(do-for-all-facts ((?op objetivo-prioritario))
    TRUE
    (if (member$ ?op:objetivo ?objs-ej) then
        (bind ?cubre-prioritario TRUE)))

    (bind ?alineacion (if ?cubre-prioritario
                        then objetivo-prioritario
                        else objetivo-secundario))

;; Comprobar si tiene indicacion respaldada por condicion del usuario
(bind ?tiene-ind FALSE)
(do-for-all-facts ((?ro respaldo-ontologico-ejercicio))
    (eq ?ro:nombre ?nombre)
    (if (eq ?ro:indicado-por-condicion si) then
        (bind ?tiene-ind TRUE)))

(bind ?respaldo (if ?tiene-ind
                    then indicado-por-condicion
                    else sin-indicacion-especifica))

;; Comprobar si tiene precauciones activas
(bind ?tiene-prec FALSE)
(do-for-all-facts ((?pr precaucion-ejercicio))
    (eq ?pr:nombre ?nombre)
    (bind ?tiene-prec TRUE))

(bind ?cautela (if ?tiene-prec
                then con-precaucion
                else sin-precaucion))

;; Categoria cualitativa de preferencia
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
        (duracion-adaptada ?dur-base)
        (intensidad-adaptada ?int-base)
        (pauta-adaptacion "Pauta base inicial."))))

;;;---------------------------------------------------------
;;; 6. Adaptar intensidad y duracion al perfil de la persona
;;;---------------------------------------------------------
;;; 6a. Adaptar intensidad y duracion ante forma sedentaria/baja o esfuerzo (Borg) elevado
(defrule salud-adaptar-forma-baja-o-borg-alto
    (declare (salience 10))
    (estado (fase seleccion))
    (perfil-recibido-seleccion (nivel-forma ?nf)
                                (borg ?borg))
    (test (or (eq ?nf sedentario) (eq ?nf bajo) (>= ?borg 15)))
    ?ep <- (ejercicio-priorizado (nombre ?nombre)
                                (intensidad-adaptada ?int-act)
                                (pauta-adaptacion ?pauta-act))
    (test (not (str-index "progresion gradual" ?pauta-act)))
    =>
    (bind ?nueva-int (if (or (eq ?nf sedentario) (>= ?borg 15))
                    then baja
                    else ?int-act))
    (bind ?nueva-dur (if (or (eq ?nf sedentario) (>= ?borg 15))
                    then "duracion reducida / fraccionada (5-10min)"
                    else "duracion moderada prudente (10-15min)"))
    (bind ?nueva-pauta (str-cat ?pauta-act
                            " Aplicar progresion gradual y control de esfuerzo (borg="
                            ?borg ", forma=" ?nf "), evitando fatiga o dolor."))
    (modify ?ep
        (intensidad-adaptada ?nueva-int)
        (duracion-adaptada ?nueva-dur)
        (pauta-adaptacion ?nueva-pauta)))

;;; 6b. Anadir pauta de precaución si el ejercicio tiene precauciones activas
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

;;; 6c. Mantener ritmo moderado controlado en forma media/alta con Borg moderado (<15)
(defrule salud-adaptar-forma-media-alta
  (declare (salience 8))
  (estado (fase seleccion))
  (perfil-recibido-seleccion (nivel-forma ?nf&:(or (eq ?nf medio) (eq ?nf alto)))
                                 (borg ?borg&:(< ?borg 15)))
  ?ep <- (ejercicio-priorizado (nombre ?nombre)
                               (estado-adecuacion adecuado)
                               (duracion-adaptada ?dur-base)
                               (pauta-adaptacion ?pauta-act))
  (test (not (str-index "ritmo moderado" ?pauta-act)))
  =>
  (modify ?ep
          (duracion-adaptada ?dur-base)
          (pauta-adaptacion (str-cat ?pauta-act
                                     " Mantener ritmo moderado y progresion controlada (borg="
                                     ?borg ", forma=" ?nf ")."))))