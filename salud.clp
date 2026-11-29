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

;;; Regla B: si hay contraindicacion respaldada en la ontologia para una condicion del usuario,
;;; pasa el ejercicio evaluado a 'no-adecuado'
(defrule salud-marcar-contraindicado-ontologia
    (declare (salience 24))
    (estado (fase seleccion))
    (respaldo-ontologico-ejercicio (nombre ?nombre)
                                (contraindicado-por-ontologia si)
                                (condiciones-contraindicadas $?c-contra))
    ?ev <- (ejercicio-evaluado (nombre ?nombre)
                            (estado-adecuacion ?est&~no-adecuado))
    =>
    (modify ?ev        
        (estado-adecuacion no-adecuado)
        (motivo (str-cat "Contraindicado por ontologia para: " ?c-contra))))