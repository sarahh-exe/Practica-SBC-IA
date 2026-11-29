;;; =====================================================================
;;; ontologia.clp - Transformacion de ontologia OWL a CLIPS (COOL)
;;; Cargar DESPUES de comun.clp y ANTES de salud.clp.
;;; =====================================================================

;;; ------------------ 1. DEFINICION DE CLASES ------------------------
(defclass Condicion_Salud
(is-a USER)
(slot nombre_condicion (type STRING)))

(defclass Objetivo_Ejercicio
(is-a USER)
(slot nombre_objetivo
    (type SYMBOL)
    (allowed-symbols Resistencia Fuerza Equilibrio Flexibilidad)))

(defclass Persona
    (is-a USER)
    (slot id_persona (type STRING))
    (slot edad (type INTEGER))
    (slot nivel_forma (type SYMBOL))
    (slot escala_borg (type INTEGER) (default -1))
    (slot historial_caidas (type SYMBOL))
    (slot problemas_movilidad (type SYMBOL))
    (multislot padece_de (type INSTANCE))
    (multislot prioriza_objetivo (type INSTANCE))
    (multislot tiene_programa (type INSTANCE)))

(defclass Ejercicio
    (is-a USER)
    (slot nombre_ejercicio (type SYMBOL))
    (slot intensidad (type SYMBOL))
    (slot dificultad (type SYMBOL))
    (slot duracion_recomendada (type INTEGER))
    (slot repeticiones (type INTEGER) (default 0))
    (slot material_necesario (type STRING))
    (multislot trabaja_objetivo (type INSTANCE))
    (multislot indicado_para (type INSTANCE))
    (multislot contraindicado_para (type INSTANCE)))
    (defclass Deporte
    (is-a Ejercicio))

(defclass Ejercicio_Calentamiento
    (is-a Ejercicio))

(defclass Ejercicio_Equilibrio
    (is-a Ejercicio))

(defclass Ejercicio_Flexibilidad
    (is-a Ejercicio))

(defclass Ejercicio_Fortalecimiento
    (is-a Ejercicio))

(defclass Ejercicio_Resistencia_Aerobico
    (is-a Ejercicio))

(defclass Ejercicio_Programado
    (is-a USER)
    (slot fase (type SYMBOL))
    (slot duracion_asignada (type INTEGER))
    (slot repeticiones_asignadas (type INTEGER) (default 0))
    (slot orden (type INTEGER))
    (multislot ejercicio_base (type INSTANCE)))

(defclass Sesion_Diaria
    (is-a USER)
    (slot dia_sesion (type INTEGER))
    (slot duracion_total (type INTEGER))
    (multislot incluye_calentamiento (type INSTANCE))
    (multislot incluye_ejercicio_principal (type INSTANCE))
    (multislot incluye_vuelta_calma (type INSTANCE))
    (multislot contiene_ejercicio_programado (type INSTANCE)))

(defclass Programa_Ejercicio
    (is-a USER)
    (slot nivel_programa (type SYMBOL))
    (slot dias_semana (type INTEGER))
    (multislot compuesto_por_sesion (type INSTANCE)))

;;; ------------------ 2. INSTANCIAS DEL CATALOGO ---------------------
(definstances ontologia-instancias

;; --- 4 Objetivos ---
(obj-resistencia of Objetivo_Ejercicio (nombre_objetivo Resistencia))
(obj-fuerza of Objetivo_Ejercicio (nombre_objetivo Fuerza))
(obj-equilibrio of Objetivo_Ejercicio (nombre_objetivo Equilibrio))
(obj-flexibilidad of Objetivo_Ejercicio (nombre_objetivo Flexibilidad))

;; --- 8 Condiciones de salud ---
(cond-cardiovascular-hipertension of Condicion_Salud
    (nombre_condicion "Enfermedad cardiovascular / Hipertensión"))
(cond-osteoporosis of Condicion_Salud
    (nombre_condicion "Osteoporosis"))
(cond-problemas-movilidad of Condicion_Salud
    (nombre_condicion "Problemas de movilidad"))
(cond-diabetes of Condicion_Salud
    (nombre_condicion "Diabetes"))
(cond-historial-caidas of Condicion_Salud
    (nombre_condicion "Historial de caídas"))
(cond-respiratoria of Condicion_Salud
    (nombre_condicion "Enfermedad respiratoria"))
(cond-obesidad-sobrepeso of Condicion_Salud
    (nombre_condicion "Sobrepeso"))
(cond-musculoesqueletica of Condicion_Salud
    (nombre_condicion "Problema musculoesquelético"))

;; --- 25 Ejercicios ---
(Caminar of Ejercicio_Resistencia_Aerobico
    (nombre_ejercicio Caminar)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 15)
    (material_necesario "ninguno")
    (trabaja_objetivo [obj-resistencia])
    (indicado_para [cond-cardiovascular-hipertension] [cond-diabetes] [cond-obesidad-sobrepeso]))

(Apoyo_Unipodal_Asistido of Ejercicio_Equilibrio
    (nombre_ejercicio Apoyo_Unipodal_Asistido)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 3)
    (material_necesario "apoyo estable")
    (trabaja_objetivo [obj-equilibrio])
    (indicado_para [cond-historial-caidas]))

(Bicicleta_Estatica of Ejercicio_Resistencia_Aerobico
    (nombre_ejercicio Bicicleta_Estatica)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 15)
    (material_necesario "bicicleta estatica")
    (trabaja_objetivo [obj-resistencia])
    (indicado_para [cond-cardiovascular-hipertension] [cond-obesidad-sobrepeso]))

(Caminar_Paso_Ligero of Ejercicio_Resistencia_Aerobico
    (nombre_ejercicio Caminar_Paso_Ligero)
    (intensidad moderada)
    (dificultad media)
    (duracion_recomendada 15)
    (material_necesario "ninguno")
    (trabaja_objetivo [obj-resistencia])
    (indicado_para [cond-cardiovascular-hipertension] [cond-obesidad-sobrepeso]))

(Caminar_Talon_Punta of Ejercicio_Equilibrio
    (nombre_ejercicio Caminar_Talon_Punta)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 3)
    (material_necesario "barandilla o apoyo cercano")
    (trabaja_objetivo [obj-equilibrio])
    (indicado_para [cond-historial-caidas]))

(Elevacion_Lateral_Pierna of Ejercicio_Equilibrio
    (nombre_ejercicio Elevacion_Lateral_Pierna)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 4)
    (material_necesario "silla o mesa estable")
    (trabaja_objetivo [obj-equilibrio]))

(Elevacion_Talones of Ejercicio_Fortalecimiento
    (nombre_ejercicio Elevacion_Talones)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 5)
    (material_necesario "silla o mesa estable")
    (trabaja_objetivo [obj-fuerza])
    (indicado_para [cond-historial-caidas]))

(Estiramiento_Cuadriceps of Ejercicio_Flexibilidad
    (nombre_ejercicio Estiramiento_Cuadriceps)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 3)
    (material_necesario "silla o apoyo estable")
    (trabaja_objetivo [obj-flexibilidad]))

(Estiramiento_Gemelos of Ejercicio_Flexibilidad
    (nombre_ejercicio Estiramiento_Gemelos)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 3)
    (material_necesario "pared o apoyo estable")
    (trabaja_objetivo [obj-flexibilidad]))

(Estiramiento_Isquiotibiales of Ejercicio_Flexibilidad
    (nombre_ejercicio Estiramiento_Isquiotibiales)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 3)
    (material_necesario "silla estable")
    (trabaja_objetivo [obj-flexibilidad]))

(Estiramiento_Tobillos of Ejercicio_Flexibilidad
    (nombre_ejercicio Estiramiento_Tobillos)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 3)
    (material_necesario "silla estable")
    (trabaja_objetivo [obj-flexibilidad]))

(Estiramiento_Triceps of Ejercicio_Flexibilidad
    (nombre_ejercicio Estiramiento_Triceps)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 3)
    (material_necesario "toalla")
    (trabaja_objetivo [obj-flexibilidad]))

(Extension_Cadera of Ejercicio_Fortalecimiento
    (nombre_ejercicio Extension_Cadera)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 5)
    (material_necesario "silla o mesa estable")
    (trabaja_objetivo [obj-fuerza])
    (indicado_para [cond-historial-caidas]))

(Extension_Rodilla of Ejercicio_Fortalecimiento
    (nombre_ejercicio Extension_Rodilla)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 5)
    (material_necesario "silla estable")
    (trabaja_objetivo [obj-fuerza])
    (indicado_para [cond-historial-caidas]))

(Extension_Triceps of Ejercicio_Fortalecimiento
    (nombre_ejercicio Extension_Triceps)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 5)
    (material_necesario "pesas ligeras")
    (trabaja_objetivo [obj-fuerza]))

(Flexion_Biceps of Ejercicio_Fortalecimiento
    (nombre_ejercicio Flexion_Biceps)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 5)
    (material_necesario "pesas ligeras")
    (trabaja_objetivo [obj-fuerza]))

(Flexion_Hombros of Ejercicio_Fortalecimiento
    (nombre_ejercicio Flexion_Hombros)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 5)
    (material_necesario "pesas ligeras")
    (trabaja_objetivo [obj-fuerza]))

(Flexion_Rodilla of Ejercicio_Fortalecimiento
    (nombre_ejercicio Flexion_Rodilla)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 5)
    (material_necesario "silla o mesa estable")
    (trabaja_objetivo [obj-fuerza])
    (indicado_para [cond-historial-caidas]))

(Marcha_Suave of Ejercicio_Calentamiento
    (nombre_ejercicio Marcha_Suave)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 5)
    (material_necesario "ninguno")
    (trabaja_objetivo [obj-resistencia])
    (indicado_para [cond-cardiovascular-hipertension] [cond-obesidad-sobrepeso]))

(Movilidad_Hombros of Ejercicio_Calentamiento
    (nombre_ejercicio Movilidad_Hombros)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 4)
    (material_necesario "ninguno")
    (trabaja_objetivo [obj-flexibilidad]))

(Movilidad_Tobillos of Ejercicio_Calentamiento
    (nombre_ejercicio Movilidad_Tobillos)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 4)
    (material_necesario "silla estable")
    (trabaja_objetivo [obj-flexibilidad]))

(Natacion of Deporte
    (nombre_ejercicio Natacion)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 20)
    (material_necesario "piscina supervisada")
    (trabaja_objetivo [obj-resistencia])
    (indicado_para [cond-cardiovascular-hipertension] [cond-obesidad-sobrepeso]))

(Rotacion_Cuello of Ejercicio_Flexibilidad
    (nombre_ejercicio Rotacion_Cuello)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 3)
    (material_necesario "ninguno")
    (trabaja_objetivo [obj-flexibilidad]))

(Sentarse_Levantarse of Ejercicio_Fortalecimiento
    (nombre_ejercicio Sentarse_Levantarse)
    (intensidad baja)
    (dificultad baja)
    (duracion_recomendada 5)
    (material_necesario "silla estable")
    (trabaja_objetivo [obj-fuerza])
    (indicado_para [cond-diabetes] [cond-historial-caidas]))

(Sentarse_Levantarse_Sin_Manos of Ejercicio_Equilibrio
    (nombre_ejercicio Sentarse_Levantarse_Sin_Manos)
    (intensidad baja)
    (dificultad media)
    (duracion_recomendada 3)
    (material_necesario "silla estable")
    (trabaja_objetivo [obj-equilibrio])))

;;; ------------------ 3. REGLA DE VERIFICACION -----------------------
(defrule ontologia-verificar-catalogo
(declare (salience 95))
=>
(bind ?n-ej (length$ (find-all-instances ((?x Ejercicio)) TRUE)))
(bind ?n-obj (length$ (find-all-instances ((?x Objetivo_Ejercicio)) TRUE)))
(bind ?n-cond (length$ (find-all-instances ((?x Condicion_Salud)) TRUE)))
(printout t "[ONTOLOGIA] Ejercicios: " ?n-ej
            " | Objetivos: " ?n-obj
            " | Condiciones: " ?n-cond crlf))

(defrule ontologia-verificar-relaciones-ejercicio
(declare (salience 90))
(object (is-a Ejercicio)
        (nombre_ejercicio ?nombre)
        (intensidad ?int)
        (duracion_recomendada ?dur)
        (trabaja_objetivo $?objs)
        (indicado_para $?inds)
        (contraindicado_para $?contras))
=>
(printout t "  - " ?nombre
            " [int=" ?int ", dur=" ?dur "min]"
            " -> objs=" ?objs
            " | ind=" ?inds
            " | contra=" ?contras crlf))