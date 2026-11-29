; =====================================================================
; PRACTICA SBC - IA (UPC/FIB)
; comun.clp - Interfaces compartidas entre los tres integrantes
; Compatible con CLIPS 6.4.2
;
; SOLO contiene estructuras de hechos. No contiene reglas ni ejemplos.
;
; Convenciones:
; - Los simbolos son sensibles a mayusculas/minusculas.
; - Los nombres de ejercicios y condiciones deben coincidir con la
;   ontologia convertida a CLIPS (ej.: Caminar, Condicion_Diabetes).
; - La duracion siempre se expresa en minutos.
; - Borg = -1 significa "aun no preguntado". Acordad la escala
;   (6-20 o CR10) antes de definir validaciones y umbrales.
; - Las reglas que generen un candidato deben haber comprobado su seguridad.
; =====================================================================

; ---------- Estado del razonamiento (controlado desde main.clp) --------
(deftemplate estado
   (slot fase
      (type SYMBOL)
      (allowed-symbols preguntas evaluacion seleccion
                       planificacion validacion salida fin)))

; ---------- Modulo 1: preguntas y evaluacion ---------------------------
(deftemplate perfil-usuario
   (slot edad (type INTEGER))
   (slot nivel-forma
      (type SYMBOL)
      (allowed-symbols sedentario bajo medio alto))
   (slot nivel-programa
      (type SYMBOL)
      (allowed-symbols pendiente inicial mejora mantenimiento)
      (default pendiente))
   (slot borg (type INTEGER) (default -1))
   (slot historial-caidas
      (type SYMBOL)
      (allowed-symbols si no))
   (slot movilidad
      (type SYMBOL)
      (allowed-symbols normal reducida severa))
   (multislot condiciones (type SYMBOL)))

(deftemplate objetivo-prioritario
   (slot nombre
      (type SYMBOL)
      (allowed-symbols Resistencia Fuerza Equilibrio Flexibilidad))
   (slot prioridad (type INTEGER)))

; ---------- Modulo 2: salud y seleccion -------------------------------
; Un hecho por ejercicio candidato. "objetivo" es el objetivo principal.
(deftemplate ejercicio-candidato
   (slot nombre (type SYMBOL))
   (slot objetivo
      (type SYMBOL)
      (allowed-symbols Resistencia Fuerza Equilibrio Flexibilidad))
   (slot fase
      (type SYMBOL)
      (allowed-symbols calentamiento principal vuelta_calma))
   (slot duracion (type INTEGER))
   (slot intensidad
      (type SYMBOL)
      (allowed-symbols baja moderada alta))
   (slot repeticiones (type INTEGER) (default 0))
   (slot prioridad (type INTEGER)))

; ---------- Modulo 3: planificacion y salida --------------------------
(deftemplate configuracion-programa
   (slot dias (type INTEGER))
   (slot nivel
      (type SYMBOL)
      (allowed-symbols inicial mejora mantenimiento)))

(deftemplate sesion-planificada
   (slot dia (type INTEGER))
   (slot duracion-total (type INTEGER)))

(deftemplate ejercicio-planificado
   (slot dia (type INTEGER))
   (slot orden (type INTEGER))
   (slot nombre (type SYMBOL))
   (slot fase
      (type SYMBOL)
      (allowed-symbols calentamiento principal vuelta_calma))
   (slot duracion (type INTEGER))
   (slot intensidad
      (type SYMBOL)
      (allowed-symbols baja moderada alta))
   (slot repeticiones (type INTEGER) (default 0)))

; ---------- Senales de finalizacion entre modulos ----------------------
; Se afirman como: (evaluacion-completa), (seleccion-completa), etc.
(deftemplate evaluacion-completa)
(deftemplate seleccion-completa)
(deftemplate planificacion-completa)
(deftemplate validacion-completa)

; ---------- Avisos y fallos controlados --------------------------------
(deftemplate incidencia
   (slot origen
      (type SYMBOL)
      (allowed-symbols preguntas evaluacion seleccion
                       planificacion validacion))
   (slot gravedad
      (type SYMBOL)
      (allowed-symbols aviso error))
   (slot mensaje (type STRING)))

; =====================================================================
; IMPORTANTE: No introducir (reset), (run), reglas o hechos de ejemplo aqui.
; Cargar comun.clp ANTES que los ficheros con defrule que usan estas
; plantillas. El hecho (estado (fase preguntas)) se creara en main.clp.
; =====================================================================
