; Cargar después de comun.clp, salud.clp y planificacion.clp.

(deffunction salida-titulo-fase (?fase)
   (switch ?fase
      (case calentamiento then "Calentamiento")
      (case principal then "Parte principal")
      (case vuelta_calma then "Vuelta a la calma")
      (default (str-cat ?fase))))

(deffunction salida-imprimir-incidencias (?gravedad)
   (bind ?mostradas (create$))
   (do-for-all-facts ((?i incidencia)) (eq ?i:gravedad ?gravedad)
      (if (not (member$ ?i:mensaje ?mostradas)) then
         (printout t "- " ?i:mensaje crlf)
         (bind ?mostradas (create$ ?mostradas ?i:mensaje)))))

(deffunction salida-imprimir-sesion (?id ?dia ?total)
   (printout t crlf "Día " ?dia " · " ?total " min" crlf)
   (bind ?fase-anterior ninguna)
   (bind ?ejercicios
      (sort plan-ejercicio-de-orden-posterior
         (find-all-facts ((?e ejercicio-planificado)) (eq ?e:id-sesion ?id))))

   (foreach ?e ?ejercicios
      (bind ?fase (fact-slot-value ?e fase))
      (if (neq ?fase ?fase-anterior) then
         (printout t "  " (salida-titulo-fase ?fase) crlf)
         (bind ?fase-anterior ?fase))
      (bind ?nombre (fact-slot-value ?e nombre))
      (bind ?repeticiones (fact-slot-value ?e repeticiones))
      (printout t "    " (fact-slot-value ?e orden) ". "
                  ?nombre " · "
                  (fact-slot-value ?e duracion) " min · intensidad "
                  (fact-slot-value ?e intensidad))
      (if (> ?repeticiones 0) then
         (printout t " · " ?repeticiones " repeticiones"))
      (printout t crlf)))

(deffunction salida-imprimir-precauciones ()
   (if (any-factp ((?i incidencia)) (eq ?i:gravedad aviso)) then
      (printout t crlf "Avisos del programa" crlf)
      (salida-imprimir-incidencias aviso))

   (bind ?mostradas (create$))
   (bind ?encabezado-impreso FALSE)
   (do-for-all-facts ((?p precaucion-ejercicio))
      (any-factp ((?e ejercicio-planificado)) (eq ?e:nombre ?p:nombre))
      (bind ?linea (str-cat ?p:nombre ": " ?p:detalle))
      (if (not (member$ ?linea ?mostradas)) then
         (if (not ?encabezado-impreso) then
            (printout t crlf "Precauciones de los ejercicios programados" crlf)
            (bind ?encabezado-impreso TRUE))
         (printout t "- " ?linea crlf)
         (bind ?mostradas (create$ ?mostradas ?linea)))))

(defrule salida-recoger-fallo-de-seleccion
   (declare (salience -20))
   ?estado <- (estado (fase seleccion))
   (incidencia (origen seleccion) (gravedad error))
   (not (ejercicio-candidato))
   =>
   (modify ?estado (fase salida)))

(defrule salida-mostrar-error
   ?estado <- (estado (fase salida))
   (exists (incidencia (gravedad error)))
   =>
   (printout t crlf "No se ha podido generar un plan semanal" crlf)
   (salida-imprimir-incidencias error)
   (salida-imprimir-precauciones)
   (modify ?estado (fase fin)))

(defrule salida-mostrar-programa
   ?estado <- (estado (fase salida))
   (not (incidencia (gravedad error)))
   (configuracion-programa (nivel ?nivel) (dias ?dias))
   =>
   (printout t crlf "Programa semanal de ejercicios" crlf
               "Nivel: " ?nivel " | Días: " ?dias crlf)
   (loop-for-count (?dia 1 ?dias) do
      (do-for-fact ((?s sesion-planificada)) (= ?s:dia ?dia)
         (salida-imprimir-sesion ?s:id-sesion ?s:dia ?s:duracion-total)))
   (salida-imprimir-precauciones)
   (modify ?estado (fase fin)))

(defrule salida-falta-configuracion
   (estado (fase salida))
   (not (incidencia (gravedad error)))
   (not (configuracion-programa))
   =>
   (assert (incidencia (origen validacion) (gravedad error)
                       (mensaje "No hay una configuración semanal validada"))))
