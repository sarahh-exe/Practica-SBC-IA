; Cargar después de comun.clp, ontologia.clp, salud.clp y planificacion.clp.

(deffunction salida-titulo-fase (?fase)
   (switch ?fase
      (case calentamiento then "Calentamiento")
      (case principal then "Parte principal")
      (case vuelta_calma then "Vuelta a la calma")
      (default (str-cat ?fase))))

(deffunction salida-imprimir-incidencias (?gravedad)
   (bind ?mostradas (create$))
   (do-for-all-facts ((?i incidencia)) (and (eq ?i:gravedad ?gravedad)
           (or (neq ?gravedad aviso) (neq ?i:origen seleccion)))
      (if (not (member$ ?i:mensaje ?mostradas)) then
         (printout t "- " ?i:mensaje crlf)
         (bind ?mostradas (create$ ?mostradas ?i:mensaje)))))

(deffunction salida-buscar-ejercicio (?nombre)
   (do-for-instance ((?ejercicio Ejercicio))
      (eq ?ejercicio:nombre_ejercicio ?nombre)
      (return (instance-address ?ejercicio)))
   FALSE)

(deffunction salida-nombre-visible (?nombre ?ejercicio)
   (if (neq ?ejercicio FALSE) then
      (bind ?nombre-visible (send ?ejercicio get-nombre_visible))
      (if (neq ?nombre-visible "") then (return ?nombre-visible)))
   (str-cat ?nombre))

(deffunction salida-nombres-programados ()
   (bind ?nombres (create$))
   (do-for-all-facts ((?e ejercicio-planificado)) TRUE
      (if (not (member$ ?e:nombre ?nombres)) then
         (bind ?nombres (create$ ?nombres ?e:nombre))))
   ?nombres)

(deffunction salida-imprimir-material (?nombres)
   (bind ?materiales (create$))
   (foreach ?nombre ?nombres
      (bind ?ejercicio (salida-buscar-ejercicio ?nombre))
      (if (neq ?ejercicio FALSE) then
         (bind ?material (send ?ejercicio get-material_necesario))
         ;; Una silla estable sirve en las tres variantes del catálogo.
         (if (member$ ?material (create$ "silla o mesa estable" "silla o apoyo estable")) then
            (bind ?material "silla estable"))
         (if (and (neq ?material "ninguno") (neq ?material "")
                  (not (member$ ?material ?materiales))) then
            (bind ?materiales (create$ ?materiales ?material)))))
   ;; Un apoyo genérico ya queda cubierto si el plan incluye una silla estable.
   (if (member$ "silla estable" ?materiales) then
      (bind ?materiales (delete-member$ ?materiales "apoyo estable")))
   (if (> (length$ ?materiales) 0) then
      (printout t crlf "Material y espacios para la semana" crlf)
      (foreach ?material ?materiales
         (printout t "- " ?material crlf))))

(deffunction salida-imprimir-sesion (?id ?dia ?total)
   (printout t crlf "Día " ?dia " · " ?total " min" crlf)
   (bind ?fase-anterior ninguna)
   (bind ?ejercicios
      (sort plan-ejercicio-de-orden-posterior
         (find-all-facts ((?e ejercicio-planificado)) (eq ?e:id-sesion ?id))))

   (foreach ?e ?ejercicios
      (bind ?fase (fact-slot-value ?e fase))
      (if (neq ?fase ?fase-anterior) then
         (if (neq ?fase-anterior ninguna) then (printout t crlf))
         (printout t "  " (salida-titulo-fase ?fase) crlf)
         (bind ?fase-anterior ?fase))
      (bind ?nombre (fact-slot-value ?e nombre))
      (bind ?ejercicio (salida-buscar-ejercicio ?nombre))
      (bind ?repeticiones (fact-slot-value ?e repeticiones))
      (printout t "    " (fact-slot-value ?e orden) ". "
                  (salida-nombre-visible ?nombre ?ejercicio) " · "
                  (fact-slot-value ?e duracion) " min · intensidad "
                  (fact-slot-value ?e intensidad))
      (if (> ?repeticiones 0) then
         (printout t " · " ?repeticiones " repeticiones"))
      (printout t crlf)
      (if (neq ?ejercicio FALSE) then
         (bind ?instrucciones (send ?ejercicio get-instrucciones_breves))
         (if (neq ?instrucciones "") then
            (printout t "       " ?instrucciones crlf)))))

(deffunction salida-imprimir-avisos (?nombres)
   (printout t crlf "Avisos para usted" crlf)
   (salida-imprimir-incidencias aviso)
   (bind ?hay-programa (> (length$ ?nombres) 0))
   (bind ?molestias FALSE)
   (do-for-fact ((?perfil perfil-usuario)) TRUE
      (bind ?molestias (member$ Condicion_Musculoesqueletica ?perfil:condiciones))
      (if (and ?hay-programa (> ?perfil:edad 69)
               (member$ ?perfil:nivel-forma (create$ sedentario bajo))) then
         (printout t "- Si hace poca actividad física, consulte con su médico antes de empezar el plan." crlf))
      (if (>= ?perfil:historial-caidas 5) then
         (printout t "- Si ha tenido varias caídas, consulte con un profesional antes de empezar una rutina nueva." crlf))
      (if (and (>= ?perfil:borg 15)
               (any-factp ((?c ejercicio-candidato))
                  (and (eq ?c:objetivo Resistencia) (member$ ?c:nombre ?nombres)))) then
         (printout t "- Como caminar le supone bastante esfuerzo, vaya más despacio o haga una pausa si se cansa." crlf)))

   (if ?hay-programa then
      (printout t "- Si un ejercicio le produce un dolor nuevo o aumenta claramente el que ya tiene, pare." crlf))

   (if (any-factp ((?p precaucion-ejercicio))
          (and (eq ?p:tipo-precaucion caidas-movilidad) (member$ ?p:nombre ?nombres))) then
      (printout t crlf "Apoyo y estabilidad durante los ejercicios" crlf)
      (do-for-all-facts ((?p precaucion-ejercicio))
         (and (eq ?p:tipo-precaucion caidas-movilidad) (member$ ?p:nombre ?nombres))
         (bind ?ejercicio (salida-buscar-ejercicio ?p:nombre))
         (printout t "- " (salida-nombre-visible ?p:nombre ?ejercicio) " · " ?p:detalle crlf)))

   (if (and ?molestias ?hay-programa) then
      (bind ?encabezado FALSE)
      (foreach ?zona (create$ rodilla tobillo cadera hombro codo cuello)
         (bind ?afectados (create$))
         (foreach ?nombre ?nombres
            (bind ?ejercicio (salida-buscar-ejercicio ?nombre))
            (if (and (neq ?ejercicio FALSE) (eq ?zona (send ?ejercicio get-zona_molestia))) then
               (bind ?afectados (create$ ?afectados (salida-nombre-visible ?nombre ?ejercicio)))))
         (if (> (length$ ?afectados) 0) then
            (if (not ?encabezado) then
               (printout t crlf "Si hoy tiene molestias articulares" crlf)
               (printout t "Si al hacer uno de estos ejercicios nota dolor en la zona indicada, déjelo para otro día." crlf)
               (bind ?encabezado TRUE))
            (printout t "- Dolor de " ?zona " · " (nth$ 1 ?afectados))
            (loop-for-count (?i 2 (length$ ?afectados)) do
               (printout t ", " (nth$ ?i ?afectados)))
            (printout t crlf)))))

(defrule salida-recoger-fallo-de-seleccion
   (declare (salience -20))
   ?estado <- (estado (fase seleccion))
   (incidencia (origen seleccion) (gravedad error))
   (not (ejercicio-candidato))
   =>
   (modify ?estado (fase salida)))

(defrule salida-mostrar-plan-aplazado
   ?estado <- (estado (fase salida))
   (cribado-previo (motivos ?primero $?resto))
   =>
   (bind ?motivos (create$ ?primero ?resto))
   (printout t crlf "Su programa de ejercicios queda aplazado." crlf)
   (foreach ?motivo ?motivos
      (switch ?motivo
         (case restriccion-cardiaca then (printout t "- Ha indicado que su médico limita la actividad física que puede hacer." crlf))
         (case pecho-esfuerzo then (printout t "- Ha indicado dolor en el pecho al hacer actividad física." crlf))
         (case pecho-reposo then (printout t "- Ha indicado dolor en el pecho sin estar haciendo ejercicio." crlf))
         (case mareo-desmayo then (printout t "- Ha indicado que pierde el equilibrio por mareos o que se ha desmayado." crlf))
         (case articulaciones then (printout t "- Ha indicado un problema de huesos o articulaciones que podría empeorar al hacer más ejercicio." crlf))
         (case medicacion then (printout t "- Ha indicado que toma medicación para la tensión arterial o el corazón." crlf))
         (case otro-motivo then (printout t "- Ha indicado otro motivo para evitar la actividad física." crlf))
         (case incompleto then (printout t "- El cuestionario quedó sin terminar." crlf))))
   (if (or (neq ?primero incompleto) (> (length$ ?motivos) 1)) then
      (printout t crlf "Antes de empezar un plan nuevo, consulte con su profesional sanitario." crlf))
   (modify ?estado (fase fin)))

(defrule salida-mostrar-error
   ?estado <- (estado (fase salida))
   (exists (incidencia (gravedad error)))
   =>
   (printout t crlf "No se ha podido generar un plan semanal" crlf)
   (salida-imprimir-incidencias error)
   (if (or (any-factp ((?p perfil-usuario)) (>= ?p:historial-caidas 5))
           (any-factp ((?i incidencia)) (and (eq ?i:gravedad aviso)
                                            (neq ?i:origen seleccion)))) then
      (salida-imprimir-avisos (create$)))
   (modify ?estado (fase fin)))

(defrule salida-mostrar-programa
   ?estado <- (estado (fase salida))
   (not (incidencia (gravedad error)))
   (configuracion-programa (nivel ?nivel) (dias ?dias))
   =>
   (printout t crlf "========================= PLAN SEMANAL =========================" crlf
               "Nivel: " ?nivel " | Días: " ?dias crlf)
   (bind ?nombres (salida-nombres-programados))
   (salida-imprimir-material ?nombres)
   (salida-imprimir-avisos ?nombres)
   (loop-for-count (?dia 1 ?dias) do
      (do-for-fact ((?s sesion-planificada)) (= ?s:dia ?dia)
         (salida-imprimir-sesion ?s:id-sesion ?s:dia ?s:duracion-total)))
   (printout t crlf "================================================================" crlf)
   (modify ?estado (fase fin)))

(defrule salida-falta-configuracion
   (estado (fase salida))
   (not (cribado-previo (motivos ? $?)))
   (not (incidencia (gravedad error)))
   (not (configuracion-programa))
   =>
   (assert (incidencia (origen validacion) (gravedad error)
                       (mensaje "No hay una configuración semanal validada"))))
