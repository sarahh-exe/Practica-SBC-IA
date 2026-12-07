; Cargar después de comun.clp y salud.clp.

(deftemplate plan-progreso
   (slot nivel)
   (slot dias-objetivo (type INTEGER))
   (slot minutos-objetivo (type INTEGER))
   (slot siguiente-dia (type INTEGER) (default 1))
   (slot completada (allowed-symbols si no) (default no)))

(deftemplate plan-busqueda
   (slot minimo (type INTEGER))
   (slot maximo (type INTEGER))
   (slot total-disponible (type INTEGER))
   (multislot candidatos (type FACT-ADDRESS))
   (multislot rangos-pendientes (type INTEGER))
   (multislot pendientes (type FACT-ADDRESS)))

(deftemplate plan-rama
   (slot minutos (type INTEGER) (default 0))
   (slot disponibles (type INTEGER))
   (multislot restantes (type FACT-ADDRESS))
   (multislot seleccion (type FACT-ADDRESS))
   (multislot nombres (type SYMBOL))
   (multislot fases (type SYMBOL)))

(deftemplate plan-combinacion-usada
   (slot clave (type STRING)))

(deffunction plan-orden-fase (?fase)
   (switch ?fase
      (case calentamiento then 1)
      (case principal then 2)
      (case vuelta_calma then 3)
      (default 0)))

(deffunction plan-orden-intensidad (?intensidad)
   (switch ?intensidad
      (case baja then 1)
      (case moderada then 2)
      (case alta then 3)
      (default 0)))

(deffunction plan-nombre-posterior (?a ?b)
   (> (str-compare ?a ?b) 0))

(deffunction plan-clave-sesion (?nombres)
   (implode$ (sort plan-nombre-posterior ?nombres)))

(deffunction plan-puntuacion (?candidato)
   (bind ?nombre (fact-slot-value ?candidato nombre))
   (bind ?usos (length$ (find-all-facts ((?e ejercicio-planificado))
                                     (eq ?e:nombre ?nombre))))
   (- (fact-slot-value ?candidato prioridad) ?usos))

(deffunction plan-menor-preferencia (?a ?b)
   (bind ?pa (plan-puntuacion ?a))
   (bind ?pb (plan-puntuacion ?b))
   (if (neq ?pa ?pb) then (return (< ?pa ?pb)))
   (plan-nombre-posterior (fact-slot-value ?a nombre)
                         (fact-slot-value ?b nombre)))

(deffunction plan-candidato-posterior (?a ?b)
   (bind ?fa (plan-orden-fase (fact-slot-value ?a fase)))
   (bind ?fb (plan-orden-fase (fact-slot-value ?b fase)))
   (if (neq ?fa ?fb) then (return (> ?fa ?fb)))

   (bind ?ia (plan-orden-intensidad (fact-slot-value ?a intensidad)))
   (bind ?ib (plan-orden-intensidad (fact-slot-value ?b intensidad)))
   (if (neq ?ia ?ib) then
      (if (= ?fa 3) then (return (< ?ia ?ib)))
      (return (> ?ia ?ib)))
   (plan-nombre-posterior (fact-slot-value ?a nombre)
                         (fact-slot-value ?b nombre)))

(deffunction plan-duracion (?candidatos)
   (bind ?total 0)
   (foreach ?c ?candidatos
      (bind ?total (+ ?total (fact-slot-value ?c duracion))))
   ?total)

(deffunction plan-fases-alcanzables (?fases ?restantes)
   (if (= (length$ ?fases) 3) then (return TRUE))
   (foreach ?opcion ?restantes
      (bind ?fase (fact-slot-value ?opcion fase))
      (if (not (member$ ?fase ?fases)) then
         (bind ?fases (create$ ?fases ?fase))))
   (= (length$ ?fases) 3))

(deffunction plan-rangos-duracion (?objetivo ?total)
   (bind ?rangos (create$ ?objetivo (min 90 (+ ?objetivo 4))))
   (if (> ?objetivo 30) then
      (bind ?rangos (create$ ?rangos 30 (- ?objetivo 1))))
   (bind ?minimo (+ ?objetivo 5))
   (while (<= ?minimo (min 90 ?total)) do
      (bind ?rangos (create$ ?rangos ?minimo (min 90 (+ ?minimo 4))))
      (bind ?minimo (+ ?minimo 5)))
   ?rangos)

(deffunction plan-guardar-sesion (?dia ?candidatos)
   (bind ?id (sym-cat dia- ?dia))
   (bind ?orden 0)
   (bind ?nombres (create$))
   (assert (sesion-planificada (id-sesion ?id) (dia ?dia)
                              (duracion-total (plan-duracion ?candidatos))))
   (foreach ?c (sort plan-candidato-posterior ?candidatos)
      (bind ?orden (+ ?orden 1))
      (bind ?nombre (fact-slot-value ?c nombre))
      (bind ?nombres (create$ ?nombres ?nombre))
      (assert (ejercicio-planificado
         (id-sesion ?id) (orden ?orden) (nombre ?nombre)
         (fase (fact-slot-value ?c fase))
         (duracion (fact-slot-value ?c duracion))
         (intensidad (fact-slot-value ?c intensidad))
         (repeticiones (fact-slot-value ?c repeticiones)))))
   (assert (plan-combinacion-usada (clave (plan-clave-sesion ?nombres)))))

(deffunction plan-borrar-semana ()
   (do-for-all-facts ((?e ejercicio-planificado)) TRUE (retract ?e))
   (do-for-all-facts ((?s sesion-planificada)) TRUE (retract ?s))
   (do-for-all-facts ((?c configuracion-programa)) TRUE (retract ?c))
   (do-for-all-facts ((?u plan-combinacion-usada)) TRUE (retract ?u)))

(defrule plan-configurar-semana
   (estado (fase planificacion))
   (perfil-usuario (nivel-programa ?nivel&~pendiente) (edad ?edad) (borg ?borg)
                   (historial-caidas ?caidas) (movilidad ?movilidad)
                   (condiciones $?condiciones))
   (not (plan-progreso))
   =>
   (bind ?dias 3)
   (bind ?minutos 30)
   (switch ?nivel
      (case mejora then (bind ?dias 4) (bind ?minutos 40))
      (case mantenimiento then (bind ?dias 5) (bind ?minutos 45)))

   (if (or (eq ?movilidad severa) (>= ?borg 15) (>= ?caidas 2))
      then (bind ?dias 3) (bind ?minutos 30)
      else
      (if (or (>= ?edad 85) (eq ?movilidad reducida) (> ?caidas 0)
              (> (length$ ?condiciones) 0)) then
         (bind ?dias (max 3 (- ?dias 1)))
         (bind ?minutos (max 30 (- ?minutos 5)))))

   (assert (plan-progreso (nivel ?nivel) (dias-objetivo ?dias)
                          (minutos-objetivo ?minutos))))

(defrule plan-falta-perfil-evaluado
   ?estado <- (estado (fase planificacion))
   (not (perfil-usuario (nivel-programa ~pendiente)))
   =>
   (assert (incidencia (origen planificacion) (gravedad error)
                       (mensaje "Falta un perfil con el nivel del programa evaluado.")))
   (modify ?estado (fase salida)))

(defrule plan-iniciar-dia
   (estado (fase planificacion))
   (plan-progreso (minutos-objetivo ?objetivo) (completada no))
   (not (plan-busqueda))
   =>
   (bind ?candidatos
      (sort plan-menor-preferencia
         (find-all-facts ((?c ejercicio-candidato))
            (and (> ?c:duracion 0) (<= ?c:duracion 90) (>= ?c:repeticiones 0)))))
   (bind ?total (plan-duracion ?candidatos))
   (assert (plan-busqueda (minimo 30) (maximo 90) (candidatos ?candidatos)
                          (total-disponible ?total)
                          (rangos-pendientes (plan-rangos-duracion ?objetivo ?total)))))

(defrule plan-abrir-rango
   (estado (fase planificacion))
   ?busqueda <- (plan-busqueda (pendientes) (candidatos $?candidatos)
                               (total-disponible ?total)
                               (rangos-pendientes ?minimo ?maximo $?otros))
   =>
   (bind ?raiz (assert (plan-rama (disponibles ?total) (restantes ?candidatos))))
   (modify ?busqueda (minimo ?minimo) (maximo ?maximo)
                     (rangos-pendientes ?otros) (pendientes ?raiz)))

(defrule plan-descartar-rama-inviable
   (declare (salience 10))
   (estado (fase planificacion))
   ?rama <- (plan-rama (minutos ?minutos) (disponibles ?disponibles)
                       (fases $?fases) (restantes $?restantes))
   ?busqueda <- (plan-busqueda (pendientes ?rama $?otras)
                               (minimo ?minimo) (maximo ?maximo))
   (or (test (> ?minutos ?maximo))
       (test (< (+ ?minutos ?disponibles) ?minimo))
       (test (not (plan-fases-alcanzables ?fases ?restantes))))
   =>
   (retract ?rama)
   (modify ?busqueda (pendientes ?otras)))

(defrule plan-aceptar-sesion
   (declare (salience 5))
   (estado (fase planificacion))
   ?avance <- (plan-progreso (siguiente-dia ?dia) (dias-objetivo ?objetivo))
   ?rama <- (plan-rama (minutos ?minutos) (fases ?a ?b ?c)
                       (seleccion $?seleccion) (nombres $?nombres))
   ?busqueda <- (plan-busqueda (pendientes ?rama $?otras)
                               (minimo ?minimo) (maximo ?maximo))
   (test (<= ?minimo ?minutos ?maximo))
   (not (plan-combinacion-usada (clave ?clave&:(eq ?clave (plan-clave-sesion ?nombres)))))
   =>
   (plan-guardar-sesion ?dia ?seleccion)
   (retract ?busqueda)
   (do-for-all-facts ((?r plan-rama)) TRUE (retract ?r))
   (modify ?avance (siguiente-dia (+ ?dia 1))
                   (completada (if (= ?dia ?objetivo) then si else no))))

(defrule plan-proponer-ejercicio
   (estado (fase planificacion))
   ?rama <- (plan-rama (minutos ?minutos) (disponibles ?disponibles)
                       (restantes ?candidato $?resto) (seleccion $?seleccion)
                       (nombres $?nombres) (fases $?fases))
   ?busqueda <- (plan-busqueda (pendientes ?rama $?otras) (maximo ?maximo))
   (test (< ?minutos ?maximo))
   =>
   (bind ?duracion (fact-slot-value ?candidato duracion))
   (bind ?nombre (fact-slot-value ?candidato nombre))
   (bind ?disponibles (- ?disponibles ?duracion))
   (bind ?alternativa
      (assert (plan-rama (minutos ?minutos) (disponibles ?disponibles)
                         (restantes ?resto) (seleccion ?seleccion)
                         (nombres ?nombres) (fases ?fases))))
   (bind ?pendientes (create$ ?alternativa ?otras))

   (if (and (not (member$ ?nombre ?nombres)) (<= (+ ?minutos ?duracion) ?maximo)) then
      (bind ?fase (fact-slot-value ?candidato fase))
      (if (not (member$ ?fase ?fases)) then (bind ?fases (create$ ?fases ?fase)))
      (bind ?extension
         (assert (plan-rama (minutos (+ ?minutos ?duracion)) (disponibles ?disponibles)
                            (restantes ?resto) (seleccion ?seleccion ?candidato)
                            (nombres ?nombres ?nombre) (fases ?fases))))
      (bind ?pendientes (create$ ?extension ?pendientes)))

   (retract ?rama)
   (modify ?busqueda (pendientes ?pendientes)))

(defrule plan-agotar-rama
   (estado (fase planificacion))
   ?rama <- (plan-rama (minutos ?minutos) (restantes $?restantes))
   ?busqueda <- (plan-busqueda (pendientes ?rama $?otras) (maximo ?maximo))
   (or (test (= (length$ ?restantes) 0)) (test (= ?minutos ?maximo)))
   =>
   (retract ?rama)
   (modify ?busqueda (pendientes ?otras)))

(defrule plan-agotar-dia
   (estado (fase planificacion))
   ?avance <- (plan-progreso (completada no))
   ?busqueda <- (plan-busqueda (rangos-pendientes) (pendientes))
   =>
   (retract ?busqueda)
   (modify ?avance (completada si)))

(defrule plan-cerrar-semana
   ?estado <- (estado (fase planificacion))
   ?avance <- (plan-progreso (nivel ?nivel) (dias-objetivo ?objetivo)
                             (siguiente-dia ?siguiente) (completada si))
   =>
   (bind ?dias (- ?siguiente 1))
   (retract ?avance)
   (if (< ?dias 3) then
      (plan-borrar-semana)
      (assert (incidencia (origen planificacion) (gravedad error)
         (mensaje (str-cat "Sesiones distintas que se pudieron construir: " ?dias
                           ". Se requieren al menos 3 "
                           "con las tres fases y entre 30 y 90 minutos por sesión."))))
      (modify ?estado (fase salida))
   else
      (if (< ?dias ?objetivo) then
         (assert (incidencia (origen planificacion) (gravedad aviso)
            (mensaje (str-cat "Se han planificado " ?dias " de los " ?objetivo
                              " días previstos por falta de combinaciones distintas.")))))
      (assert (configuracion-programa (dias ?dias) (nivel ?nivel)))
      (modify ?estado (fase validacion))))

(deffunction plan-ejercicio-de-orden-posterior (?a ?b)
   (> (fact-slot-value ?a orden) (fact-slot-value ?b orden)))

(deffunction plan-validar-sesion (?sesion)
   (bind ?id (fact-slot-value ?sesion id-sesion))
   (bind ?total (fact-slot-value ?sesion duracion-total))
   (if (or (< ?total 30) (> ?total 90)) then (return FALSE))

   (bind ?ejercicios
      (sort plan-ejercicio-de-orden-posterior
         (find-all-facts ((?e ejercicio-planificado)) (eq ?e:id-sesion ?id))))
   (bind ?fases (create$))
   (bind ?nombres (create$))
   (bind ?fase-anterior 1)
   (bind ?orden 0)

   (foreach ?e ?ejercicios
      (bind ?orden (+ ?orden 1))
      (bind ?nombre (fact-slot-value ?e nombre))
      (bind ?fase (fact-slot-value ?e fase))
      (bind ?posicion (plan-orden-fase ?fase))
      (bind ?minutos (fact-slot-value ?e duracion))
      (bind ?intensidad (fact-slot-value ?e intensidad))
      (bind ?repeticiones (fact-slot-value ?e repeticiones))
      (if (or (neq ?orden (fact-slot-value ?e orden))
              (< ?posicion ?fase-anterior)
              (member$ ?nombre ?nombres)
              (<= ?minutos 0) (< ?repeticiones 0)
              (not (any-factp ((?c ejercicio-candidato))
                 (and (eq ?c:nombre ?nombre) (eq ?c:fase ?fase)
                      (= ?c:duracion ?minutos) (eq ?c:intensidad ?intensidad)
                      (= ?c:repeticiones ?repeticiones))))) then
         (return FALSE))
      (bind ?fase-anterior ?posicion)
      (if (not (member$ ?fase ?fases)) then
         (bind ?fases (create$ ?fases ?fase)))
      (bind ?nombres (create$ ?nombres ?nombre)))

   (if (and (= (length$ ?fases) 3) (= (plan-duracion ?ejercicios) ?total)) then
      (return (plan-clave-sesion ?nombres)))
   FALSE)

(deffunction plan-validar-semana (?dias)
   (bind ?sesiones (find-all-facts ((?s sesion-planificada)) TRUE))
   (if (or (< ?dias 3) (> ?dias 7) (neq ?dias (length$ ?sesiones))) then
      (return FALSE))

   (bind ?claves (create$))
   (loop-for-count (?dia 1 ?dias) do
      (bind ?sesiones-del-dia
         (find-all-facts ((?s sesion-planificada)) (= ?s:dia ?dia)))
      (if (neq (length$ ?sesiones-del-dia) 1) then (return FALSE))
      (bind ?sesion (nth$ 1 ?sesiones-del-dia))
      (if (neq (fact-slot-value ?sesion id-sesion) (sym-cat dia- ?dia)) then
         (return FALSE))
      (bind ?clave (plan-validar-sesion ?sesion))
      (if (or (eq ?clave FALSE) (member$ ?clave ?claves)) then (return FALSE))
      (bind ?claves (create$ ?claves ?clave)))

   (not (any-factp ((?e ejercicio-planificado))
      (not (any-factp ((?s sesion-planificada)) (eq ?s:id-sesion ?e:id-sesion))))))

(defrule plan-validar-resultado
   ?estado <- (estado (fase validacion))
   (configuracion-programa (dias ?dias))
   =>
   (if (not (plan-validar-semana ?dias)) then
      (plan-borrar-semana)
      (assert (incidencia (origen validacion) (gravedad error)
         (mensaje "El programa no superó la validación de días, fases, duración o variedad.")))
   else
      (do-for-all-facts ((?u plan-combinacion-usada)) TRUE (retract ?u)))
   (modify ?estado (fase salida)))
