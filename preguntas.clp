
; =============================================
; Preguntas
; =============================================

(deffunction preguntar-edad ()
   (printout t "Introduce tu edad (65-120): ")
   (bind ?edad (read))

   (while (or (not (integerp ?edad)) (< ?edad 65) (> ?edad 120)) do
      (printout t "Edad invalida. Introduce una edad entre 65 y 120: ")
      (bind ?edad (read)))
   ?edad)


(deffunction preguntar-nivel-forma ()

   (printout t crlf)
   (printout t "===== NIVEL DE FORMA FISICA =====" crlf)
   (printout t "sedentario - No realizo ejercicio fisico habitualmente" crlf)
   (printout t "bajo       - Realizo actividad fisica ocasionalmente" crlf)
   (printout t "medio      - Realizo actividad fisica varias veces por semana" crlf)
   (printout t "alto       - Realizo ejercicio fisico frecuentemente e intenso" crlf)
   (printout t "================================" crlf)
   (printout t "Introduce tu nivel de forma (sedentario/bajo/medio/alto): ")
   (bind ?forma (read))

   (while (not (member$ ?forma (create$ sedentario bajo medio alto))) do
      (printout t "Forma invalida. Introduce sedentario, bajo, medio o alto: ")
      (bind ?forma (read)))

   ?forma)


(deffunction preguntar-borg ()

   (printout t crlf)
   (printout t "===== ESCALA DE BORG (6-20) =====" crlf)
   (printout t " 6  - Ningun esfuerzo" crlf)
   (printout t " 9  - Muy ligero" crlf)
   (printout t "11  - Ligero" crlf)
   (printout t "13  - Algo duro" crlf)
   (printout t "15  - Duro" crlf)
   (printout t "17  - Muy duro" crlf)
   (printout t "20  - Esfuerzo maximo" crlf)
   (printout t "-1  - No puedo valorar esta actividad" crlf crlf)
   (printout t "==============================" crlf)
   (printout t "Que esfuerzo sientes al caminar a tu ritmo habitual (6-20 o -1)? ")
   (bind ?borg (read))

   (while (or (not (integerp ?borg))
              (and (neq ?borg -1)
                   (or (< ?borg 6) (> ?borg 20)))) do

      (printout t "Valor invalido. Introduce un numero entre 6 y 20, o -1: ")
      (bind ?borg (read)))

   ?borg)


(deffunction preguntar-caidas ()
   (printout t "Cuantas caidas has sufrido en los ultimos 12 meses? ")
   (bind ?caidas (read))

   (while (or (not (integerp ?caidas))
              (< ?caidas 0)
              (> ?caidas 100)) do

      (printout t "Valor invalido. Introduce un numero entre 0 y 100: ")
      (bind ?caidas (read)))

   ?caidas)


(deffunction preguntar-movilidad ()

   (printout t crlf)
   (printout t "===== NIVEL DE MOVILIDAD =====" crlf)
   (printout t "normal  - Puedo moverme sin dificultades importantes" crlf)
   (printout t "reducida - Tengo dificultades o necesito alguna ayuda" crlf)
   (printout t "severa  - Tengo muchas dificultades o necesito asistencia" crlf)
   (printout t "==============================" crlf)
   (printout t "Introduce tu nivel de movilidad (normal/reducida/severa): ")
   (bind ?movilidad (read))

   (while (not (member$ ?movilidad (create$ normal reducida severa))) do

      (printout t "Valor invalido. Introduce normal, reducida o severa: ")
      (bind ?movilidad (read)))

   ?movilidad)


(deffunction preguntar-condiciones ()

   (printout t crlf)
   (printout t "===== CONDICIONES DE SALUD =====" crlf)
   (printout t "1 - Diabetes" crlf)
   (printout t "2 - Sobrepeso u obesidad" crlf)
   (printout t "3 - Hipertension o problemas cardiovasculares" crlf)
   (printout t "4 - Enfermedades respiratorias" crlf)
   (printout t "5 - Osteoporosis" crlf)
   (printout t "6 - Problemas musculoesqueleticos" crlf)
   (printout t "0 - Terminar seleccion" crlf)
   (printout t "================================" crlf)

   (bind ?condiciones (create$))
   (bind ?opcion -1)

   (while (neq ?opcion 0) do

      (printout t "Selecciona una condicion (0 para terminar): ")
      (bind ?opcion (read))

      (if (or (not (integerp ?opcion)) (< ?opcion 0) (> ?opcion 6))
         then
         (printout t "Opcion invalida." crlf)

       else
         (if (neq ?opcion 0)
            then
            (bind ?condicion
               (nth$ ?opcion
                  (create$
                    Condicion_Diabetes
                    Condicion_Obesidad_Sobrepeso
                    Condicion_Cardiovascular_Hipertension
                    Condicion_Respiratoria
                    Condicion_Osteoporosis
                    Condicion_Musculoesqueletica)))

            (if (not (member$ ?condicion ?condiciones))
               then
               (bind ?condiciones
                  (create$ ?condiciones ?condicion))))))

   ?condiciones)


; =============================================
; Crear Perfil
; =============================================

(deffunction crear-perfil ()

   ; 1. Recoger las respuestas
   (bind ?edad (preguntar-edad))
   (bind ?forma (preguntar-nivel-forma))
   (bind ?borg (preguntar-borg))
   (bind ?caidas (preguntar-caidas))
   (bind ?movilidad (preguntar-movilidad))
   (bind ?condiciones (preguntar-condiciones))

   ; 2. Incorporar el historial de caidas
   (if (> ?caidas 0) then
      (bind ?condiciones
         (create$ ?condiciones Condicion_Historial_Caidas)))

   ; 3. Incorporar los problemas de movilidad
   (if (neq ?movilidad normal) then
      (bind ?condiciones
         (create$ ?condiciones Condicion_Problemas_Movilidad)))

   ; 4. Crear el perfil del usuario
   (assert
      (perfil-usuario
         (edad ?edad)
         (nivel-forma ?forma)
         (nivel-programa pendiente)
         (borg ?borg)
         (historial-caidas ?caidas)
         (movilidad ?movilidad)
         (condiciones ?condiciones)))

   (printout t crlf "Perfil creado correctamente." crlf)
)


; =============================================
; INICIO AUTOMATICO DE PREGUNTAS
; =============================================

(defrule iniciar-preguntas
   ?e <- (estado (fase preguntas))
   =>
   (crear-perfil)
   (modify ?e (fase evaluacion))
)


; =============================================
; Evaluacion del perfil del usuario
; =============================================

; Usuarios sedentarios o con forma fisica baja
(defrule programa-inicial
   (estado (fase evaluacion))
   ?p <- (perfil-usuario
            (nivel-forma ?forma)
            (nivel-programa pendiente))
   (test (or (eq ?forma sedentario)
             (eq ?forma bajo)))
   =>
   (modify ?p (nivel-programa inicial))
)

; Usuarios con forma fisica media
(defrule programa-mejora
   (estado (fase evaluacion))
   ?p <- (perfil-usuario
            (nivel-forma medio)
            (nivel-programa pendiente))
   =>
   (modify ?p (nivel-programa mejora))
)

; Usuarios con forma fisica alta
(defrule programa-mantenimiento
   (estado (fase evaluacion))
   ?p <- (perfil-usuario
            (nivel-forma alto)
            (nivel-programa pendiente))
   =>
   (modify ?p (nivel-programa mantenimiento))
)


; =============================================
; ASIGNACION DE OBJETIVOS PRIORITARIOS
; =============================================

(defrule asignar-objetivos-prioritarios

   (estado (fase evaluacion))

   (perfil-usuario
      (nivel-programa ?nivel&~pendiente)
      (nivel-forma ?forma)
      (historial-caidas ?caidas)
      (movilidad ?movilidad)
      (condiciones $?condiciones))

   ; Solo crear los objetivos si aun no existen
   (not (objetivo-prioritario))

   =>

   ; Todos empiezan con prioridad 1
   (bind ?resistencia 1)
   (bind ?fuerza 1)
   (bind ?equilibrio 1)
   (bind ?flexibilidad 1)

   ; NIVEL DE FORMA
   (if (or (eq ?forma sedentario) (eq ?forma bajo)) then
      (bind ?resistencia 2)
      (bind ?fuerza 2))

   ; DIABETES
   (if (member$ Condicion_Diabetes ?condiciones) then
      (bind ?resistencia 2)
      (bind ?fuerza 2))

   ; OBESIDAD
   (if (member$ Condicion_Obesidad_Sobrepeso ?condiciones) then
      (bind ?resistencia 2)
      (bind ?fuerza 2))

   ; CARDIOVASCULAR / HIPERTENSION
   (if (member$ Condicion_Cardiovascular_Hipertension ?condiciones) then
      (bind ?resistencia 2))

   ; RESPIRATORIA
   (if (member$ Condicion_Respiratoria ?condiciones) then
      (bind ?resistencia 2))

   ; OSTEOPOROSIS
   (if (member$ Condicion_Osteoporosis ?condiciones) then
      (bind ?fuerza (max ?fuerza 2))
      (bind ?equilibrio (max ?equilibrio 2)))

   ; MUSCULOESQUELETICA
   (if (member$ Condicion_Musculoesqueletica ?condiciones) then
      (bind ?fuerza 2)
      (bind ?flexibilidad 2))

   ; CAIDAS
   (if (> ?caidas 0) then
      (bind ?equilibrio 3))

   ; MOVILIDAD REDUCIDA
   (if (eq ?movilidad reducida) then
      (bind ?fuerza 2)
      (bind ?equilibrio (max ?equilibrio 2)))

   ; MOVILIDAD SEVERA
   (if (eq ?movilidad severa) then
      (bind ?fuerza 2))

   ; GUARDAR LOS OBJETIVOS
   (assert
      (objetivo-prioritario
         (nombre Resistencia)
         (prioridad ?resistencia)))

   (assert
      (objetivo-prioritario
         (nombre Fuerza)
         (prioridad ?fuerza)))

   (assert
      (objetivo-prioritario
         (nombre Equilibrio)
         (prioridad ?equilibrio)))

   (assert
      (objetivo-prioritario
         (nombre Flexibilidad)
         (prioridad ?flexibilidad)))

   (printout t crlf "Objetivos prioritarios calculados." crlf)
)


; =============================================
; FINALIZACION DE LA EVALUACION
; =============================================

(defrule terminar-evaluacion

   ?e <- (estado (fase evaluacion))

   ; El nivel del programa ya debe estar calculado
   (perfil-usuario
      (nivel-programa ?nivel&~pendiente))

   ; Comprobar que existen los cuatro objetivos
   (objetivo-prioritario (nombre Resistencia))
   (objetivo-prioritario (nombre Fuerza))
   (objetivo-prioritario (nombre Equilibrio))
   (objetivo-prioritario (nombre Flexibilidad))

   =>
   (modify ?e (fase seleccion))
   (printout t crlf "Evaluacion terminada. Pasando a seleccion." crlf)
)
