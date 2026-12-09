;;; =====================================================================
;;; ontologia.clp - Transformacion de ontologia a CLIPS
;;; Cargar DESPUES de comun.clp y ANTES de salud.clp.
;;; =====================================================================


;;; DEFINICION DE CLASES:
;;; Patologias o factores clinicos/funcionales del dominio.
(defclass Condicion_Salud
    (is-a USER)
    (slot nombre_condicion (type STRING)))

;;; Objetivos fisicos posibles del programa de entrenamiento.
(defclass Objetivo_Ejercicio
    (is-a USER)
    (slot nombre_objetivo
        (type SYMBOL)
        (allowed-symbols Resistencia Fuerza Equilibrio Flexibilidad)))

;;; Perfil de la persona usuaria y sus relaciones con condiciones,
;;; objetivos y programas generados.
(defclass Persona
    (is-a USER)
    (slot id_persona (type STRING))
    (slot edad (type INTEGER))
    (slot nivel_forma
        (type SYMBOL)
        (allowed-symbols sedentario bajo medio alto))
    (slot escala_borg (type INTEGER) (default -1))
    (slot historial_caidas (type INTEGER) (range 0 100))
    (slot problemas_movilidad
        (type SYMBOL)
        (allowed-symbols normal reducida severa))
    (multislot padece_de (type INSTANCE))
    (multislot prioriza_objetivo (type INSTANCE))
    (multislot tiene_programa (type INSTANCE)))

;;; Clase base del catalogo de ejercicios con parametros, instrucciones
;;; y enlaces a objetivos y condiciones de salud.
(defclass Ejercicio
    (is-a USER)
    (slot nombre_ejercicio (type SYMBOL))
    (slot nombre_visible (type STRING) (default ""))
    (slot instrucciones_breves (type STRING) (default ""))
    (slot zona_molestia (type SYMBOL)
        (allowed-symbols ninguna rodilla tobillo cadera hombro codo cuello)
        (default ninguna))
    (slot precaucion_movilidad (type STRING) (default ""))
    (slot intensidad
        (type SYMBOL)
        (allowed-symbols baja moderada alta))
    (slot dificultad
        (type SYMBOL)
        (allowed-symbols baja media alta))
    (slot duracion_recomendada (type INTEGER))
    (slot repeticiones (type INTEGER) (default 0))
    (slot material_necesario (type STRING))
    (multislot trabaja_objetivo (type INSTANCE))
    (multislot indicado_para (type INSTANCE))
    (multislot contraindicado_para (type INSTANCE)))

;;; Subclases especializadas de Ejercicio (heredan todos sus slots).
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

;;; Especificacion de un ejercicio dentro de una sesion (fase, tiempo/reps y orden).
(defclass Ejercicio_Programado
    (is-a USER)
    (slot fase (type SYMBOL))
    (slot duracion_asignada (type INTEGER))
    (slot repeticiones_asignadas (type INTEGER) (default 0))
    (slot orden (type INTEGER))
    (multislot ejercicio_base (type INSTANCE)))

;;; Jornada de entrenamiento y los ejercicios asignados a cada tramo.
(defclass Sesion_Diaria
    (is-a USER)
    (slot dia_sesion (type INTEGER))
    (slot duracion_total (type INTEGER))
    (multislot incluye_calentamiento (type INSTANCE))
    (multislot incluye_ejercicio_principal (type INSTANCE))
    (multislot incluye_vuelta_calma (type INSTANCE))
    (multislot contiene_ejercicio_programado (type INSTANCE)))

;;; Plan semanal completo compuesto por sesiones diarias.
(defclass Programa_Ejercicio
    (is-a USER)
    (slot nivel_programa
        (type SYMBOL)
        (allowed-symbols inicial mejora mantenimiento))
    (slot dias_semana (type INTEGER))
    (multislot compuesto_por_sesion (type INSTANCE)))

;;; INSTANCIAS:

(definstances ontologia-instancias

    ;Objetivos:
    (obj-resistencia of Objetivo_Ejercicio (nombre_objetivo Resistencia))
    (obj-fuerza of Objetivo_Ejercicio (nombre_objetivo Fuerza))
    (obj-equilibrio of Objetivo_Ejercicio (nombre_objetivo Equilibrio))
    (obj-flexibilidad of Objetivo_Ejercicio (nombre_objetivo Flexibilidad))

    ;Condiciones de salud:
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

    ;; Ejercicios:
    ;; Las instrucciones, el material y las precauciones de cada movimiento
    ;; se consultan desde salida.clp para presentar los ejercicios programados
    (Caminar of Ejercicio_Resistencia_Aerobico
        (nombre_ejercicio Caminar)
        (nombre_visible "Caminar")
        (instrucciones_breves "Camine a un paso cómodo y constante, al ritmo que se le indica.")
        (precaucion_movilidad "Elija un camino llano, bien iluminado y sin obstáculos.")
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 15)
        (material_necesario "ninguno")
        (trabaja_objetivo [obj-resistencia])
        (indicado_para [cond-cardiovascular-hipertension] [cond-diabetes] [cond-obesidad-sobrepeso]))

    (Apoyo_Unipodal_Asistido of Ejercicio_Equilibrio
        (nombre_ejercicio Apoyo_Unipodal_Asistido)
        (nombre_visible "Equilibrio sobre un pie con apoyo")
        (instrucciones_breves "Sujétese a un apoyo firme con la espalda recta. Levante un pie unos centímetros, mantenga unos segundos, bájelo despacio y cambie de pierna.")
        (precaucion_movilidad "Mantenga una mano en un apoyo firme mientras tenga el pie levantado.")
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 3)
        (material_necesario "apoyo estable")
        (trabaja_objetivo [obj-equilibrio])
        (indicado_para [cond-historial-caidas]))

    (Bicicleta_Estatica of Ejercicio_Resistencia_Aerobico
        (nombre_ejercicio Bicicleta_Estatica)
        (nombre_visible "Bicicleta estática")
        (instrucciones_breves "Ajuste el sillín a la altura de su cadera y pedalee de forma continua y suave.")
        (zona_molestia rodilla)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 15)
        (material_necesario "bicicleta estática")
        (trabaja_objetivo [obj-resistencia])
        (indicado_para [cond-cardiovascular-hipertension] [cond-obesidad-sobrepeso]))

    (Caminar_Paso_Ligero of Ejercicio_Resistencia_Aerobico
        (nombre_ejercicio Caminar_Paso_Ligero)
        (nombre_visible "Caminar a paso ligero")
        (instrucciones_breves "Camine a un ritmo ágil mirando al frente.")
        (precaucion_movilidad "Busque un camino despejado y vaya más despacio al cambiar de dirección.")
        (intensidad moderada)
        (dificultad media)
        (duracion_recomendada 15)
        (material_necesario "ninguno")
        (trabaja_objetivo [obj-resistencia])
        (indicado_para [cond-cardiovascular-hipertension] [cond-obesidad-sobrepeso]))

    (Caminar_Talon_Punta of Ejercicio_Equilibrio
        (nombre_ejercicio Caminar_Talon_Punta)
        (nombre_visible "Caminar talón con punta")
        (instrucciones_breves "Sujétese a una barandilla y avance recto colocando un talón justo delante de la punta del otro pie.")
        (precaucion_movilidad "Agárrese a la barandilla antes de dar el primer paso.")
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 3)
        (material_necesario "barandilla o apoyo cercano")
        (trabaja_objetivo [obj-equilibrio])
        (indicado_para [cond-historial-caidas]))

    (Elevacion_Lateral_Pierna of Ejercicio_Equilibrio
        (nombre_ejercicio Elevacion_Lateral_Pierna)
        (nombre_visible "Elevación lateral de pierna")
        (instrucciones_breves "Sujétese a un apoyo firme y eleve una pierna hacia un lado sin inclinar el tronco. Bájela despacio.")
        (zona_molestia cadera)
        (precaucion_movilidad "Mantenga las dos manos en el apoyo al pasar el peso de una pierna a la otra.")
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 4)
        (material_necesario "silla o mesa estable")
        (trabaja_objetivo [obj-equilibrio]))

    (Elevacion_Talones of Ejercicio_Fortalecimiento
        (nombre_ejercicio Elevacion_Talones)
        (nombre_visible "Elevación de talones")
        (instrucciones_breves "Sujétese a un apoyo firme con los pies separados al ancho de las caderas, póngase de puntillas y baje los talones despacio.")
        (zona_molestia tobillo)
        (precaucion_movilidad "Sujétese con las dos manos. Antes de soltarse asegúrese de que los talones estén en el suelo.")
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 5)
        (material_necesario "silla o mesa estable")
        (trabaja_objetivo [obj-fuerza])
        (indicado_para [cond-historial-caidas]))

    (Estiramiento_Cuadriceps of Ejercicio_Flexibilidad
        (nombre_ejercicio Estiramiento_Cuadriceps)
        (nombre_visible "Estiramiento de cuádriceps")
        (instrucciones_breves "Sujétese a un apoyo firme y acerque un talón al glúteo hasta notar una tensión suave en el muslo, sin forzar la rodilla.")
        (zona_molestia rodilla)
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 3)
        (material_necesario "silla o apoyo estable")
        (trabaja_objetivo [obj-flexibilidad]))

    (Estiramiento_Gemelos of Ejercicio_Flexibilidad
        (nombre_ejercicio Estiramiento_Gemelos)
        (nombre_visible "Estiramiento de gemelos")
        (instrucciones_breves "Apoye las manos en la pared, lleve un pie hacia atrás y flexione la rodilla delantera manteniendo el otro talón en el suelo.")
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 3)
        (material_necesario "pared o apoyo estable")
        (trabaja_objetivo [obj-flexibilidad]))

    (Estiramiento_Isquiotibiales of Ejercicio_Flexibilidad
        (nombre_ejercicio Estiramiento_Isquiotibiales)
        (nombre_visible "Estiramiento de isquiotibiales")
        (instrucciones_breves "Siéntese en el borde de la silla, estire una pierna con el talón en el suelo e inclínese ligeramente hacia delante con la espalda recta.")
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 3)
        (material_necesario "silla estable")
        (trabaja_objetivo [obj-flexibilidad]))

    (Estiramiento_Tobillos of Ejercicio_Flexibilidad
        (nombre_ejercicio Estiramiento_Tobillos)
        (nombre_visible "Estiramiento de tobillos")
        (instrucciones_breves "Siéntese con la espalda apoyada, estire una pierna y lleve la punta del pie hacia usted.")
        (zona_molestia tobillo)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 3)
        (material_necesario "silla estable")
        (trabaja_objetivo [obj-flexibilidad]))

    (Estiramiento_Triceps of Ejercicio_Flexibilidad
        (nombre_ejercicio Estiramiento_Triceps)
        (nombre_visible "Estiramiento de tríceps")
        (instrucciones_breves "Sujete una toalla con ambas manos por detrás de la espalda y tire suavemente hacia arriba hasta notar un estiramiento leve en el brazo.")
        (zona_molestia hombro)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 3)
        (material_necesario "toalla")
        (trabaja_objetivo [obj-flexibilidad]))

    (Extension_Cadera of Ejercicio_Fortalecimiento
        (nombre_ejercicio Extension_Cadera)
        (nombre_visible "Extensión de cadera")
        (instrucciones_breves "Sujétese a un apoyo firme y lleve una pierna recta hacia atrás despacio, manteniendo el tronco recto.")
        (zona_molestia cadera)
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 5)
        (material_necesario "silla o mesa estable")
        (trabaja_objetivo [obj-fuerza])
        (indicado_para [cond-historial-caidas]))

    (Extension_Rodilla of Ejercicio_Fortalecimiento
        (nombre_ejercicio Extension_Rodilla)
        (nombre_visible "Extensión de rodilla")
        (instrucciones_breves "Siéntese con la espalda recta, estire una pierna hacia delante despacio y vuelva a apoyar el pie en el suelo.")
        (zona_molestia rodilla)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 5)
        (material_necesario "silla estable")
        (trabaja_objetivo [obj-fuerza])
        (indicado_para [cond-historial-caidas]))

    (Extension_Triceps of Ejercicio_Fortalecimiento
        (nombre_ejercicio Extension_Triceps)
        (nombre_visible "Extensión de tríceps")
        (instrucciones_breves "Incline un poco el tronco, pegue el codo al costado y extienda el brazo hacia atrás con una pesa ligera, sin mover el hombro.")
        (zona_molestia codo)
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 5)
        (material_necesario "pesas ligeras")
        (trabaja_objetivo [obj-fuerza]))

    (Flexion_Biceps of Ejercicio_Fortalecimiento
        (nombre_ejercicio Flexion_Biceps)
        (nombre_visible "Flexión de bíceps")
        (instrucciones_breves "Con los codos pegados al cuerpo y las palmas hacia delante, suba las pesas hacia los hombros y bájelas despacio sin balancearse.")
        (zona_molestia codo)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 5)
        (material_necesario "pesas ligeras")
        (trabaja_objetivo [obj-fuerza]))

    (Flexion_Hombros of Ejercicio_Fortalecimiento
        (nombre_ejercicio Flexion_Hombros)
        (nombre_visible "Flexión de hombros")
        (instrucciones_breves "Con los brazos a los lados, eleve las pesas ligeras hacia delante hasta la altura de los hombros y bájelas despacio.")
        (zona_molestia hombro)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 5)
        (material_necesario "pesas ligeras")
        (trabaja_objetivo [obj-fuerza]))

    (Flexion_Rodilla of Ejercicio_Fortalecimiento
        (nombre_ejercicio Flexion_Rodilla)
        (nombre_visible "Flexión de rodilla")
        (instrucciones_breves "Sujétese a un apoyo firme y doble una rodilla acercando el talón al glúteo, sin adelantar el muslo.")
        (zona_molestia rodilla)
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 5)
        (material_necesario "silla o mesa estable")
        (trabaja_objetivo [obj-fuerza])
        (indicado_para [cond-historial-caidas]))

    (Marcha_Suave of Ejercicio_Calentamiento
        (nombre_ejercicio Marcha_Suave)
        (nombre_visible "Marcha suave")
        (instrucciones_breves "Marche despacio en el sitio levantando las rodillas a una altura cómoda, alternandolas.")
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 5)
        (material_necesario "ninguno")
        (trabaja_objetivo [obj-resistencia])
        (indicado_para [cond-cardiovascular-hipertension] [cond-obesidad-sobrepeso]))

    (Movilidad_Hombros of Ejercicio_Calentamiento
        (nombre_ejercicio Movilidad_Hombros)
        (nombre_visible "Movilidad de hombros")
        (instrucciones_breves "Con los brazos relajados a los lados, haga círculos lentos con los hombros hacia atrás y luego hacia delante.")
        (zona_molestia hombro)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 4)
        (material_necesario "ninguno")
        (trabaja_objetivo [obj-flexibilidad]))

    (Movilidad_Tobillos of Ejercicio_Calentamiento
        (nombre_ejercicio Movilidad_Tobillos)
        (nombre_visible "Movilidad de tobillos")
        (instrucciones_breves "Siéntese, levante ligeramente un pie y haga círculos lentos con el tobillo en ambos sentidos antes de cambiar de pie.")
        (zona_molestia tobillo)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 4)
        (material_necesario "silla estable")
        (trabaja_objetivo [obj-flexibilidad]))

    (Natacion of Deporte
        (nombre_ejercicio Natacion)
        (nombre_visible "Natación")
        (instrucciones_breves "Nade a un ritmo suave y continuo en una piscina supervisada.")
        (precaucion_movilidad "Entre y salga de la piscina por un acceso con barandilla.")
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 20)
        (material_necesario "piscina supervisada")
        (trabaja_objetivo [obj-resistencia])
        (indicado_para [cond-cardiovascular-hipertension] [cond-obesidad-sobrepeso]))

    (Rotacion_Cuello of Ejercicio_Flexibilidad
        (nombre_ejercicio Rotacion_Cuello)
        (nombre_visible "Rotación de cuello")
        (instrucciones_breves "Con la espalda recta y los hombros relajados, gire lentamente la cabeza hacia un lado y luego hacia el otro, sin forzar.")
        (zona_molestia cuello)
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 3)
        (material_necesario "ninguno")
        (trabaja_objetivo [obj-flexibilidad]))

    (Sentarse_Levantarse of Ejercicio_Fortalecimiento
        (nombre_ejercicio Sentarse_Levantarse)
        (nombre_visible "Sentarse y levantarse")
        (instrucciones_breves "Siéntese con los pies al ancho de los hombros. Inclínese un poco hacia delante, póngase de pie y vuelva a sentarse despacio.")
        (zona_molestia rodilla)
        (precaucion_movilidad "Coloque la silla contra la pared para que no se mueva al sentarse.")
        (intensidad baja)
        (dificultad baja)
        (duracion_recomendada 5)
        (material_necesario "silla estable")
        (trabaja_objetivo [obj-fuerza])
        (indicado_para [cond-diabetes] [cond-historial-caidas]))

    (Sentarse_Levantarse_Sin_Manos of Ejercicio_Equilibrio
        (nombre_ejercicio Sentarse_Levantarse_Sin_Manos)
        (nombre_visible "Sentarse y levantarse sin manos")
        (instrucciones_breves "Cruce los brazos sobre el pecho, póngase de pie sin apoyarse y vuelva a sentarse de forma lenta y controlada.")
        (zona_molestia rodilla)
        (precaucion_movilidad "Si necesita las manos para levantarse con seguridad, deje este ejercicio para otro día.")
        (intensidad baja)
        (dificultad media)
        (duracion_recomendada 3)
        (material_necesario "silla estable")
        (trabaja_objetivo [obj-equilibrio])))

;;; COMPATIBILIDAD CON EL CUESTIONARIO:
;;; Devuelve un NOMBRE DE INSTANCIA CLIPS para el simbolo del perfil.
;;; Si la condicion no existe, devuelve FALSE.

(deffunction condicion-a-instancia (?condicion)
    (if (eq ?condicion Condicion_Diabetes) then
        (return [cond-diabetes]))
    (if (eq ?condicion Condicion_Obesidad_Sobrepeso) then
        (return [cond-obesidad-sobrepeso]))
    (if (eq ?condicion Condicion_Cardiovascular_Hipertension) then
        (return [cond-cardiovascular-hipertension]))
    (if (eq ?condicion Condicion_Respiratoria) then
        (return [cond-respiratoria]))
    (if (eq ?condicion Condicion_Osteoporosis) then
        (return [cond-osteoporosis]))
    (if (eq ?condicion Condicion_Musculoesqueletica) then
        (return [cond-musculoesqueletica]))
    (if (eq ?condicion Condicion_Historial_Caidas) then
        (return [cond-historial-caidas]))
    (if (eq ?condicion Condicion_Problemas_Movilidad) then
        (return [cond-problemas-movilidad]))
    FALSE)

;;; VERIFICACION MANUAL:
;;; Comprueba despues de (reset) que se hayan instanciado 25 ejercicios,
;;; 4 objetivos y 8 condiciones de salud.

(deffunction verificar-ontologia ()
    (bind ?n-ej (length$ (find-all-instances ((?x Ejercicio)) TRUE)))
    (bind ?n-obj (length$ (find-all-instances ((?x Objetivo_Ejercicio)) TRUE)))
    (bind ?n-cond (length$ (find-all-instances ((?x Condicion_Salud)) TRUE)))
    (printout t "[ONTOLOGIA] Ejercicios: " ?n-ej
                " | Objetivos: " ?n-obj
                " | Condiciones: " ?n-cond crlf)
    (if (or (neq ?n-ej 25) (neq ?n-obj 4) (neq ?n-cond 8)) then
        (printout t "[AVISO] Revisar las instancias cargadas." crlf))
    TRUE)
