========================================================================
SISTEMA BASADO EN EL CONOCIMIENTO (SBC)
Recomendador de rutinas de ejercicio para personas mayores de 65 años
Intel·ligència Artificial (FIB - UPC)
========================================================================

REQUISITOS
----------
- CLIPS 6.4.x (probado en CLIPS IDE versión 6.4.2).

PREPARACIÓN
-----------
1. Extraer todos los archivos del proyecto en una misma carpeta local.
2. Abrir CLIPS IDE.
3. Configurar el directorio de trabajo en la carpeta del proyecto:
   Menú: Environment -> Set Directory... -> seleccionar la carpeta.


1. EJECUCIÓN DEL SISTEMA INTERACTIVO
------------------------------------
Para ejecutar el cuestionario interactivo y generar una rutina personalizada:

1. En CLIPS IDE, abrir: Environment -> Load Batch...
2. Seleccionar el archivo: ejecutar.bat
3. Pulsar la tecla Intro (Enter) en la consola para ejecutar la instrucción (run).
4. Responder a las preguntas del cuestionario siguiendo el formato indicado en pantalla.

Nota para reiniciar una nueva consulta:
- (Opcional) Limpiar la consola: Environment -> Clear Scrollback.
- Repetir los pasos 1 a 3 cargando de nuevo ejecutar.bat.


2. EJECUCIÓN DE LOS JUEGOS DE PRUEBA (BATERÍA T1-T8)
----------------------------------------------------
Para ejecutar automáticamente los 8 casos de prueba y verificar todos los oráculos e invariantes:

1. En CLIPS IDE, abrir: Environment -> Load Batch...
2. Seleccionar el archivo: ejecutar_pruebas.bat
3. Pulsar la tecla Intro (Enter) si queda alguna instrucción pendiente en cola.
4. Esperar a que finalice la ejecución y aparezca la instrucción (dribble-off).
5. Consultar el resultado completo y el resumen de verificación en el archivo generado:
   salidas_pruebas.txt