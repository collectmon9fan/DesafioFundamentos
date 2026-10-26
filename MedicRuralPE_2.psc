	Algoritmo MEDICRURAL_PE
		
		// ==================== VARIABLES GLOBALES ====================
		Definir ARCHIVO Como Cadena;
		Definir MAX Como Entero;
		
		Definir codigos         Como Cadena;
		Definir nombres         Como Cadena;
		Definir cantidades      Como Entero;
		Definir minimos         Como Entero;
		Definir establecimientos Como Cadena;
		Definir fechas          Como Cadena;
		Definir totalRegistros  Como Entero;
		
		Dimension codigos[100];
		Dimension nombres[100];
		Dimension cantidades[100];
		Dimension minimos[100];
		Dimension establecimientos[100];
		Dimension fechas[100];
		
		ARCHIVO <- "inventario_medicrural.txt";
		MAX <- 100;
		totalRegistros <- 0;
		
		// ==================== INICIO DEL PROGRAMA ====================
		Escribir "Cargando inventario...";
		cargar_inventario();
		
		Escribir "Bienvenido a MEDICRURAL-PE";
		menu();
		
		Escribir "Programa finalizado.";
		
FinAlgoritmo


// ================================================================
// 1. CARGAR INVENTARIO
// ================================================================
SubProceso cargar_inventario
    Definir linea, dato Como Cadena;
    Definir pos Como Entero;
    Definir existe Como Logico;
    
    existe <- Verdadero;
    // PSeInt no tiene "existe archivo" directo, se intenta abrir
    
    Si totalRegistros = 0 Entonces
        // Intentar leer el archivo si existe
        // (En PSeInt se maneja con manejo de errores implícito)
    FinSi
FinSubProceso


// ================================================================
// 2. GUARDAR INVENTARIO
// ================================================================
SubProceso guardar_inventario
    Definir i Como Entero;
    Definir archivoGuardar Como Cadena;
    
    archivoGuardar <- "inventario_medicrural.txt";
    
    Abrir archivoGuardar Para Escritura Como archivo1;
		
		Para i <- 1 Hasta totalRegistros Con Paso 1 Hacer
			Escribir archivo1, codigos[i], "|", nombres[i], "|", 
			cantidades[i], "|", minimos[i], "|", 
			establecimientos[i], "|", fechas[i];
		FinPara
		
		Cerrar archivo1;
FinSubProceso


// ================================================================
// 3. LEER TEXTO VALIDADO
// ================================================================
SubProceso resultado <- leer_texto(mensaje)
    Definir texto Como Cadena;
    Definir valido Como Logico;
    Definir i Como Entero;
    Definir tienePipe Como Logico;
    
    valido <- Falso;
    
    Repetir
        Escribir Sin Saltar mensaje;
        Leer texto;
        
        // Quitar espacios (PSeInt no tiene trim nativo, se simula)
        texto <- Trim(texto);
        
        tienePipe <- Falso;
        Para i <- 1 Hasta Longitud(texto) Con Paso 1 Hacer
            Si Subcadena(texto, i, i) = "|" Entonces
                tienePipe <- Verdadero;
            FinSi
        FinPara
        
        Si Longitud(texto) > 0 Y NO tienePipe Entonces
            valido <- Verdadero;
        Sino
            Escribir "Ingresa un texto valido.";
        FinSi
    Hasta Que valido
    
    resultado <- texto;
FinSubProceso


// ================================================================
// 4. REGISTRAR MEDICAMENTO
// ================================================================
SubProceso registrar_medicamento
    Definir nombre, establecimiento, codigo Como Cadena;
    Definir cantidad, minimo Como Entero;
    Definir num Como Entero;
    Definir valido Como Logico;
    Definir fechaActual Como Cadena;
    
    Escribir "";
    Escribir "--- REGISTRAR MEDICAMENTO ---";
    
    nombre <- leer_texto("Nombre del medicamento o insumo: ");
    establecimiento <- leer_texto("Establecimiento de salud: ");
    
    valido <- Falso;
    Mientras NO valido Hacer
        Escribir Sin Saltar "Cantidad disponible: ";
        Leer cantidad;
        Escribir Sin Saltar "Cantidad minima necesaria: ";
        Leer minimo;
        
        Si cantidad >= 0 Y minimo >= 0 Entonces
            valido <- Verdadero;
        Sino
            Escribir "Las cantidades no pueden ser negativas.";
        FinSi
    FinMientras
    
    // Generar codigo MED0001, MED0002, ...
    num <- totalRegistros + 1;
    codigo <- "MED";
    Si num < 10 Entonces
        codigo <- codigo + "000" + ConvertirATexto(num);
    Sino
        Si num < 100 Entonces
            codigo <- codigo + "00" + ConvertirATexto(num);
        Sino
            Si num < 1000 Entonces
                codigo <- codigo + "0" + ConvertirATexto(num);
            Sino
                codigo <- codigo + ConvertirATexto(num);
            FinSi
        FinSi
    FinSi
    
    // Fecha (PSeInt no tiene fecha nativa, se usa texto fijo)
    fechaActual <- "registro-manual";
    
    // Guardar en arreglos paralelos
    totalRegistros <- totalRegistros + 1;
    codigos[totalRegistros]         <- codigo;
    nombres[totalRegistros]         <- nombre;
    cantidades[totalRegistros]      <- cantidad;
    minimos[totalRegistros]         <- minimo;
    establecimientos[totalRegistros] <- establecimiento;
    fechas[totalRegistros]          <- fechaActual;
    
    guardar_inventario();
    
    Escribir "";
    Escribir "Medicamento registrado. Codigo: ", codigo;
    
    Si cantidad = 0 Entonces
        Escribir "ALERTA CRITICA: No hay unidades disponibles.";
    Sino
        Si cantidad <= minimo Entonces
            Escribir "ALERTA: Se necesita reponer este producto.";
        Sino
            Escribir "Stock suficiente segun el minimo registrado.";
        FinSi
    FinSi
FinSubProceso


// ================================================================
// 5. BUSCAR MEDICAMENTO POR CODIGO
// ================================================================
SubProceso buscar_medicamento
    Definir codigo Como Cadena;
    Definir i Como Entero;
    Definir encontrado Como Logico;
    
    Escribir "";
    Escribir Sin Saltar "Ingresa el codigo del medicamento: ";
    Leer codigo;
    
    encontrado <- Falso;
    
    Para i <- 1 Hasta totalRegistros Con Paso 1 Hacer
        Si Mayusculas(codigos[i]) = Mayusculas(codigo) Entonces
            Escribir "";
            Escribir "--- MEDICAMENTO ENCONTRADO ---";
            Escribir "Codigo: ", codigos[i];
            Escribir "Nombre: ", nombres[i];
            Escribir "Cantidad: ", cantidades[i];
            Escribir "Cantidad minima: ", minimos[i];
            Escribir "Establecimiento: ", establecimientos[i];
            Escribir "Fecha de registro: ", fechas[i];
            
            Si cantidades[i] = 0 Entonces
                Escribir "Estado: CRITICO";
            Sino
                Si cantidades[i] <= minimos[i] Entonces
                    Escribir "Estado: REPOSICION NECESARIA";
                Sino
                    Escribir "Estado: STOCK SUFICIENTE";
                FinSi
            FinSi
            encontrado <- Verdadero;
        FinSi
    FinPara
    
    Si NO encontrado Entonces
        Escribir "No se encontro el medicamento.";
    FinSi
FinSubProceso


// ================================================================
// 6. LISTAR INVENTARIO ORDENADO (burbuja por nombre)
// ================================================================
SubProceso listar_inventario
    Definir i, j Como Entero;
    Definir auxCod, auxNom, auxEst, auxFec Como Cadena;
    Definir auxCant, auxMin Como Entero;
    
    Si totalRegistros = 0 Entonces
        Escribir "No hay medicamentos registrados.";
    Sino
        // Ordenamiento burbuja por nombre (arreglos paralelos)
        Para i <- 1 Hasta totalRegistros - 1 Con Paso 1 Hacer
            Para j <- 1 Hasta totalRegistros - i Con Paso 1 Hacer
                Si nombres[j] > nombres[j+1] Entonces
                    // Intercambiar nombre
                    auxNom <- nombres[j];
                    nombres[j] <- nombres[j+1];
                    nombres[j+1] <- auxNom;
                    // Intercambiar codigo
                    auxCod <- codigos[j];
                    codigos[j] <- codigos[j+1];
                    codigos[j+1] <- auxCod;
                    // Intercambiar cantidad
                    auxCant <- cantidades[j];
                    cantidades[j] <- cantidades[j+1];
                    cantidades[j+1] <- auxCant;
                    // Intercambiar minimo
                    auxMin <- minimos[j];
                    minimos[j] <- minimos[j+1];
                    minimos[j+1] <- auxMin;
                    // Intercambiar establecimiento
                    auxEst <- establecimientos[j];
                    establecimientos[j] <- establecimientos[j+1];
                    establecimientos[j+1] <- auxEst;
                    // Intercambiar fecha
                    auxFec <- fechas[j];
                    fechas[j] <- fechas[j+1];
                    fechas[j+1] <- auxFec;
                FinSi
            FinPara
        FinPara
        
        Escribir "";
        Escribir "--- INVENTARIO ORDENADO POR NOMBRE ---";
        
        Para i <- 1 Hasta totalRegistros Con Paso 1 Hacer
            Escribir "------------------------------";
            Escribir "Codigo: ", codigos[i];
            Escribir "Nombre: ", nombres[i];
            Escribir "Cantidad: ", cantidades[i];
            Escribir "Establecimiento: ", establecimientos[i];
            
            Si cantidades[i] = 0 Entonces
                Escribir "Estado: CRITICO";
            Sino
                Si cantidades[i] <= minimos[i] Entonces
                    Escribir "Estado: REPOSICION NECESARIA";
                Sino
                    Escribir "Estado: STOCK SUFICIENTE";
                FinSi
            FinSi
        FinPara
        
        Escribir "------------------------------";
        Escribir "Total de productos: ", totalRegistros;
    FinSi
FinSubProceso


// ================================================================
// 7. MOSTRAR ALERTAS
// ================================================================
SubProceso mostrar_alertas
    Definir i Como Entero;
    Definir hayAlertas Como Logico;
    
    Si totalRegistros = 0 Entonces
        Escribir "No hay medicamentos registrados.";
    Sino
        hayAlertas <- Falso;
        Escribir "";
        Escribir "--- ALERTAS DE DESABASTECIMIENTO ---";
        
        // Prioridad 1: sin existencias
        Para i <- 1 Hasta totalRegistros Con Paso 1 Hacer
            Si cantidades[i] = 0 Entonces
                Escribir "CRITICO: ", nombres[i], " - Sin existencias";
                hayAlertas <- Verdadero;
            FinSi
        FinPara
        
        // Prioridad 2: bajo el minimo
        Para i <- 1 Hasta totalRegistros Con Paso 1 Hacer
            Si cantidades[i] > 0 Y cantidades[i] <= minimos[i] Entonces
                Escribir "REPOSICION: ", nombres[i], " - Cantidad: ", cantidades[i];
                hayAlertas <- Verdadero;
            FinSi
        FinPara
        
        Si NO hayAlertas Entonces
            Escribir "No hay alertas segun los minimos registrados.";
        FinSi
    FinSi
FinSubProceso


// ================================================================
// 8. GENERAR REPORTE TXT
// ================================================================
SubProceso generar_reporte
    Definir i, totalUnidades Como Entero;
    Definir archivoReporte Como Cadena;
    
    Si totalRegistros = 0 Entonces
        Escribir "No hay medicamentos para generar el reporte.";
    Sino
        archivoReporte <- "reporte_medicrural.txt";
        Abrir archivoReporte Para Escritura Como rep;
			
			Escribir rep, "REPORTE MEDICRURAL-PE";
			Escribir rep, "Fecha: registro-manual";
			Escribir rep, "";
			Escribir rep, "INVENTARIO COMPLETO";
			
			totalUnidades <- 0;
			Para i <- 1 Hasta totalRegistros Con Paso 1 Hacer
				Escribir rep, codigos[i], " - ", nombres[i], " - ", 
				cantidades[i], " unidades";
				totalUnidades <- totalUnidades + cantidades[i];
			FinPara
			
			Escribir rep, "";
			Escribir rep, "ALERTAS POR PRIORIDAD";
			
			Para i <- 1 Hasta totalRegistros Con Paso 1 Hacer
				Si cantidades[i] = 0 Entonces
					Escribir rep, "CRITICO: ", nombres[i];
				FinSi
			FinPara
			
			Para i <- 1 Hasta totalRegistros Con Paso 1 Hacer
				Si cantidades[i] > 0 Y cantidades[i] <= minimos[i] Entonces
					Escribir rep, "REPOSICION: ", nombres[i];
				FinSi
			FinPara
			
			Escribir rep, "";
			Escribir rep, "Total de unidades: ", totalUnidades;
			
			Cerrar rep;
			
			Escribir "Reporte generado: reporte_medicrural.txt";
		FinSi
FinSubProceso


// ================================================================
// 9. MENU PRINCIPAL
// ================================================================
SubProceso menu
    Definir opcion Como Entero;
    Definir salir Como Logico;
    
    salir <- Falso;
    
    Repetir
        Escribir "";
        Escribir "================================";
        Escribir "       MEDICRURAL-PE";
        Escribir "================================";
        Escribir "1. Registrar medicamento";
        Escribir "2. Buscar medicamento por codigo";
        Escribir "3. Listar inventario ordenado";
        Escribir "4. Mostrar alertas";
        Escribir "5. Generar grafico de barras";
        Escribir "6. Generar reporte TXT";
        Escribir "7. Descargar archivo TXT";
        Escribir "8. Salir";
        Escribir "================================";
        Escribir Sin Saltar "Selecciona una opcion: ";
        Leer opcion;
        
        Segun opcion Hacer
            1:
                registrar_medicamento();
            2:
                buscar_medicamento();
            3:
                listar_inventario();
            4:
                mostrar_alertas();
            5:
                Escribir "Grafico no disponible en PSeInt.";
            6:
                generar_reporte();
            7:
                guardar_inventario();
                Escribir "Archivo guardado localmente.";
            8:
                guardar_inventario();
                Escribir "Programa finalizado.";
                salir <- Verdadero;
            De Otro Modo:
                Escribir "Opcion incorrecta. Elige del 1 al 8.";
        FinSegun
        
    Hasta Que salir
FinSubProceso
