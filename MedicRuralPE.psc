Proceso MedicRuralPE
    Definir opcion, n Como Entero
    Definir codigo, nombre, establecimiento, fecha Como Caracter
    Definir cantidad, minimo Como Entero
    Definir i Como Entero
    
    Dimension codigos[100]
    Dimension nombres[100]
    Dimension establecimientos[100]
    Dimension fechas[100]
    Dimension cantidades[100]
    Dimension minimos[100]
    
    n <- 0
    
    Repetir
        Escribir "================================"
        Escribir "       MEDICRURAL-PE"
        Escribir "================================"
        Escribir "1. Registrar medicamento"
        Escribir "2. Buscar medicamento por codigo"
        Escribir "3. Listar inventario ordenado"
        Escribir "4. Mostrar alertas"
        Escribir "5. Generar grafico de barras"
        Escribir "6. Generar reporte TXT"
        Escribir "7. Descargar archivo TXT"
        Escribir "8. Salir"
        Escribir "================================"
        Escribir "Selecciona una opcion:"
        Leer opcion
        
        Segun opcion Hacer
            1:
                RegistrarMedicamento(n, codigos, nombres, cantidades, minimos, establecimientos, fechas)
            2:
                BuscarMedicamento(n, codigos, nombres, cantidades, minimos, establecimientos, fechas)
            3:
                ListarInventario(n, codigos, nombres, cantidades, minimos, establecimientos)
            4:
                MostrarAlertas(n, nombres, cantidades, minimos)
            5:
                GenerarGrafico(n, nombres, cantidades)
            6:
                GenerarReporte(n, codigos, nombres, cantidades, minimos)
            7:
                Escribir "Inventario preparado para guardar o descargar."
            8:
                Escribir "Programa finalizado."
            De Otro Modo:
                Escribir "Opcion incorrecta. Elige del 1 al 8."
        FinSegun
        
    Hasta Que opcion = 8
FinProceso


SubProceso RegistrarMedicamento(n Por Referencia, codigos, nombres, cantidades, minimos, establecimientos, fechas)
    Definir codigo, nombre, establecimiento, fecha Como Caracter
    Definir cantidad, minimo Como Entero
    
    Si n < 100 Entonces
        Escribir "--- REGISTRAR MEDICAMENTO ---"
        
        Repetir
            Escribir "Nombre del medicamento o insumo:"
            Leer nombre
        Hasta Que nombre <> ""
        
        Repetir
            Escribir "Establecimiento de salud:"
            Leer establecimiento
        Hasta Que establecimiento <> ""
        
        Escribir "Cantidad disponible:"
        Leer cantidad
        
        Escribir "Cantidad minima necesaria:"
        Leer minimo
        
        Si cantidad < 0 O minimo < 0 Entonces
            Escribir "Las cantidades no pueden ser negativas."
        Sino
            n <- n + 1
            codigo <- ConvertirATexto(n)
            
            Mientras Longitud(codigo) < 4 Hacer
                codigo <- Concatenar("0", codigo)
            FinMientras
            
            codigos[n] <- Concatenar("MED", codigo)
            nombres[n] <- nombre
            cantidades[n] <- cantidad
            minimos[n] <- minimo
            establecimientos[n] <- establecimiento
            fechas[n] <- "Fecha de registro"
            
            Escribir "Medicamento registrado correctamente."
            Escribir "Codigo asignado: ", codigos[n]
            
            Si cantidad = 0 Entonces
                Escribir "ALERTA CRITICA: No hay unidades disponibles."
            Sino
                Si cantidad <= minimo Entonces
                    Escribir "ALERTA: Se necesita reponer este producto."
                Sino
                    Escribir "Stock suficiente segun el minimo registrado."
                FinSi
            FinSi
        FinSi
    Sino
        Escribir "No se pueden registrar mas de 100 productos."
    FinSi
FinSubProceso


SubProceso BuscarMedicamento(n, codigos, nombres, cantidades, minimos, establecimientos, fechas)
    Definir codigoBuscado Como Caracter
    Definir i Como Entero
    Definir encontrado Como Logico
    
    encontrado <- Falso
    
    Escribir "Ingresa el codigo del medicamento:"
    Leer codigoBuscado
    
    Para i <- 1 Hasta n Hacer
        Si Minusculas(codigos[i]) = Minusculas(codigoBuscado) Entonces
            encontrado <- Verdadero
            
            Escribir "--- MEDICAMENTO ENCONTRADO ---"
            Escribir "Codigo: ", codigos[i]
            Escribir "Nombre: ", nombres[i]
            Escribir "Cantidad: ", cantidades[i]
            Escribir "Cantidad minima: ", minimos[i]
            Escribir "Establecimiento: ", establecimientos[i]
            Escribir "Fecha: ", fechas[i]
            
            Si cantidades[i] = 0 Entonces
                Escribir "Estado: CRITICO"
            Sino
                Si cantidades[i] <= minimos[i] Entonces
                    Escribir "Estado: REPOSICION NECESARIA"
                Sino
                    Escribir "Estado: STOCK SUFICIENTE"
                FinSi
            FinSi
        FinSi
    FinPara
    
    Si encontrado = Falso Entonces
        Escribir "No se encontro el medicamento."
    FinSi
FinSubProceso


SubProceso ListarInventario(n, codigos, nombres, cantidades, minimos, establecimientos)
    Definir i, j Como Entero
    Definir auxCantidad, auxMinimo Como Entero
    Definir auxCodigo, auxNombre, auxEstablecimiento Como Caracter
    
    Si n = 0 Entonces
        Escribir "No hay medicamentos registrados."
    Sino
        // Ordenar alfabeticamente por nombre
        Para i <- 1 Hasta n-1 Hacer
            Para j <- 1 Hasta n-i Hacer
                Si Minusculas(nombres[j]) > Minusculas(nombres[j+1]) Entonces
                    auxNombre <- nombres[j]
                    nombres[j] <- nombres[j+1]
                    nombres[j+1] <- auxNombre
                    
                    auxCodigo <- codigos[j]
                    codigos[j] <- codigos[j+1]
                    codigos[j+1] <- auxCodigo
                    
                    auxCantidad <- cantidades[j]
                    cantidades[j] <- cantidades[j+1]
                    cantidades[j+1] <- auxCantidad
                    
                    auxMinimo <- minimos[j]
                    minimos[j] <- minimos[j+1]
                    minimos[j+1] <- auxMinimo
                    
                    auxEstablecimiento <- establecimientos[j]
                    establecimientos[j] <- establecimientos[j+1]
                    establecimientos[j+1] <- auxEstablecimiento
                FinSi
            FinPara
        FinPara
        
        Escribir "--- INVENTARIO ORDENADO POR NOMBRE ---"
        
        Para i <- 1 Hasta n Hacer
            Escribir "------------------------------"
            Escribir "Codigo: ", codigos[i]
            Escribir "Nombre: ", nombres[i]
            Escribir "Cantidad: ", cantidades[i]
            Escribir "Establecimiento: ", establecimientos[i]
            
            Si cantidades[i] = 0 Entonces
                Escribir "Estado: CRITICO"
            Sino
                Si cantidades[i] <= minimos[i] Entonces
                    Escribir "Estado: REPOSICION NECESARIA"
                Sino
                    Escribir "Estado: STOCK SUFICIENTE"
                FinSi
            FinSi
        FinPara
        
        Escribir "Total de productos: ", n
    FinSi
FinSubProceso


SubProceso MostrarAlertas(n, nombres, cantidades, minimos)
    Definir i Como Entero
    Definir hayAlertas Como Logico
    
    hayAlertas <- Falso
    
    Si n = 0 Entonces
        Escribir "No hay medicamentos registrados."
    Sino
        Escribir "--- ALERTAS DE DESABASTECIMIENTO ---"
        
        // Primera prioridad: sin existencias
        Para i <- 1 Hasta n Hacer
            Si cantidades[i] = 0 Entonces
                Escribir "CRITICO: ", nombres[i], " - Sin existencias"
                hayAlertas <- Verdadero
            FinSi
        FinPara
        
        // Segunda prioridad: necesita reposicion
        Para i <- 1 Hasta n Hacer
            Si cantidades[i] > 0 Y cantidades[i] <= minimos[i] Entonces
                Escribir "REPOSICION: ", nombres[i]
                Escribir "Cantidad: ", cantidades[i]
                hayAlertas <- Verdadero
            FinSi
        FinPara
        
        Si hayAlertas = Falso Entonces
            Escribir "No hay alertas segun los minimos registrados."
        FinSi
    FinSi
FinSubProceso


SubProceso GenerarGrafico(n, nombres, cantidades)
    Definir i Como Entero
    
    Si n = 0 Entonces
        Escribir "No hay datos para generar el grafico."
    Sino
        Escribir "--- DATOS PARA EL GRAFICO DE BARRAS ---"
        
        Para i <- 1 Hasta n Hacer
            Escribir nombres[i], ": ", cantidades[i], " unidades"
        FinPara
        
        Escribir "En Python se representa esta informacion mediante un grafico de barras."
    FinSi
FinSubProceso


SubProceso GenerarReporte(n, codigos, nombres, cantidades, minimos)
    Definir i, total Como Entero
    
    Si n = 0 Entonces
        Escribir "No hay medicamentos para generar el reporte."
    Sino
        total <- 0
        
        Escribir "===== REPORTE MEDICRURAL-PE ====="
        Escribir "INVENTARIO COMPLETO"
        
        Para i <- 1 Hasta n Hacer
            Escribir codigos[i], " - ", nombres[i], " - ", cantidades[i], " unidades"
            total <- total + cantidades[i]
        FinPara
        
        Escribir "ALERTAS POR PRIORIDAD"
        
        Para i <- 1 Hasta n Hacer
            Si cantidades[i] = 0 Entonces
                Escribir "CRITICO: ", nombres[i]
            FinSi
        FinPara
        
        Para i <- 1 Hasta n Hacer
            Si cantidades[i] > 0 Y cantidades[i] <= minimos[i] Entonces
                Escribir "REPOSICION: ", nombres[i]
            FinSi
        FinPara
        
        Escribir "Total de unidades: ", total
        Escribir "Reporte mostrado en pantalla."
        Escribir "En Python se guarda como reporte_medicrural.txt."
    FinSi
FinSubProceso

	
