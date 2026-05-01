Funcion check_reservas (vuelos)
	Definir opcion_check, contador, n como entero
	Definir origen, destino, fecha como cadena
	n <-1
	Escribir "===================================="
	Escribir "     		 Bienvenido			      "
	Escribir "===================================="
	Escribir "|Seleccione su opcion:			 |"
	Escribir "|1. Crear reserva 				 |"
	Escribir "|2. Asignar asiento y validaciones |"
	Escribir "|3. Cancelar Reserva 				 |"
	Escribir "|4. Check-in 						 |"
	Escribir "|5. salir 						 |"
	Escribir "===================================="
	leer opcion_check
	Segun opcion_check Hacer
		1:
			Escribir "Ingrese el origen"
			leer origen
			Escribir "Ingrese el destino"
			leer destino
			Escribir "Ingrese la fecha DD/MM/AAAA"
			leer fecha
			
			repetir
				si origen = vuelos[n, 2] Entonces
					//buscar vuelos
					
					
					contador <-1
				FinSi
				n <- n + 1
				Si n > 4 Entonces
					Escribir "no se encontro vuelo disponible"
					contador <-1
				FinSi
			Hasta Que contador = 1	
			
		2:
			
		3:
			
		4:
		De Otro Modo:
			
	FinSegun
	
FinFuncion

SubProceso InicializarAsientosVuelo(asientos Por Referencia, indiceVuelo, capacidad)
	Definir pos Como Entero
	Para pos <- 1 Hasta capacidad Hacer
		asientos[indiceVuelo, pos] <- "O"
	FinPara
FinSubProceso

SubProceso ProgramarVuelo(vuelos Por Referencia, contVuelos Por Referencia, asientos Por Referencia)
	Definir codigo, origen, destino, fecha, hora, tipoAvion, pausa Como Cadena
	Definir duracion, capacidad, i Como Entero
	Definir precioBase Como Real
	Definir duplicado, fechaValida, horaValida, hayError Como Logico
	Definir dd, mm, aaaa, hh, min Como Entero
	Definir parteDD, parteMM, parteAAAA, parteHH, parteMM2 Como Cadena
	
	hayError <- Falso
	
	Si contVuelos >= 10 Entonces
		Escribir "ERROR: Se ha alcanzado el limite de 10 vuelos registrados."
		Leer pausa
		hayError <- Verdadero
	FinSi
	
	Si NO hayError Entonces
		Escribir "====================================================="
		Escribir "         PROGRAMAR NUEVO VUELO"
		Escribir "====================================================="
		Escribir "Ingrese el codigo del vuelo (ej: AV101):"
		Leer codigo
		Escribir "Ingrese la fecha del vuelo (DD/MM/AAAA):"
		Leer fecha
		

		duplicado <- Falso
		Para i <- 1 Hasta contVuelos Hacer
			Si vuelos[i,1] = codigo Y vuelos[i,4] = fecha Entonces
				duplicado <- Verdadero
			FinSi
		FinPara
		
		Si duplicado Entonces
			Escribir "ERROR: Ya existe un vuelo con codigo " + codigo + " para la fecha " + fecha
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		
		
		Si Longitud(fecha) <> 10 Entonces
			Escribir "ERROR: Formato de fecha invalido. Use DD/MM/AAAA"
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		parteDD   <- SubCadena(fecha, 1, 2)
		parteMM   <- SubCadena(fecha, 4, 5)
		parteAAAA <- SubCadena(fecha, 7, 10)
		dd   <- ConvertirANumero(parteDD)
		mm   <- ConvertirANumero(parteMM)
		aaaa <- ConvertirANumero(parteAAAA)
		
		fechaValida <- Verdadero
		Si aaaa < 2025 Entonces
			fechaValida <- Falso
		FinSi
		Si mm < 1 O mm > 12 Entonces
			fechaValida <- Falso
		FinSi
		Si dd < 1 O dd > 31 Entonces
			fechaValida <- Falso
		FinSi
		
		Si NO fechaValida Entonces
			Escribir "ERROR: La fecha no es valida o es anterior a la fecha actual."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		
		
		Escribir "Ingrese la hora de salida (HH:MM en formato 24h):"
		Leer hora
		
		horaValida <- Verdadero
		Si Longitud(hora) <> 5 Entonces
			horaValida <- Falso
		FinSi
		
		Si horaValida Entonces 
			parteHH  <- SubCadena(hora, 1, 2)
			parteMM2 <- SubCadena(hora, 4, 5)
			hh  <- ConvertirANumero(parteHH)
			min <- ConvertirANumero(parteMM2)
			Si hh < 0 O hh > 23 Entonces
				horaValida <- Falso
			FinSi
			Si min < 0 O min > 59 Entonces
				horaValida <- Falso
			FinSi
		FinSi
		
		Si NO horaValida Entonces
			Escribir "ERROR: Hora invalida. Use formato HH:MM (ej: 08:30, 23:59)"
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Solicitar resto de datos ---
		Escribir "Ingrese el origen del vuelo:"
		Leer origen
		Escribir "Ingrese el destino del vuelo:"
		Leer destino
		Escribir "Ingrese la duracion del vuelo en horas (numero entero):"
		Leer duracion
		
		// --- Validar tipo de avion y asignar capacidad automaticamente ---
		Escribir "Ingrese el tipo de avion (Regional / Nacional / Internacional):"
		Leer tipoAvion
		
		capacidad <- 0
		Si tipoAvion = "Regional" Entonces
			capacidad <- 40
		FinSi
		Si tipoAvion = "Nacional" Entonces
			capacidad <- 90
		FinSi
		Si tipoAvion = "Internacional" Entonces
			capacidad <- 160
		FinSi
		
		Si capacidad = 0 Entonces
			Escribir "ERROR: Tipo invalido. Debe ser Regional, Nacional o Internacional."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		Escribir "Ingrese el precio base en dolares (ej: 150.00):"
		Leer precioBase
		
		// --- Guardar el vuelo en la matriz ---
		contVuelos <- contVuelos + 1
		vuelos[contVuelos, 1]  <- codigo
		vuelos[contVuelos, 2]  <- origen
		vuelos[contVuelos, 3]  <- destino
		vuelos[contVuelos, 4]  <- fecha
		vuelos[contVuelos, 5]  <- hora
		vuelos[contVuelos, 6]  <- ConvertirATexto(duracion)
		vuelos[contVuelos, 7]  <- tipoAvion
		vuelos[contVuelos, 8]  <- ConvertirATexto(capacidad)
		vuelos[contVuelos, 9]  <- "programado"
		vuelos[contVuelos, 10] <- ConvertirATexto(precioBase)
		
		// --- Inicializar matriz de asientos para este vuelo ---
		InicializarAsientosVuelo(asientos, contVuelos, capacidad)
		
		Escribir "====================================================="
		Escribir "VUELO REGISTRADO EXITOSAMENTE"
		Escribir "Codigo:  " + codigo
		Escribir "Ruta:    " + origen + " -> " + destino
		Escribir "Fecha:   " + fecha + "  Hora: " + hora
		Escribir "Avion:   " + tipoAvion + " (" + ConvertirATexto(capacidad) + " asientos)"
		Escribir "Precio:  $" + ConvertirATexto(precioBase)
		Escribir "Estado:  programado"
		Escribir "====================================================="
		Leer pausa
	FinSi
	
FinSubProceso


// ============================================================
// SUBPROCESO: CancelarVuelo
// Cancela un vuelo y procesa reembolsos automaticos
// ============================================================
SubProceso CancelarVuelo(vuelos Por Referencia, reservas Por Referencia, asientos Por Referencia, contVuelos, contReservas)
	Definir codigoBuscar, confirmacion, posAsiento, pausa Como Cadena
	Definir i, j, indVuelo, reservasActivas, fila, col, numCols Como Entero
	Definir totalReembolso, precioReserva Como Real
	Definir encontrado, hayError Como Logico
	
	hayError <- Falso
	
	Escribir "====================================================="
	Escribir "         CANCELAR VUELO"
	Escribir "====================================================="
	Escribir "Ingrese el codigo del vuelo a cancelar:"
	Leer codigoBuscar
	
	// --- Buscar el vuelo ---
	encontrado <- Falso
	indVuelo   <- 0
	Para i <- 1 Hasta contVuelos Hacer
		Si vuelos[i,1] = codigoBuscar Entonces
			encontrado <- Verdadero
			indVuelo   <- i
		FinSi
	FinPara
	
	Si NO encontrado Entonces
		Escribir "ERROR: No se encontro un vuelo con codigo " + codigoBuscar
		Leer pausa
		hayError <- Verdadero
	FinSi
	
	Si NO hayError Entonces
		Si vuelos[indVuelo, 9] = "completado" Entonces
			Escribir "ERROR: El vuelo esta completado y no puede cancelarse."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		Si vuelos[indVuelo, 9] = "cancelado" Entonces
			Escribir "ERROR: El vuelo ya esta cancelado."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Contar reservas activas ---
		reservasActivas <- 0
		Para j <- 1 Hasta contReservas Hacer
			Si reservas[j,3] = codigoBuscar Y reservas[j,7] <> "cancelada" Entonces
				reservasActivas <- reservasActivas + 1
			FinSi
		FinPara
		
		Escribir "====================================================="
		Escribir "INFORMACION DEL VUELO:"
		Escribir "Codigo:           " + vuelos[indVuelo, 1]
		Escribir "Ruta:             " + vuelos[indVuelo, 2] + " -> " + vuelos[indVuelo, 3]
		Escribir "Fecha:            " + vuelos[indVuelo, 4] + "  Hora: " + vuelos[indVuelo, 5]
		Escribir "Estado:           " + vuelos[indVuelo, 9]
		Escribir "Reservas activas: " + ConvertirATexto(reservasActivas)
		Escribir "====================================================="
		Escribir "Esta seguro que desea cancelar este vuelo? (S/N):"
		Leer confirmacion
		
		Si confirmacion <> "S" Y confirmacion <> "s" Entonces
			Escribir "Cancelacion abortada."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Cambiar estado del vuelo ---
		vuelos[indVuelo, 9] <- "cancelado"
		totalReembolso <- 0
		
		// --- Procesar todas las reservas asociadas ---
		Para j <- 1 Hasta contReservas Hacer
			Si reservas[j,3] = codigoBuscar Y reservas[j,7] <> "cancelada" Entonces
				
				precioReserva  <- ConvertirANumero(reservas[j,8])
				totalReembolso <- totalReembolso + precioReserva
				reservas[j,7]  <- "cancelada"
				
				// Liberar asiento si tenia uno asignado
				posAsiento <- reservas[j,5]
				Si posAsiento <> "" Y posAsiento <> "sin asignar" Entonces
					numCols <- 4
					Si vuelos[indVuelo, 7] = "Nacional" Entonces
						numCols <- 6
					FinSi
					Si vuelos[indVuelo, 7] = "Internacional" Entonces
						numCols <- 8
					FinSi
					
					// Obtener fila: todos los caracteres menos el ultimo
					fila <- ConvertirANumero(SubCadena(posAsiento, 1, Longitud(posAsiento)-1))
					
					// Obtener columna: convertir letra a numero
					col <- 0
					Si SubCadena(posAsiento, Longitud(posAsiento), Longitud(posAsiento)) = "A" Entonces
						col <- 1
					FinSi
					Si SubCadena(posAsiento, Longitud(posAsiento), Longitud(posAsiento)) = "B" Entonces
						col <- 2
					FinSi
					Si SubCadena(posAsiento, Longitud(posAsiento), Longitud(posAsiento)) = "C" Entonces
						col <- 3
					FinSi
					Si SubCadena(posAsiento, Longitud(posAsiento), Longitud(posAsiento)) = "D" Entonces
						col <- 4
					FinSi
					Si SubCadena(posAsiento, Longitud(posAsiento), Longitud(posAsiento)) = "E" Entonces
						col <- 5
					FinSi
					Si SubCadena(posAsiento, Longitud(posAsiento), Longitud(posAsiento)) = "F" Entonces
						col <- 6
					FinSi
					Si SubCadena(posAsiento, Longitud(posAsiento), Longitud(posAsiento)) = "G" Entonces
						col <- 7
					FinSi
					Si SubCadena(posAsiento, Longitud(posAsiento), Longitud(posAsiento)) = "H" Entonces
						col <- 8
					FinSi
					
					Si col > 0 Entonces
						asientos[indVuelo, (fila-1)*numCols + col] <- "O"
					FinSi
				FinSi
				
			FinSi
		FinPara
		
		Escribir "====================================================="
		Escribir "VUELO CANCELADO EXITOSAMENTE"
		Escribir "Pasajeros afectados: " + ConvertirATexto(reservasActivas)
		Escribir "Total a reembolsar:  $" + ConvertirATexto(totalReembolso)
		Escribir "Reembolso:           100%"
		Escribir "====================================================="
		Leer pausa
	FinSi
	
FinSubProceso


// ============================================================
// SUBPROCESO: ConsultarVuelos
// Muestra vuelos filtrados por origen, destino y/o fecha
// ============================================================
SubProceso ConsultarVuelos(vuelos, contVuelos)
	Definir filtroOrigen, filtroDestino, filtroFecha, pausa Como Cadena
	Definir i, encontrados Como Entero
	Definir coincide Como Logico
	
	Escribir "====================================================="
	Escribir "       CONSULTAR VUELOS DISPONIBLES"
	Escribir "====================================================="
	Escribir "Deje en blanco y presione Enter para omitir un filtro"
	Escribir "Origen:"
	Leer filtroOrigen
	Escribir "Destino:"
	Leer filtroDestino
	Escribir "Fecha (DD/MM/AAAA):"
	Leer filtroFecha
	
	encontrados <- 0
	Escribir "====================================================="
	Escribir "RESULTADOS:"
	Escribir "====================================================="
	
	Para i <- 1 Hasta contVuelos Hacer
		coincide <- Verdadero
		
		Si filtroOrigen <> "" Entonces
			Si vuelos[i,2] <> filtroOrigen Entonces
				coincide <- Falso
			FinSi
		FinSi
		
		Si filtroDestino <> "" Entonces
			Si vuelos[i,3] <> filtroDestino Entonces
				coincide <- Falso
			FinSi
		FinSi
		
		Si filtroFecha <> "" Entonces
			Si vuelos[i,4] <> filtroFecha Entonces
				coincide <- Falso
			FinSi
		FinSi
		
		Si coincide Entonces
			encontrados <- encontrados + 1
			Escribir "--- Vuelo #" + ConvertirATexto(encontrados) + " ---"
			Escribir "Codigo:   " + vuelos[i,1]
			Escribir "Ruta:     " + vuelos[i,2] + " -> " + vuelos[i,3]
			Escribir "Fecha:    " + vuelos[i,4] + "  Hora: " + vuelos[i,5]
			Escribir "Duracion: " + vuelos[i,6] + " horas"
			Escribir "Avion:    " + vuelos[i,7] + " (cap: " + vuelos[i,8] + ")"
			Escribir "Estado:   " + vuelos[i,9]
			Escribir "Precio:   $" + vuelos[i,10]
			Escribir "---------------------------------------------"
		FinSi
	FinPara
	
	Si encontrados = 0 Entonces
		Escribir "No se encontraron vuelos con los filtros indicados."
	FinSi
	
	Escribir "Total encontrados: " + ConvertirATexto(encontrados)
	Leer pausa
	
FinSubProceso


// ============================================================
// SUBPROCESO: CambiarEstadoVuelo
// Cambia el estado validando transiciones permitidas
// y acredita millas al completar un vuelo
// ============================================================
SubProceso CambiarEstadoVuelo(vuelos Por Referencia, pasajeros Por Referencia, reservas, contVuelos, contPasajeros, contReservas)
	Definir codigoBuscar, estadoActual, nuevoEstado, confirmacion, pausa Como Cadena
	Definir i, j, k, indVuelo, duracionVuelo, millasGanadas Como Entero
	Definir encontrado, transicionValida, hayError Como Logico
	
	hayError <- Falso
	
	Escribir "====================================================="
	Escribir "       CAMBIAR ESTADO DE VUELO"
	Escribir "====================================================="
	Escribir "Ingrese el codigo del vuelo:"
	Leer codigoBuscar
	
	// --- Buscar vuelo ---
	encontrado <- Falso
	indVuelo   <- 0
	Para i <- 1 Hasta contVuelos Hacer
		Si vuelos[i,1] = codigoBuscar Entonces
			encontrado <- Verdadero
			indVuelo   <- i
		FinSi
	FinPara
	
	Si NO encontrado Entonces
		Escribir "ERROR: No se encontro el vuelo " + codigoBuscar
		Leer pausa
		hayError <- Verdadero
	FinSi
	
	Si NO hayError Entonces
		estadoActual <- vuelos[indVuelo, 9]
		Escribir "Vuelo:         " + vuelos[indVuelo,1] + " (" + vuelos[indVuelo,2] + " -> " + vuelos[indVuelo,3] + ")"
		Escribir "Estado actual: " + estadoActual
		Escribir "---------------------------------------------"
		
		Si estadoActual = "completado" O estadoActual = "cancelado" Entonces
			Escribir "El vuelo esta en estado final. No se puede cambiar."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Mostrar opciones validas ---
		Escribir "Transiciones disponibles:"
		Si estadoActual = "programado" Entonces
			Escribir "  -> abordando"
			Escribir "  -> cancelado"
		FinSi
		Si estadoActual = "abordando" Entonces
			Escribir "  -> en vuelo"
			Escribir "  -> cancelado"
		FinSi
		Si estadoActual = "en vuelo" Entonces
			Escribir "  -> completado"
		FinSi
		
		Escribir "Ingrese el nuevo estado:"
		Leer nuevoEstado
		
		// --- Validar transicion ---
		transicionValida <- Falso
		Si estadoActual = "programado" Entonces
			Si nuevoEstado = "abordando" O nuevoEstado = "cancelado" Entonces
				transicionValida <- Verdadero
			FinSi
		FinSi
		Si estadoActual = "abordando" Entonces
			Si nuevoEstado = "en vuelo" O nuevoEstado = "cancelado" Entonces
				transicionValida <- Verdadero
			FinSi
		FinSi
		Si estadoActual = "en vuelo" Entonces
			Si nuevoEstado = "completado" Entonces
				transicionValida <- Verdadero
			FinSi
		FinSi
		
		Si NO transicionValida Entonces
			Escribir "ERROR: Transicion |" + estadoActual + " -> " + nuevoEstado + "| no permitida."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		Escribir "Confirma el cambio a: " + nuevoEstado + "? (S/N):" //con valores distintos de "S" o "s", se procede a la cancelacion
		Leer confirmacion
		
		Si confirmacion <> "S" Y confirmacion <> "s" Entonces
			Escribir "Cambio cancelado."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Aplicar el cambio ---
		vuelos[indVuelo, 9] <- nuevoEstado
		
		// --- Al completar: acreditar millas a pasajeros ---
		Si nuevoEstado = "completado" Entonces
			duracionVuelo <- ConvertirANumero(vuelos[indVuelo, 6])
			millasGanadas <- duracionVuelo * 10
			Escribir "Acreditando " + ConvertirATexto(millasGanadas) + " millas a cada pasajero..."
			
			Para j <- 1 Hasta contReservas Hacer
				Si reservas[j,3] = codigoBuscar Entonces
					Si reservas[j,7] = "confirmada" O reservas[j,7] = "check-in" O reservas[j,7] = "abordado" Entonces
						Para k <- 1 Hasta contPasajeros Hacer
							Si pasajeros[k,1] = reservas[j,2] Entonces
								pasajeros[k,7] <- ConvertirATexto(ConvertirANumero(pasajeros[k,7]) + millasGanadas)
								Escribir "  + " + ConvertirATexto(millasGanadas) + " -> " + pasajeros[k,2] + " (Total: " + pasajeros[k,7] + ")"
							FinSi
						FinPara
					FinSi
				FinSi
			FinPara
		FinSi
		
		Escribir "====================================================="
		Escribir "Estado actualizado: " + estadoActual + " -> " + nuevoEstado
		Escribir "====================================================="
		Leer pausa
	FinSi
	
FinSubProceso


// ============================================================
// SUBPROCESO: MenuVuelos
// Submenu del modulo de gestion de vuelos
// ============================================================
SubProceso MenuVuelos(vuelos Por Referencia, pasajeros Por Referencia, reservas Por Referencia, asientos Por Referencia, contVuelos Por Referencia, contPasajeros Por Referencia, contReservas)
	Definir opcion Como Entero
	Definir repetirMenu Como Logico
	
	repetirMenu <- Verdadero
	Mientras repetirMenu Hacer
		Escribir "+===================================================+"
		Escribir "|        MODULO 1: GESTION DE VUELOS               |"
		Escribir "+===================================================+"
		Escribir "| 1. Programar nuevo vuelo                         |"
		Escribir "| 2. Cancelar vuelo                                |"
		Escribir "| 3. Consultar vuelos disponibles                  |"
		Escribir "| 4. Cambiar estado de vuelo                       |"
		Escribir "| 0. Volver al menu principal                      |"
		Escribir "+===================================================+"
		Escribir "Seleccione una opcion:"
		Leer opcion
		
		Segun opcion Hacer
			1:
				ProgramarVuelo(vuelos, contVuelos, asientos)
			2:
				CancelarVuelo(vuelos, reservas, asientos, contVuelos, contReservas)
			3:
				ConsultarVuelos(vuelos, contVuelos)
			4:
				CambiarEstadoVuelo(vuelos, pasajeros, reservas, contVuelos, contPasajeros, contReservas)
			0:
				repetirMenu <- Falso
			De Otro Modo:
				Escribir "Opcion invalida. Intente de nuevo."
		FinSegun
	FinMientras
	
FinSubProceso

// ====================================================================================================================================================================================
// 																		MODULO 2: Gestion de Pasajeros
// ====================================================================================================================================================================================

// ============================================================
// SUBPROCESO: CalcularEdad
// Calcula la edad en anios a partir de una fecha DD/MM/AAAA
// Se usa en registro y en descuentos de reservas
// ============================================================
SubProceso edad <- CalcularEdad(fechaNac)
	Definir edad, dNac, mNac, aNac Como Entero
	
	// --- Separar dia, mes y anio de la fecha de nacimiento ---
	dNac <- ConvertirANumero(SubCadena(fechaNac, 1, 2))
	mNac <- ConvertirANumero(SubCadena(fechaNac, 4, 5))
	aNac <- ConvertirANumero(SubCadena(fechaNac, 7, 10))
	
	// --- Anio actual fijo (ajustar si cambia) ---
	// Edad base restando anios
	edad <- 2026 - aNac
	
	// --- Ajuste: si aun no ha cumplido en este anio, restar 1 ---
	// Mes actual = 4 (abril), dia actual = 21
	Si mNac > 4 Entonces
		edad <- edad - 1
	FinSi
	Si mNac = 4 Y dNac > 21 Entonces
		edad <- edad - 1
	FinSi
	
FinSubProceso


// ============================================================
// SUBPROCESO: GenerarIDPasajero
// Genera el siguiente ID secuencial tipo PSJ001, PSJ002...
// ============================================================
SubProceso id <- GenerarIDPasajero(contPasajeros)
	// --- El siguiente ID es contPasajeros + 1 ---
	Definir id Como Cadena
	Definir siguiente Como Entero
	siguiente <- contPasajeros + 1
	
	// --- Formatear con ceros a la izquierda segun el rango ---
	Si siguiente < 10 Entonces
		id <- "PSJ00" + ConvertirATexto(siguiente)
	FinSi
	Si siguiente >= 10 Y siguiente < 100 Entonces
		id <- "PSJ0" + ConvertirATexto(siguiente)
	FinSi
	Si siguiente >= 100 Entonces
		id <- "PSJ" + ConvertirATexto(siguiente)
	FinSi
	
FinSubProceso


// ============================================================
// SUBPROCESO: RegistrarPasajero
// Registra un nuevo pasajero con validaciones de formato
// Patron: variable hayError evita usar Retornar
// ============================================================
SubProceso RegistrarPasajero(pasajeros Por Referencia, contPasajeros Por Referencia)
	Definir nombre, pasaporte, fechaNac, nacionalidad, email, telefono, pausa Como Cadena
	Definir nuevoID Como Cadena
	Definir i, longitudDatos, edad Como Entero
	Definir hayError, soloLetras, soloNumeros, tieneArroba, tienePunto Como Logico
	Definir carActual Como Cadena
	
	hayError <- Falso
	
	// --- Verificar espacio disponible ---
	Si contPasajeros >= 200 Entonces
		Escribir "ERROR: Se ha alcanzado el limite de 200 pasajeros."
		Leer pausa
		hayError <- Verdadero
	FinSi
	
	Si NO hayError Entonces
		Escribir "====================================================="
		Escribir "         REGISTRAR NUEVO PASAJERO"
		Escribir "====================================================="
		
		// --- Validar Nombre: no vacio, solo letras y espacios ---
		Escribir "Ingrese el nombre completo:"
		Leer nombre
		
		soloLetras <- Verdadero
		Si Longitud(nombre) = 0 Entonces
			soloLetras <- Falso
		FinSi
		
		// Recorrer caracter a caracter para verificar que solo tenga letras y espacios
		Para i <- 1 Hasta Longitud(nombre) Hacer
			carActual <- SubCadena(nombre, i, i)
			Si carActual <> " " Y carActual <> "a" Y carActual <> "b" Y carActual <> "c" Y carActual <> "d" Y carActual <> "e" Y carActual <> "f" Y carActual <> "g" Y carActual <> "h" Y carActual <> "i" Y carActual <> "j" Y carActual <> "k" Y carActual <> "l" Y carActual <> "m" Y carActual <> "n" Y carActual <> "o" Y carActual <> "p" Y carActual <> "q" Y carActual <> "r" Y carActual <> "s" Y carActual <> "t" Y carActual <> "u" Y carActual <> "v" Y carActual <> "w" Y carActual <> "x" Y carActual <> "y" Y carActual <> "z" Y carActual <> "A" Y carActual <> "B" Y carActual <> "C" Y carActual <> "D" Y carActual <> "E" Y carActual <> "F" Y carActual <> "G" Y carActual <> "H" Y carActual <> "I" Y carActual <> "J" Y carActual <> "K" Y carActual <> "L" Y carActual <> "M" Y carActual <> "N" Y carActual <> "O" Y carActual <> "P" Y carActual <> "Q" Y carActual <> "R" Y carActual <> "S" Y carActual <> "T" Y carActual <> "U" Y carActual <> "V" Y carActual <> "W" Y carActual <> "X" Y carActual <> "Y" Y carActual <> "Z" Entonces
				soloLetras <- Falso
			FinSi
		FinPara
		
		Si NO soloLetras Entonces
			Escribir "ERROR: El nombre solo puede contener letras y espacios."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Validar Pasaporte/DPI: 8 a 13 caracteres numericos ---
		Escribir "Ingrese el Pasaporte o DPI (8-13 digitos numericos):"
		Leer pasaporte
		
		longitudDatos <- Longitud(pasaporte)
		soloNumeros <- Verdadero
		
		Si longitudDatos < 8 O longitudDatos > 13 Entonces
			soloNumeros <- Falso
		FinSi
		
		// Verificar que cada caracter sea un digito
		Si soloNumeros Entonces
			Para i <- 1 Hasta longitudDatos Hacer
				carActual <- SubCadena(pasaporte, i, i)
				Si carActual <> "0" Y carActual <> "1" Y carActual <> "2" Y carActual <> "3" Y carActual <> "4" Y carActual <> "5" Y carActual <> "6" Y carActual <> "7" Y carActual <> "8" Y carActual <> "9" Entonces
					soloNumeros <- Falso
				FinSi
			FinPara
		FinSi
		
		Si NO soloNumeros Entonces
			Escribir "ERROR: El pasaporte/DPI debe tener entre 8 y 13 digitos numericos."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Validar Email: debe contener @ y un punto despues del @ ---
		Escribir "Ingrese el email (ej: nombre@correo.com):"
		Leer email
		
		tieneArroba <- Falso
		tienePunto  <- Falso
		
		// Buscar @ y luego un punto despues de el
		Para i <- 1 Hasta Longitud(email) Hacer
			Si SubCadena(email, i, i) = "@" Entonces
				tieneArroba <- Verdadero
			FinSi
			// El punto debe aparecer despues del @
			Si tieneArroba Y SubCadena(email, i, i) = "." Entonces
				tienePunto <- Verdadero
			FinSi
		FinPara
		
		Si NO tieneArroba O NO tienePunto Entonces
			Escribir "ERROR: El email debe contener @ y al menos un punto despues (ej: x@x.com)."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Validar Fecha de Nacimiento: formato DD/MM/AAAA, no futura ---
		Escribir "Ingrese la fecha de nacimiento (DD/MM/AAAA):"
		Leer fechaNac
		
		Si Longitud(fechaNac) <> 10 Entonces
			Escribir "ERROR: Formato de fecha invalido. Use DD/MM/AAAA"
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// Verificar que los separadores esten en la posicion correcta
		Si SubCadena(fechaNac, 3, 3) <> "/" O SubCadena(fechaNac, 6, 6) <> "/" Entonces
			Escribir "ERROR: Formato de fecha invalido. Use DD/MM/AAAA"
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// Calcular edad para validar que no sea futura
		edad <- CalcularEdad(fechaNac)
		Si edad < 0 Entonces
			Escribir "ERROR: La fecha de nacimiento no puede ser mayor a la fecha actual."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Validar Telefono: 8 a 15 digitos numericos ---
		Escribir "Ingrese el telefono (8-15 digitos):"
		Leer telefono
		
		longitudDatos <- Longitud(telefono)
		soloNumeros <- Verdadero
		
		Si longitudDatos < 8 O longitudDatos > 15 Entonces
			soloNumeros <- Falso
		FinSi
		
		Si soloNumeros Entonces
			Para i <- 1 Hasta longitudDatos Hacer
				carActual <- SubCadena(telefono, i, i)
				Si carActual <> "0" Y carActual <> "1" Y carActual <> "2" Y carActual <> "3" Y carActual <> "4" Y carActual <> "5" Y carActual <> "6" Y carActual <> "7" Y carActual <> "8" Y carActual <> "9" Entonces
					soloNumeros <- Falso
				FinSi
			FinPara
		FinSi
		
		Si NO soloNumeros Entonces
			Escribir "ERROR: El telefono debe tener entre 8 y 15 digitos numericos."
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	
	Si NO hayError Entonces
		// --- Solicitar nacionalidad ---
		Escribir "Ingrese la nacionalidad:"
		Leer nacionalidad
		
		// --- Generar ID automatico secuencial ---
		nuevoID <- GenerarIDPasajero(contPasajeros)
		
		// --- Calcular edad final para asignar categoria ---
		edad <- CalcularEdad(fechaNac)
		
		// --- Guardar en la matriz ---
		contPasajeros <- contPasajeros + 1
		pasajeros[contPasajeros, 1] <- nuevoID
		pasajeros[contPasajeros, 2] <- nombre
		pasajeros[contPasajeros, 3] <- pasaporte
		pasajeros[contPasajeros, 4] <- fechaNac
		pasajeros[contPasajeros, 5] <- nacionalidad
		pasajeros[contPasajeros, 6] <- "nuevo"    // Categoria inicial siempre es nuevo
		pasajeros[contPasajeros, 7] <- "0"         // Millas iniciales en cero
		pasajeros[contPasajeros, 8] <- email
		pasajeros[contPasajeros, 9] <- telefono
		
		Escribir "====================================================="
		Escribir "PASAJERO REGISTRADO EXITOSAMENTE"
		Escribir "ID generado:  " + nuevoID
		Escribir "Nombre:       " + nombre
		Escribir "Pasaporte:    " + pasaporte
		Escribir "Fecha nac.:   " + fechaNac + "  (Edad: " + ConvertirATexto(edad) + " anios)"
		Escribir "Nacionalidad: " + nacionalidad
		Escribir "Email:        " + email
		Escribir "Telefono:     " + telefono
		Escribir "Categoria:    nuevo"
		Escribir "Millas:       0"
		Escribir "====================================================="
		Leer pausa
	FinSi
	
FinSubProceso


// ============================================================
// SUBPROCESO: MostrarInfoPasajero
// Muestra todos los datos de un pasajero encontrado,
// sus reservas activas y su ultimo vuelo realizado
// ============================================================
SubProceso MostrarInfoPasajero(pasajeros, reservas, vuelos, indP, contReservas)
	Definir j, reservasActivas Como Entero
	Definir ultimoVuelo Como Cadena
	Definir edad Como Entero
	
	edad <- CalcularEdad(pasajeros[indP, 4])
	
	Escribir "====================================================="
	Escribir "DATOS DEL PASAJERO"
	Escribir "====================================================="
	Escribir "ID:           " + pasajeros[indP, 1]
	Escribir "Nombre:       " + pasajeros[indP, 2]
	Escribir "Pasaporte:    " + pasajeros[indP, 3]
	Escribir "Fecha nac.:   " + pasajeros[indP, 4] + "  (Edad: " + ConvertirATexto(edad) + " anios)"
	Escribir "Nacionalidad: " + pasajeros[indP, 5]
	Escribir "Categoria:    " + pasajeros[indP, 6]
	Escribir "Millas:       " + pasajeros[indP, 7]
	Escribir "Email:        " + pasajeros[indP, 8]
	Escribir "Telefono:     " + pasajeros[indP, 9]
	Escribir "---------------------------------------------"
	
	// --- Contar reservas activas y encontrar ultimo vuelo ---
	reservasActivas <- 0
	ultimoVuelo     <- "Ninguno"
	
	Para j <- 1 Hasta contReservas Hacer
		Si reservas[j, 2] = pasajeros[indP, 1] Entonces
			// Contar si la reserva no esta cancelada
			Si reservas[j, 7] <> "cancelada" Entonces
				reservasActivas <- reservasActivas + 1
			FinSi
			// Registrar como ultimo vuelo si ya fue completado (check-in o abordado)
			Si reservas[j, 7] = "check-in" O reservas[j, 7] = "abordado" Entonces
				ultimoVuelo <- reservas[j, 3]
			FinSi
		FinSi
	FinPara
	
	Escribir "Reservas activas:    " + ConvertirATexto(reservasActivas)
	Escribir "Ultimo vuelo:        " + ultimoVuelo
	Escribir "====================================================="
	
FinSubProceso


// ============================================================
// SUBPROCESO: BuscarPasajero
// Busca pasajeros por ID exacto, Pasaporte exacto o Nombre parcial
// Si hay multiples coincidencias por nombre, muestra lista numerada
// ============================================================
SubProceso BuscarPasajero(pasajeros, reservas, vuelos, contPasajeros, contReservas)
	Definir criterioBusqueda, valorBusqueda, pausa Como Cadena
	Definir i, opcion, encontrados, indiceElegido Como Entero
	Definir coincidencias Como Entero  // Para contar coincidencias por nombre
	// Arreglo temporal para guardar los indices de coincidencias por nombre
	Definir listaIndices Como Entero
	Dimensionar listaIndices(200)
	
	Escribir "====================================================="
	Escribir "         BUSCAR PASAJERO"
	Escribir "====================================================="
	Escribir "Buscar por:"
	Escribir "  1. ID de pasajero (exacto)"
	Escribir "  2. Pasaporte / DPI (exacto)"
	Escribir "  3. Nombre (parcial)"
	Escribir "Seleccione una opcion:"
	Leer opcion
	
	// --- Busqueda por ID exacto ---
	Si opcion = 1 Entonces
		Escribir "Ingrese el ID del pasajero (ej: PSJ001):"
		Leer valorBusqueda
		
		encontrados <- 0
		Para i <- 1 Hasta contPasajeros Hacer
			Si pasajeros[i, 1] = valorBusqueda Entonces
				encontrados <- encontrados + 1
				MostrarInfoPasajero(pasajeros, reservas, vuelos, i, contReservas)
			FinSi
		FinPara
		
		Si encontrados = 0 Entonces
			Escribir "No se encontro ningun pasajero con ID: " + valorBusqueda
		FinSi
	FinSi
	
	// --- Busqueda por Pasaporte exacto ---
	Si opcion = 2 Entonces
		Escribir "Ingrese el Pasaporte o DPI:"
		Leer valorBusqueda
		
		encontrados <- 0
		Para i <- 1 Hasta contPasajeros Hacer
			Si pasajeros[i, 3] = valorBusqueda Entonces
				encontrados <- encontrados + 1
				MostrarInfoPasajero(pasajeros, reservas, vuelos, i, contReservas)
			FinSi
		FinPara
		
		Si encontrados = 0 Entonces
			Escribir "No se encontro ningun pasajero con pasaporte: " + valorBusqueda
		FinSi
	FinSi
	
	// --- Busqueda por Nombre parcial ---
	Si opcion = 3 Entonces
		Escribir "Ingrese parte del nombre a buscar:"
		Leer valorBusqueda
		
		// Primera pasada: contar cuantos coinciden y guardar sus indices
		coincidencias <- 0
		Para i <- 1 Hasta contPasajeros Hacer
			// Busqueda parcial: verificar si valorBusqueda aparece dentro del nombre
			// Se busca caracter a caracter comparando subcadenas del mismo largo
			Si Longitud(valorBusqueda) <= Longitud(pasajeros[i, 2]) Entonces
				Definir pos Como Entero
				Para pos <- 1 Hasta Longitud(pasajeros[i, 2]) - Longitud(valorBusqueda) + 1 Hacer
					Si SubCadena(pasajeros[i, 2], pos, pos + Longitud(valorBusqueda) - 1) = valorBusqueda Entonces
						coincidencias <- coincidencias + 1
						listaIndices[coincidencias] <- i
					FinSi
				FinPara
			FinSi
		FinPara
		
		Si coincidencias = 0 Entonces
			Escribir "No se encontro ningun pasajero con nombre que contenga: " + valorBusqueda
		FinSi
		
		// Si solo hay uno, mostrarlo directamente
		Si coincidencias = 1 Entonces
			MostrarInfoPasajero(pasajeros, reservas, vuelos, listaIndices[1], contReservas)
		FinSi
		
		// Si hay varios, mostrar lista numerada para que el usuario elija
		Si coincidencias > 1 Entonces
			Escribir "Se encontraron " + ConvertirATexto(coincidencias) + " coincidencias:"
			Escribir "---------------------------------------------"
			Para i <- 1 Hasta coincidencias Hacer
				Escribir ConvertirATexto(i) + ". " + pasajeros[listaIndices[i], 1] + " - " + pasajeros[listaIndices[i], 2]
			FinPara
			Escribir "---------------------------------------------"
			Escribir "Ingrese el numero del pasajero a ver (0 para cancelar):"
			Leer indiceElegido
			
			Si indiceElegido >= 1 Y indiceElegido <= coincidencias Entonces
				MostrarInfoPasajero(pasajeros, reservas, vuelos, listaIndices[indiceElegido], contReservas)
			FinSi
		FinSi
	FinSi
	
	// --- Opcion invalida ---
	Si opcion <> 1 Y opcion <> 2 Y opcion <> 3 Entonces
		Escribir "Opcion invalida."
	FinSi
	
	Escribir "Presione Enter para continuar..."
	Leer pausa
	
FinSubProceso


// ============================================================
// SUBPROCESO: MenuPasajeros
// Submenu del modulo de gestion de pasajeros
// ============================================================
SubProceso MenuPasajeros(pasajeros Por Referencia, reservas, vuelos, contPasajeros Por Referencia, contReservas)
	Definir opcion Como Entero
	Definir repetirMenu Como Logico
	
	repetirMenu <- Verdadero
	Mientras repetirMenu Hacer
		Escribir "+===================================================+"
		Escribir "|       MODULO 2: GESTION DE PASAJEROS             |"
		Escribir "+===================================================+"
		Escribir "| 1. Registrar nuevo pasajero                      |"
		Escribir "| 2. Buscar pasajero                               |"
		Escribir "| 0. Volver al menu principal                      |"
		Escribir "+===================================================+"
		Escribir "Seleccione una opcion:"
		Leer opcion
		
		Segun opcion Hacer
			1:
				RegistrarPasajero(pasajeros, contPasajeros)
			2:
				BuscarPasajero(pasajeros, reservas, vuelos, contPasajeros, contReservas)
			0:
				repetirMenu <- Falso
			De Otro Modo:
				Escribir "Opcion invalida. Intente de nuevo."
		FinSegun
	FinMientras
	
FinSubProceso



// ====================================================================================================================================================================================
//                  																	ALGORITMO PRINCIPAL
// ====================================================================================================================================================================================
Algoritmo Proyecto2_Aerolinea
	
	// ----------------------------------------------------------
	// DECLARACION DE VARIABLES Y MATRICES
	// ----------------------------------------------------------
	Definir opcion Como Entero
	Definir repetirMenu Como Logico
	Definir contVuelos, contPasajeros, contReservas Como Entero
	
	Definir vuelos    Como Cadena
	Definir pasajeros Como Cadena
	Definir reservas  Como Cadena
	Definir asientos  Como Cadena
	
	Dimensionar vuelos(10, 10)
	Dimensionar pasajeros(200, 9)
	Dimensionar reservas(50, 11)
	Dimensionar asientos(10, 200)
	
	// ------------------------------------------------------------
	// INDICES DE CAMPOS - ASIENTOS[indiceVuelo, posicion]
	// Cada posicion almacena: "O"=disponible "X"=ocupado "V"=bloqueado
	
	// PSeint no deja crear estructuras dinamicamente que puedan persistir, cada fila representara un vuelo y cada columna quedara con un valor grande para representar el maximos de asientos
	// Unicamente se usaran el numero de columnas indicado, cuando trabejen las asignaciones tenerlo encuenta para no pasarse del limite.
	
	// Posicion = (fila-1)*numColumnas + columna (1=A, 2=B, ...)
	// Regional:       10 filas x 4 col  = 40 celdas  (posiciones 1-40)
	// Nacional:       15 filas x 6 col  = 90 celdas  (posiciones 1-90)
	// Internacional:  20 filas x 8 col  = 160 celdas (posiciones 1-160)
	// ------------------------------------------------------------
	
	
	contVuelos    <- 0
	contPasajeros <- 0
	contReservas  <- 0
	
	// ----------------------------------------------------------
	// CARGA INICIAL DE DATOS DE PRUEBA
	// 4 vuelos, 10 pasajeros, 10 reservas
	// ----------------------------------------------------------
	
	// LA INDICACION DE LOS TIPOS DE DATOS ES PARA EL MANEJO DE LOS MISMOS, ACA EN PSEINT NO SE PUDEN MEZCLAR LOS DATOS EN LAS MATRICES
	// PARA NO HACER MUCHAS MATRICES TRABAJEN LOS DATOS DENTRO DE LAS MATRICES COMO CADENAS Y FUERA APLICANDO LA CONVERSION ADECUADA
	
	// ------------------------------------------------------------
	// INDICES DE CAMPOS - VUELOS[i, campo]
	// 1=Codigo 2=Origen 3=Destino 4=Fecha 5=HoraSalida 6=Duracion 7=TipoAvion 8=Capacidad 9=Estado 10=PrecioBase
	// ------------------------------------------------------------
	
	// === VUELO 1: Regional ===
	contVuelos <- contVuelos + 1
	vuelos[1,1]  <- "AV101"          //CODIGO
	vuelos[1,2]  <- "Guatemala"		//ORIGEN
	vuelos[1,3]  <- "Flores"			//DESTINO
	vuelos[1,4]  <- "25/04/2026"		//FECHA
	vuelos[1,5]  <- "07:00"			//HORA SALIDA
	vuelos[1,6]  <- "1"				//DURACION EN HORAS
	vuelos[1,7]  <- "Regional"		//TIPO DE AVION
	vuelos[1,8]  <- "40"				//CAPACIDAD TOTAL
	vuelos[1,9]  <- "programado"		//ESTADO
	vuelos[1,10] <- "75.00"			//PRECIO BASE
	InicializarAsientosVuelo(asientos, 1, 40)
	
	// === VUELO 2: Nacional ===
	contVuelos <- contVuelos + 1
	vuelos[2,1]  <- "AV205"
	vuelos[2,2]  <- "Guatemala"
	vuelos[2,3]  <- "Cancun"
	vuelos[2,4]  <- "26/04/2026"
	vuelos[2,5]  <- "10:30"
	vuelos[2,6]  <- "2"
	vuelos[2,7]  <- "Nacional"
	vuelos[2,8]  <- "90"
	vuelos[2,9]  <- "programado"
	vuelos[2,10] <- "180.00"
	InicializarAsientosVuelo(asientos, 2, 90)
	
	// === VUELO 3: Internacional ===
	contVuelos <- contVuelos + 1
	vuelos[3,1]  <- "AV310"
	vuelos[3,2]  <- "Guatemala"
	vuelos[3,3]  <- "Miami"
	vuelos[3,4]  <- "28/04/2026"
	vuelos[3,5]  <- "14:45"
	vuelos[3,6]  <- "3"
	vuelos[3,7]  <- "Internacional"
	vuelos[3,8]  <- "160"
	vuelos[3,9]  <- "programado"
	vuelos[3,10] <- "350.00"
	InicializarAsientosVuelo(asientos, 3, 160)
	
	// === VUELO 4: Nacional en estado abordando ===
	contVuelos <- contVuelos + 1
	vuelos[4,1]  <- "AV402"
	vuelos[4,2]  <- "Guatemala"
	vuelos[4,3]  <- "San Salvador"
	vuelos[4,4]  <- "18/04/2026"
	vuelos[4,5]  <- "16:00"
	vuelos[4,6]  <- "1"
	vuelos[4,7]  <- "Nacional"
	vuelos[4,8]  <- "90"
	vuelos[4,9]  <- "abordando"
	vuelos[4,10] <- "120.00"
	InicializarAsientosVuelo(asientos, 4, 90)
	
	// ----------------------------------------------------------
	// PASAJEROS DE PRUEBA
	// 1=ID 2=Nombre 3=Pasaporte 4=FechaNacimiento 5=Nacionalidad 6=Categoria 7=Millas 8=Email 9=Telefono
	// ----------------------------------------------------------
	
	contPasajeros <- contPasajeros + 1
	pasajeros[1,1] <- "PSJ001"			//ID 
	pasajeros[1,2] <- "Carlos Lopez"		//Nombre
	pasajeros[1,3] <- "12345678"			//Pasaporte
	pasajeros[1,4] <- "15/03/1990"		//FechaNacimiento
	pasajeros[1,5] <- "Guatemala"		//Nacionalidad
	pasajeros[1,6] <- "regular"			//Categoria
	pasajeros[1,7] <- "500"				//Millas
	pasajeros[1,8] <- "carlos@gmail.com"	//Email
	pasajeros[1,9] <- "50112233"			//Telefono
	
	contPasajeros <- contPasajeros + 1
	pasajeros[2,1] <- "PSJ002"
	pasajeros[2,2] <- "Maria Garcia"
	pasajeros[2,3] <- "87654321"
	pasajeros[2,4] <- "22/07/1985"
	pasajeros[2,5] <- "Mexico"
	pasajeros[2,6] <- "frecuente"
	pasajeros[2,7] <- "1500"
	pasajeros[2,8] <- "maria@hotmail.com"
	pasajeros[2,9] <- "55998877"
	
	// Adulto mayor (nacio 1955 = 71 a?os)
	contPasajeros <- contPasajeros + 1
	pasajeros[3,1] <- "PSJ003"
	pasajeros[3,2] <- "Roberto Mendez"
	pasajeros[3,3] <- "11223344"
	pasajeros[3,4] <- "10/01/1955"
	pasajeros[3,5] <- "Guatemala"
	pasajeros[3,6] <- "regular"
	pasajeros[3,7] <- "200"
	pasajeros[3,8] <- "roberto@gmail.com"
	pasajeros[3,9] <- "22334455"
	
	// Menor de edad (nacio 2016 = 9 a?os)
	contPasajeros <- contPasajeros + 1
	pasajeros[4,1] <- "PSJ004"
	pasajeros[4,2] <- "Sofia Lopez"
	pasajeros[4,3] <- "99887766"
	pasajeros[4,4] <- "05/06/2016"
	pasajeros[4,5] <- "Guatemala"
	pasajeros[4,6] <- "nuevo"
	pasajeros[4,7] <- "0"
	pasajeros[4,8] <- "sofia@gmail.com"
	pasajeros[4,9] <- "11223344"
	
	contPasajeros <- contPasajeros + 1
	pasajeros[5,1] <- "PSJ005"
	pasajeros[5,2] <- "Ana Martinez"
	pasajeros[5,3] <- "44556677"
	pasajeros[5,4] <- "18/09/1992"
	pasajeros[5,5] <- "Honduras"
	pasajeros[5,6] <- "nuevo"
	pasajeros[5,7] <- "0"
	pasajeros[5,8] <- "ana@yahoo.com"
	pasajeros[5,9] <- "33445566"
	
	contPasajeros <- contPasajeros + 1
	pasajeros[6,1] <- "PSJ006"
	pasajeros[6,2] <- "Luis Perez"
	pasajeros[6,3] <- "55667788"
	pasajeros[6,4] <- "30/11/1978"
	pasajeros[6,5] <- "El Salvador"
	pasajeros[6,6] <- "regular"
	pasajeros[6,7] <- "800"
	pasajeros[6,8] <- "luis@gmail.com"
	pasajeros[6,9] <- "66778899"
	
	contPasajeros <- contPasajeros + 1
	pasajeros[7,1] <- "PSJ007"
	pasajeros[7,2] <- "Elena Ruiz"
	pasajeros[7,3] <- "66778899"
	pasajeros[7,4] <- "14/02/2000"
	pasajeros[7,5] <- "Guatemala"
	pasajeros[7,6] <- "nuevo"
	pasajeros[7,7] <- "0"
	pasajeros[7,8] <- "elena@gmail.com"
	pasajeros[7,9] <- "77889900"
	
	// Frecuente
	contPasajeros <- contPasajeros + 1
	pasajeros[8,1] <- "PSJ008"
	pasajeros[8,2] <- "Jorge Castro"
	pasajeros[8,3] <- "77889900"
	pasajeros[8,4] <- "25/08/1967"
	pasajeros[8,5] <- "Costa Rica"
	pasajeros[8,6] <- "frecuente"
	pasajeros[8,7] <- "2200"
	pasajeros[8,8] <- "jorge@correo.com"
	pasajeros[8,9] <- "88990011"
	
	contPasajeros <- contPasajeros + 1
	pasajeros[9,1] <- "PSJ009"
	pasajeros[9,2] <- "Valeria Soto"
	pasajeros[9,3] <- "88990011"
	pasajeros[9,4] <- "03/04/1995"
	pasajeros[9,5] <- "Guatemala"
	pasajeros[9,6] <- "nuevo"
	pasajeros[9,7] <- "0"
	pasajeros[9,8] <- "valeria@gmail.com"
	pasajeros[9,9] <- "99001122"
	
	// Adulto mayor frecuente (nacio 1950 = 75 a?os)
	contPasajeros <- contPasajeros + 1
	pasajeros[10,1] <- "PSJ010"
	pasajeros[10,2] <- "Miguel Fuentes"
	pasajeros[10,3] <- "33445566"
	pasajeros[10,4] <- "07/12/1950"
	pasajeros[10,5] <- "Mexico"
	pasajeros[10,6] <- "frecuente"
	pasajeros[10,7] <- "3100"
	pasajeros[10,8] <- "miguel@outlook.com"
	pasajeros[10,9] <- "00112233"
	
	// ----------------------------------------------------------
	// RESERVAS DE PRUEBA
	// 1=Codigo 2=IDPasajero 3=CodigoVuelo 4=Clase 5=NumAsiento 6=FechaReserva 7=Estado 8=PrecioPagado 9=EquipajeFacturado 10=MetodoPago 11=IndiceVuelo
	// ----------------------------------------------------------
	
	// R1 - Confirmada con asiento, vuelo Regional
	contReservas <- contReservas + 1
	reservas[1,1]  <- "RES-00001"	//Codigo
	reservas[1,2]  <- "PSJ001"		//IDPasajero
	reservas[1,3]  <- "AV101"		//CodigoVuelo
	reservas[1,4]  <- "economica"	//Clase
	reservas[1,5]  <- "3A"			//NumAsiento
	reservas[1,6]  <- "18/04/2026"	//FechaReserva
	reservas[1,7]  <- "confirmada"	//Estado
	reservas[1,8]  <- "75.00"		//PrecioPagado
	reservas[1,9]  <- "0"			//EquipajeFacturado
	reservas[1,10] <- "tarjeta"		//MetodoPago
	reservas[1,11] <- "1"			//IndiceVuelo
	asientos[1, (3-1)*4 + 1] <- "X"	//Asignacion de asiento
	
	// R2 - Ejecutiva, vuelo Nacional
	contReservas <- contReservas + 1
	reservas[2,1]  <- "RES-00002"
	reservas[2,2]  <- "PSJ002"
	reservas[2,3]  <- "AV205"
	reservas[2,4]  <- "ejecutiva"
	reservas[2,5]  <- "2B"
	reservas[2,6]  <- "18/04/2026"
	reservas[2,7]  <- "confirmada"
	reservas[2,8]  <- "360.00"
	reservas[2,9]  <- "0"
	reservas[2,10] <- "transferencia"
	reservas[2,11] <- "2"
	asientos[2, (2-1)*6 + 2] <- "X"
	
	// R3 - Primera clase, Internacional
	contReservas <- contReservas + 1
	reservas[3,1]  <- "RES-00003"
	reservas[3,2]  <- "PSJ008"
	reservas[3,3]  <- "AV310"
	reservas[3,4]  <- "primera"
	reservas[3,5]  <- "1A"
	reservas[3,6]  <- "17/04/2026"
	reservas[3,7]  <- "confirmada"
	reservas[3,8]  <- "1225.00"
	reservas[3,9]  <- "0"
	reservas[3,10] <- "tarjeta"
	reservas[3,11] <- "3"
	asientos[3, (1-1)*8 + 1] <- "X"
	
	// R4 - Pendiente sin asiento
	contReservas <- contReservas + 1
	reservas[4,1]  <- "RES-00004"
	reservas[4,2]  <- "PSJ005"
	reservas[4,3]  <- "AV205"
	reservas[4,4]  <- "economica"
	reservas[4,5]  <- "sin asignar"
	reservas[4,6]  <- "18/04/2026"
	reservas[4,7]  <- "pendiente"
	reservas[4,8]  <- "180.00"
	reservas[4,9]  <- "0"
	reservas[4,10] <- "efectivo"
	reservas[4,11] <- "2"
	
	// R5 - Cancelada
	contReservas <- contReservas + 1
	reservas[5,1]  <- "RES-00005"
	reservas[5,2]  <- "PSJ003"
	reservas[5,3]  <- "AV101"
	reservas[5,4]  <- "economica"
	reservas[5,5]  <- "sin asignar"
	reservas[5,6]  <- "15/04/2026"
	reservas[5,7]  <- "cancelada"
	reservas[5,8]  <- "75.00"
	reservas[5,9]  <- "0"
	reservas[5,10] <- "tarjeta"
	reservas[5,11] <- "1"
	
	// R6 - Check-in realizado
	contReservas <- contReservas + 1
	reservas[6,1]  <- "RES-00006"
	reservas[6,2]  <- "PSJ006"
	reservas[6,3]  <- "AV402"
	reservas[6,4]  <- "ejecutiva"
	reservas[6,5]  <- "3C"
	reservas[6,6]  <- "17/04/2026"
	reservas[6,7]  <- "check-in"
	reservas[6,8]  <- "240.00"
	reservas[6,9]  <- "15"
	reservas[6,10] <- "tarjeta"
	reservas[6,11] <- "4"
	asientos[4, (3-1)*6 + 3] <- "X"
	
	// R7 - Confirmada con asiento
	contReservas <- contReservas + 1
	reservas[7,1]  <- "RES-00007"
	reservas[7,2]  <- "PSJ007"
	reservas[7,3]  <- "AV101"
	reservas[7,4]  <- "economica"
	reservas[7,5]  <- "5B"
	reservas[7,6]  <- "18/04/2026"
	reservas[7,7]  <- "confirmada"
	reservas[7,8]  <- "75.00"
	reservas[7,9]  <- "0"
	reservas[7,10] <- "efectivo"
	reservas[7,11] <- "1"
	asientos[1, (5-1)*4 + 2] <- "X"
	
	// R8 - Pendiente sin asiento
	contReservas <- contReservas + 1
	reservas[8,1]  <- "RES-00008"
	reservas[8,2]  <- "PSJ009"
	reservas[8,3]  <- "AV310"
	reservas[8,4]  <- "economica"
	reservas[8,5]  <- "sin asignar"
	reservas[8,6]  <- "18/04/2026"
	reservas[8,7]  <- "pendiente"
	reservas[8,8]  <- "350.00"
	reservas[8,9]  <- "0"
	reservas[8,10] <- "transferencia"
	reservas[8,11] <- "3"
	
	// R9 - Ejecutiva confirmada
	contReservas <- contReservas + 1
	reservas[9,1]  <- "RES-00009"
	reservas[9,2]  <- "PSJ010"
	reservas[9,3]  <- "AV205"
	reservas[9,4]  <- "ejecutiva"
	reservas[9,5]  <- "4A"
	reservas[9,6]  <- "17/04/2026"
	reservas[9,7]  <- "confirmada"
	reservas[9,8]  <- "486.00"
	reservas[9,9]  <- "0"
	reservas[9,10] <- "tarjeta"
	reservas[9,11] <- "2"
	asientos[2, (4-1)*6 + 1] <- "X"
	
	// R10 - Pendiente menor de edad (precio con descuento 25%)
	contReservas <- contReservas + 1
	reservas[10,1]  <- "RES-00010"
	reservas[10,2]  <- "PSJ004"
	reservas[10,3]  <- "AV101"
	reservas[10,4]  <- "economica"
	reservas[10,5]  <- "sin asignar"
	reservas[10,6]  <- "18/04/2026"
	reservas[10,7]  <- "pendiente"
	reservas[10,8]  <- "56.25"
	reservas[10,9]  <- "0"
	reservas[10,10] <- "efectivo"
	reservas[10,11] <- "1"
	
	// ----------------------------------------------------------
	// MENU PRINCIPAL
	// ----------------------------------------------------------
	repetirMenu <- Verdadero
	Mientras repetirMenu Hacer
		Escribir "+===================================================+"
		Escribir "|   SISTEMA DE GESTION DE AEROLINEA                |"
		Escribir "+===================================================+"
		Escribir "| 1. Gestion de Vuelos                             |"
		Escribir "| 2. Gestion de Pasajeros                          |"
		Escribir "| 3. Reservas y Check-in       			         |"
		Escribir "| 4. Reportes y Analisis       			         |"
		Escribir "| 0. Salir                                         |"
		Escribir "+===================================================+"
		Escribir "Seleccione una opcion:"
		Leer opcion
		Limpiar Pantalla
		Segun opcion Hacer
			1:
				MenuVuelos(vuelos, pasajeros, reservas, asientos, contVuelos, contPasajeros, contReservas)
				Limpiar Pantalla
			2:
				MenuPasajeros(pasajeros, reservas, vuelos, contPasajeros, contReservas)
				limpiar pantalla
			3:
				check_reservas(vuelos)
				Esperar Tecla
				Limpiar Pantalla
			4:
				Escribir "Modulo 4 en construccion..."
			0:
				Si opcion = 0 Entonces
					Escribir "Hasta luego!"
					repetirMenu <- Falso
				FinSi
			De Otro Modo:
				Escribir "Opcion invalida."
		FinSegun
	FinMientras
	
FinAlgoritmo