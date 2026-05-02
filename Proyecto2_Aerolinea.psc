// ====================================================================================================================
// ============================================  MODULO 1: GESTION DE VUELOS  ========================================
// ====================================================================================================================
// ============================================================
// SUBPROCESO: InicializarAsientosVuelo
// ============================================================
Función InicializarAsientosVuelo(asientos Por Referencia,indiceVuelo,capacidad)
	Definir pos Como Entero
	Para pos<-1 Hasta capacidad Hacer
		asientos[indiceVuelo,pos]<-'O'
	FinPara
FinFunción

// ============================================================
// SUBPROCESO: ProgramarVuelo
// ============================================================
Función ProgramarVuelo(vuelos Por Referencia,contVuelos Por Referencia,asientos Por Referencia)
	Definir codigo, origen, destino, fecha, hora, tipoAvion, pausa Como Cadena
	Definir duracion, capacidad, i Como Entero
	Definir precioBase Como Real
	Definir duplicado, fechaValida, horaValida, hayError Como Lógico
	Definir dd, mm, aaaa, hh, min Como Entero
	Definir parteDD, parteMM, parteAAAA, parteHH, parteMM2 Como Cadena
	hayError <- Falso
	Si contVuelos>=10 Entonces
		Escribir 'ERROR: Se ha alcanzado el limite de 10 vuelos registrados.'
		Leer pausa
		hayError <- Verdadero
	FinSi
	Si  NO hayError Entonces
		Escribir '====================================================='
		Escribir '         PROGRAMAR NUEVO VUELO'
		Escribir '====================================================='
		Escribir 'Ingrese el codigo del vuelo (ej: AV101):'
		Leer codigo
		Escribir 'Ingrese la fecha del vuelo (DD/MM/AAAA):'
		Leer fecha
		duplicado <- Falso
		Para i<-1 Hasta contVuelos Hacer
			Si vuelos[i,1]=codigo Y vuelos[i,4]=fecha Entonces
				duplicado <- Verdadero
			FinSi
		FinPara
		Si duplicado Entonces
			Escribir 'ERROR: Ya existe un vuelo con codigo '+codigo+' para la fecha '+fecha
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Si Longitud(fecha)<>10 Entonces
			Escribir 'ERROR: Formato de fecha invalido. Use DD/MM/AAAA'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		parteDD <- SubCadena(fecha,1,2)
		parteMM <- SubCadena(fecha,4,5)
		parteAAAA <- SubCadena(fecha,7,10)
		dd <- ConvertirANumero(parteDD)
		mm <- ConvertirANumero(parteMM)
		aaaa <- ConvertirANumero(parteAAAA)
		fechaValida <- Verdadero
		Si aaaa<2025 Entonces
			fechaValida <- Falso
		FinSi
		Si mm<1 O mm>12 Entonces
			fechaValida <- Falso
		FinSi
		Si dd<1 O dd>31 Entonces
			fechaValida <- Falso
		FinSi
		Si  NO fechaValida Entonces
			Escribir 'ERROR: La fecha no es valida o es anterior a la fecha actual.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Ingrese la hora de salida (HH:MM en formato 24h):'
		Leer hora
		horaValida <- Verdadero
		Si Longitud(hora)<>5 Entonces
			horaValida <- Falso
		FinSi
		Si horaValida Entonces
			parteHH <- SubCadena(hora,1,2)
			parteMM2 <- SubCadena(hora,4,5)
			hh <- ConvertirANumero(parteHH)
			min <- ConvertirANumero(parteMM2)
			Si hh<0 O hh>23 Entonces
				horaValida <- Falso
			FinSi
			Si min<0 O min>59 Entonces
				horaValida <- Falso
			FinSi
		FinSi
		Si  NO horaValida Entonces
			Escribir 'ERROR: Hora invalida. Use formato HH:MM (ej: 08:30, 23:59)'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Ingrese el origen del vuelo:'
		Leer origen
		Escribir 'Ingrese el destino del vuelo:'
		Leer destino
		Escribir 'Ingrese la duracion del vuelo en horas (numero entero):'
		Leer duracion
		Escribir 'Ingrese el tipo de avion (Regional / Nacional / Internacional):'
		Leer tipoAvion
		capacidad <- 0
		Si tipoAvion='Regional' Entonces
			capacidad <- 40
		FinSi
		Si tipoAvion='Nacional' Entonces
			capacidad <- 90
		FinSi
		Si tipoAvion='Internacional' Entonces
			capacidad <- 160
		FinSi
		Si capacidad=0 Entonces
			Escribir 'ERROR: Tipo invalido. Debe ser Regional, Nacional o Internacional.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Ingrese el precio base en dolares (ej: 150.00):'
		Leer precioBase
		contVuelos <- contVuelos+1
		vuelos[contVuelos,1]<-codigo
		vuelos[contVuelos,2]<-origen
		vuelos[contVuelos,3]<-destino
		vuelos[contVuelos,4]<-fecha
		vuelos[contVuelos,5]<-hora
		vuelos[contVuelos,6]<-ConvertirATexto(duracion)
		vuelos[contVuelos,7]<-tipoAvion
		vuelos[contVuelos,8]<-ConvertirATexto(capacidad)
		vuelos[contVuelos,9]<-'programado'
		vuelos[contVuelos,10]<-ConvertirATexto(precioBase)
		InicializarAsientosVuelo(asientos,contVuelos,capacidad)
		Escribir '====================================================='
		Escribir 'VUELO REGISTRADO EXITOSAMENTE'
		Escribir 'Codigo:  '+codigo
		Escribir 'Ruta:    '+origen+' -> '+destino
		Escribir 'Fecha:   '+fecha+'  Hora: '+hora
		Escribir 'Avion:   '+tipoAvion+' ('+ConvertirATexto(capacidad)+' asientos)'
		Escribir 'Precio:  $'+ConvertirATexto(precioBase)
		Escribir 'Estado:  programado'
		Escribir '====================================================='
		Leer pausa
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: CancelarVuelo
// ============================================================
Función CancelarVuelo(vuelos Por Referencia,reservas Por Referencia,asientos Por Referencia,contVuelos,contReservas)
	Definir codigoBuscar, confirmacion, posAsiento, pausa Como Cadena
	Definir i, j, indVuelo, reservasActivas, fila, col, numCols Como Entero
	Definir totalReembolso, precioReserva Como Real
	Definir encontrado, hayError Como Lógico
	hayError <- Falso
	Escribir '====================================================='
	Escribir '         CANCELAR VUELO'
	Escribir '====================================================='
	Escribir 'Ingrese el codigo del vuelo a cancelar:'
	Leer codigoBuscar
	encontrado <- Falso
	indVuelo <- 0
	Para i<-1 Hasta contVuelos Hacer
		Si vuelos[i,1]=codigoBuscar Entonces
			encontrado <- Verdadero
			indVuelo <- i
		FinSi
	FinPara
	Si  NO encontrado Entonces
		Escribir 'ERROR: No se encontro un vuelo con codigo '+codigoBuscar
		Leer pausa
		hayError <- Verdadero
	FinSi
	Si  NO hayError Entonces
		Si vuelos[indVuelo,9]='completado' Entonces
			Escribir 'ERROR: El vuelo esta completado y no puede cancelarse.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Si vuelos[indVuelo,9]='cancelado' Entonces
			Escribir 'ERROR: El vuelo ya esta cancelado.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		reservasActivas <- 0
		Para j<-1 Hasta contReservas Hacer
			Si reservas[j,3]=codigoBuscar Y reservas[j,7]<>'cancelada' Entonces
				reservasActivas <- reservasActivas+1
			FinSi
		FinPara
		Escribir '====================================================='
		Escribir 'INFORMACION DEL VUELO:'
		Escribir 'Codigo:           '+vuelos[indVuelo,1]
		Escribir 'Ruta:             '+vuelos[indVuelo,2]+' -> '+vuelos[indVuelo,3]
		Escribir 'Fecha:            '+vuelos[indVuelo,4]+'  Hora: '+vuelos[indVuelo,5]
		Escribir 'Estado:           '+vuelos[indVuelo,9]
		Escribir 'Reservas activas: '+ConvertirATexto(reservasActivas)
		Escribir '====================================================='
		Escribir 'Esta seguro que desea cancelar este vuelo? (S/N):'
		Leer confirmacion
		Si confirmacion<>'S' Y confirmacion<>'s' Entonces
			Escribir 'Cancelacion abortada.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		vuelos[indVuelo,9]<-'cancelado'
		totalReembolso <- 0
		Para j<-1 Hasta contReservas Hacer
			Si reservas[j,3]=codigoBuscar Y reservas[j,7]<>'cancelada' Entonces
				precioReserva <- ConvertirANumero(reservas[j,8])
				totalReembolso <- totalReembolso+precioReserva
				reservas[j,7]<-'cancelada'
				posAsiento <- reservas[j,5]
				Si posAsiento<>'' Y posAsiento<>'sin asignar' Entonces
					numCols <- 4
					Si vuelos[indVuelo,7]='Nacional' Entonces
						numCols <- 6
					FinSi
					Si vuelos[indVuelo,7]='Internacional' Entonces
						numCols <- 8
					FinSi
					fila <- ConvertirANumero(SubCadena(posAsiento,1,Longitud(posAsiento)-1))
					col <- 0
					Si SubCadena(posAsiento,Longitud(posAsiento),Longitud(posAsiento))='A' Entonces
						col <- 1
					FinSi
					Si SubCadena(posAsiento,Longitud(posAsiento),Longitud(posAsiento))='B' Entonces
						col <- 2
					FinSi
					Si SubCadena(posAsiento,Longitud(posAsiento),Longitud(posAsiento))='C' Entonces
						col <- 3
					FinSi
					Si SubCadena(posAsiento,Longitud(posAsiento),Longitud(posAsiento))='D' Entonces
						col <- 4
					FinSi
					Si SubCadena(posAsiento,Longitud(posAsiento),Longitud(posAsiento))='E' Entonces
						col <- 5
					FinSi
					Si SubCadena(posAsiento,Longitud(posAsiento),Longitud(posAsiento))='F' Entonces
						col <- 6
					FinSi
					Si SubCadena(posAsiento,Longitud(posAsiento),Longitud(posAsiento))='G' Entonces
						col <- 7
					FinSi
					Si SubCadena(posAsiento,Longitud(posAsiento),Longitud(posAsiento))='H' Entonces
						col <- 8
					FinSi
					Si col>0 Entonces
						asientos[indVuelo,(fila-1)*numCols+col]<-'O'
					FinSi
				FinSi
			FinSi
		FinPara
		Escribir '====================================================='
		Escribir 'VUELO CANCELADO EXITOSAMENTE'
		Escribir 'Pasajeros afectados: '+ConvertirATexto(reservasActivas)
		Escribir 'Total a reembolsar:  $'+ConvertirATexto(totalReembolso)
		Escribir 'Reembolso:           100%'
		Escribir '====================================================='
		Leer pausa
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: ConsultarVuelos
// ============================================================
Función ConsultarVuelos(vuelos,contVuelos)
	Definir filtroOrigen, filtroDestino, filtroFecha, pausa Como Cadena
	Definir i, encontrados Como Entero
	Definir coincide Como Lógico
	Escribir '====================================================='
	Escribir '       CONSULTAR VUELOS DISPONIBLES'
	Escribir '====================================================='
	Escribir 'Deje en blanco y presione Enter para omitir un filtro'
	Escribir 'Origen:'
	Leer filtroOrigen
	Escribir 'Destino:'
	Leer filtroDestino
	Escribir 'Fecha (DD/MM/AAAA):'
	Leer filtroFecha
	encontrados <- 0
	Escribir '====================================================='
	Escribir 'RESULTADOS:'
	Escribir '====================================================='
	Para i<-1 Hasta contVuelos Hacer
		coincide <- Verdadero
		Si filtroOrigen<>'' Entonces
			Si vuelos[i,2]<>filtroOrigen Entonces
				coincide <- Falso
			FinSi
		FinSi
		Si filtroDestino<>'' Entonces
			Si vuelos[i,3]<>filtroDestino Entonces
				coincide <- Falso
			FinSi
		FinSi
		Si filtroFecha<>'' Entonces
			Si vuelos[i,4]<>filtroFecha Entonces
				coincide <- Falso
			FinSi
		FinSi
		Si coincide Entonces
			encontrados <- encontrados+1
			Escribir '--- Vuelo #'+ConvertirATexto(encontrados)+' ---'
			Escribir 'Codigo:   '+vuelos[i,1]
			Escribir 'Ruta:     '+vuelos[i,2]+' -> '+vuelos[i,3]
			Escribir 'Fecha:    '+vuelos[i,4]+'  Hora: '+vuelos[i,5]
			Escribir 'Duracion: '+vuelos[i,6]+' horas'
			Escribir 'Avion:    '+vuelos[i,7]+' (cap: '+vuelos[i,8]+')'
			Escribir 'Estado:   '+vuelos[i,9]
			Escribir 'Precio:   $'+vuelos[i,10]
			Escribir '---------------------------------------------'
		FinSi
	FinPara
	Si encontrados=0 Entonces
		Escribir 'No se encontraron vuelos con los filtros indicados.'
	FinSi
	Escribir 'Total encontrados: '+ConvertirATexto(encontrados)
	Leer pausa
FinFunción

// ============================================================
// SUBPROCESO: CambiarEstadoVuelo
// ============================================================
Función CambiarEstadoVuelo(vuelos Por Referencia,pasajeros Por Referencia,reservas,contVuelos,contPasajeros,contReservas)
	Definir codigoBuscar, estadoActual, nuevoEstado, confirmacion, pausa Como Cadena
	Definir i, j, k, indVuelo, duracionVuelo, millasGanadas Como Entero
	Definir encontrado, transicionValida, hayError Como Lógico
	hayError <- Falso
	Escribir '====================================================='
	Escribir '       CAMBIAR ESTADO DE VUELO'
	Escribir '====================================================='
	Escribir 'Ingrese el codigo del vuelo:'
	Leer codigoBuscar
	encontrado <- Falso
	indVuelo <- 0
	Para i<-1 Hasta contVuelos Hacer
		Si vuelos[i,1]=codigoBuscar Entonces
			encontrado <- Verdadero
			indVuelo <- i
		FinSi
	FinPara
	Si  NO encontrado Entonces
		Escribir 'ERROR: No se encontro el vuelo '+codigoBuscar
		Leer pausa
		hayError <- Verdadero
	FinSi
	Si  NO hayError Entonces
		estadoActual <- vuelos[indVuelo,9]
		Escribir 'Vuelo:         '+vuelos[indVuelo,1]+' ('+vuelos[indVuelo,2]+' -> '+vuelos[indVuelo,3]+')'
		Escribir 'Estado actual: '+estadoActual
		Escribir '---------------------------------------------'
		Si estadoActual='completado' O estadoActual='cancelado' Entonces
			Escribir 'El vuelo esta en estado final. No se puede cambiar.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Transiciones disponibles:'
		Si estadoActual='programado' Entonces
			Escribir '  -> abordando'
			Escribir '  -> cancelado'
		FinSi
		Si estadoActual='abordando' Entonces
			Escribir '  -> en vuelo'
			Escribir '  -> cancelado'
		FinSi
		Si estadoActual='en vuelo' Entonces
			Escribir '  -> completado'
		FinSi
		Escribir 'Ingrese el nuevo estado:'
		Leer nuevoEstado
		transicionValida <- Falso
		Si estadoActual='programado' Entonces
			Si nuevoEstado='abordando' O nuevoEstado='cancelado' Entonces
				transicionValida <- Verdadero
			FinSi
		FinSi
		Si estadoActual='abordando' Entonces
			Si nuevoEstado='en vuelo' O nuevoEstado='cancelado' Entonces
				transicionValida <- Verdadero
			FinSi
		FinSi
		Si estadoActual='en vuelo' Entonces
			Si nuevoEstado='completado' Entonces
				transicionValida <- Verdadero
			FinSi
		FinSi
		Si  NO transicionValida Entonces
			Escribir 'ERROR: Transicion |'+estadoActual+' -> '+nuevoEstado+'| no permitida.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Confirma el cambio a: '+nuevoEstado+'? (S/N):'
		Leer confirmacion
		Si confirmacion<>'S' Y confirmacion<>'s' Entonces
			Escribir 'Cambio cancelado.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		vuelos[indVuelo,9]<-nuevoEstado
		Si nuevoEstado='completado' Entonces
			duracionVuelo <- ConvertirANumero(vuelos[indVuelo,6])
			millasGanadas <- duracionVuelo*10
			Escribir 'Acreditando '+ConvertirATexto(millasGanadas)+' millas a cada pasajero...'
			Para j<-1 Hasta contReservas Hacer
				Si reservas[j,3]=codigoBuscar Entonces
					Si reservas[j,7]='confirmada' O reservas[j,7]='check-in' O reservas[j,7]='abordado' Entonces
						Para k<-1 Hasta contPasajeros Hacer
							Si pasajeros[k,1]=reservas[j,2] Entonces
								pasajeros[k,7]<-ConvertirATexto(ConvertirANumero(pasajeros[k,7])+millasGanadas)
								Escribir '  + '+ConvertirATexto(millasGanadas)+' -> '+pasajeros[k,2]+' (Total: '+pasajeros[k,7]+')'
							FinSi
						FinPara
					FinSi
				FinSi
			FinPara
		FinSi
		Escribir '====================================================='
		Escribir 'Estado actualizado: '+estadoActual+' -> '+nuevoEstado
		Escribir '====================================================='
		Leer pausa
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: MenuVuelos
// ============================================================
Función MenuVuelos(vuelos Por Referencia,pasajeros Por Referencia,reservas Por Referencia,asientos Por Referencia,contVuelos Por Referencia,contPasajeros Por Referencia,contReservas)
	Definir opcion Como Entero
	Definir repetirMenu Como Lógico
	repetirMenu <- Verdadero
	Mientras repetirMenu Hacer
		Escribir '+===================================================+'
		Escribir '|        MODULO 1: GESTION DE VUELOS               |'
		Escribir '+===================================================+'
		Escribir '| 1. Programar nuevo vuelo                         |'
		Escribir '| 2. Cancelar vuelo                                |'
		Escribir '| 3. Consultar vuelos disponibles                  |'
		Escribir '| 4. Cambiar estado de vuelo                       |'
		Escribir '| 0. Volver al menu principal                      |'
		Escribir '+===================================================+'
		Escribir 'Seleccione una opcion:'
		Leer opcion
		Según opcion Hacer
			1:
				ProgramarVuelo(vuelos,contVuelos,asientos)
			2:
				CancelarVuelo(vuelos,reservas,asientos,contVuelos,contReservas)
			3:
				ConsultarVuelos(vuelos,contVuelos)
			4:
				CambiarEstadoVuelo(vuelos,pasajeros,reservas,contVuelos,contPasajeros,contReservas)
			0:
				repetirMenu <- Falso
			De Otro Modo:
				Escribir 'Opcion invalida. Intente de nuevo.'
		FinSegún
	FinMientras
FinFunción

// ====================================================================================================================
// ============================================  MODULO 2: GESTION DE PASAJEROS  ======================================
// ====================================================================================================================
// ============================================================
// FUNCION: CalcularEdad
// ============================================================
Función edad <- CalcularEdad(fechaNac)
	Definir edad, dNac, mNac, aNac Como Entero
	dNac <- ConvertirANumero(SubCadena(fechaNac,1,2))
	mNac <- ConvertirANumero(SubCadena(fechaNac,4,5))
	aNac <- ConvertirANumero(SubCadena(fechaNac,7,10))
	edad <- 2026-aNac
	Si mNac>4 Entonces
		edad <- edad-1
	FinSi
	Si mNac=4 Y dNac>21 Entonces
		edad <- edad-1
	FinSi
FinFunción

// ============================================================
// FUNCION: GenerarIDPasajero
// ============================================================
Función id <- GenerarIDPasajero(contPasajeros)
	Definir id Como Cadena
	Definir siguiente Como Entero
	siguiente <- contPasajeros+1
	Si siguiente<10 Entonces
		id <- 'PSJ00'+ConvertirATexto(siguiente)
	FinSi
	Si siguiente>=10 Y siguiente<100 Entonces
		id <- 'PSJ0'+ConvertirATexto(siguiente)
	FinSi
	Si siguiente>=100 Entonces
		id <- 'PSJ'+ConvertirATexto(siguiente)
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: RegistrarPasajero
// ============================================================
Función RegistrarPasajero(pasajeros Por Referencia,contPasajeros Por Referencia)
	Definir nombre, pasaporte, fechaNac, nacionalidad, email, telefono, pausa Como Cadena
	Definir nuevoID Como Cadena
	Definir i, longitudDatos, edad Como Entero
	Definir hayError, soloLetras, soloNumeros, tieneArroba, tienePunto Como Lógico
	Definir carActual Como Cadena
	hayError <- Falso
	Si contPasajeros>=200 Entonces
		Escribir 'ERROR: Se ha alcanzado el limite de 200 pasajeros.'
		Leer pausa
		hayError <- Verdadero
	FinSi
	Si  NO hayError Entonces
		Escribir '====================================================='
		Escribir '         REGISTRAR NUEVO PASAJERO'
		Escribir '====================================================='
		Escribir 'Ingrese el nombre completo:'
		Leer nombre
		soloLetras <- Verdadero
		Si Longitud(nombre)=0 Entonces
			soloLetras <- Falso
		FinSi
		Para i<-1 Hasta Longitud(nombre) Hacer
			carActual <- SubCadena(nombre,i,i)
			Si carActual<>' ' Y carActual<>'a' Y carActual<>'b' Y carActual<>'c' Y carActual<>'d' Y carActual<>'e' Y carActual<>'f' Y carActual<>'g' Y carActual<>'h' Y carActual<>'i' Y carActual<>'j' Y carActual<>'k' Y carActual<>'l' Y carActual<>'m' Y carActual<>'n' Y carActual<>'o' Y carActual<>'p' Y carActual<>'q' Y carActual<>'r' Y carActual<>'s' Y carActual<>'t' Y carActual<>'u' Y carActual<>'v' Y carActual<>'w' Y carActual<>'x' Y carActual<>'y' Y carActual<>'z' Y carActual<>'A' Y carActual<>'B' Y carActual<>'C' Y carActual<>'D' Y carActual<>'E' Y carActual<>'F' Y carActual<>'G' Y carActual<>'H' Y carActual<>'I' Y carActual<>'J' Y carActual<>'K' Y carActual<>'L' Y carActual<>'M' Y carActual<>'N' Y carActual<>'O' Y carActual<>'P' Y carActual<>'Q' Y carActual<>'R' Y carActual<>'S' Y carActual<>'T' Y carActual<>'U' Y carActual<>'V' Y carActual<>'W' Y carActual<>'X' Y carActual<>'Y' Y carActual<>'Z' Entonces
				soloLetras <- Falso
			FinSi
		FinPara
		Si  NO soloLetras Entonces
			Escribir 'ERROR: El nombre solo puede contener letras y espacios.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Ingrese el Pasaporte o DPI (8-13 digitos numericos):'
		Leer pasaporte
		longitudDatos <- Longitud(pasaporte)
		soloNumeros <- Verdadero
		Si longitudDatos<8 O longitudDatos>13 Entonces
			soloNumeros <- Falso
		FinSi
		Si soloNumeros Entonces
			Para i<-1 Hasta longitudDatos Hacer
				carActual <- SubCadena(pasaporte,i,i)
				Si carActual<>'0' Y carActual<>'1' Y carActual<>'2' Y carActual<>'3' Y carActual<>'4' Y carActual<>'5' Y carActual<>'6' Y carActual<>'7' Y carActual<>'8' Y carActual<>'9' Entonces
					soloNumeros <- Falso
				FinSi
			FinPara
		FinSi
		Si  NO soloNumeros Entonces
			Escribir 'ERROR: El pasaporte/DPI debe tener entre 8 y 13 digitos numericos.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Ingrese el email (ej: nombre@correo.com):'
		Leer email
		tieneArroba <- Falso
		tienePunto <- Falso
		Para i<-1 Hasta Longitud(email) Hacer
			Si SubCadena(email,i,i)='@' Entonces
				tieneArroba <- Verdadero
			FinSi
			Si tieneArroba Y SubCadena(email,i,i)='.' Entonces
				tienePunto <- Verdadero
			FinSi
		FinPara
		Si  NO tieneArroba O  NO tienePunto Entonces
			Escribir 'ERROR: El email debe contener @ y al menos un punto despues (ej: x@x.com).'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Ingrese la fecha de nacimiento (DD/MM/AAAA):'
		Leer fechaNac
		Si Longitud(fechaNac)<>10 Entonces
			Escribir 'ERROR: Formato de fecha invalido. Use DD/MM/AAAA'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Si SubCadena(fechaNac,3,3)<>'/' O SubCadena(fechaNac,6,6)<>'/' Entonces
			Escribir 'ERROR: Formato de fecha invalido. Use DD/MM/AAAA'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		edad <- CalcularEdad(fechaNac)
		Si edad<0 Entonces
			Escribir 'ERROR: La fecha de nacimiento no puede ser mayor a la fecha actual.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Ingrese el telefono (8-15 digitos):'
		Leer telefono
		longitudDatos <- Longitud(telefono)
		soloNumeros <- Verdadero
		Si longitudDatos<8 O longitudDatos>15 Entonces
			soloNumeros <- Falso
		FinSi
		Si soloNumeros Entonces
			Para i<-1 Hasta longitudDatos Hacer
				carActual <- SubCadena(telefono,i,i)
				Si carActual<>'0' Y carActual<>'1' Y carActual<>'2' Y carActual<>'3' Y carActual<>'4' Y carActual<>'5' Y carActual<>'6' Y carActual<>'7' Y carActual<>'8' Y carActual<>'9' Entonces
					soloNumeros <- Falso
				FinSi
			FinPara
		FinSi
		Si  NO soloNumeros Entonces
			Escribir 'ERROR: El telefono debe tener entre 8 y 15 digitos numericos.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'Ingrese la nacionalidad:'
		Leer nacionalidad
		nuevoID <- GenerarIDPasajero(contPasajeros)
		edad <- CalcularEdad(fechaNac)
		contPasajeros <- contPasajeros+1
		pasajeros[contPasajeros,1]<-nuevoID
		pasajeros[contPasajeros,2]<-nombre
		pasajeros[contPasajeros,3]<-pasaporte
		pasajeros[contPasajeros,4]<-fechaNac
		pasajeros[contPasajeros,5]<-nacionalidad
		pasajeros[contPasajeros,6]<-'nuevo'
		pasajeros[contPasajeros,7]<-'0'
		pasajeros[contPasajeros,8]<-email
		pasajeros[contPasajeros,9]<-telefono
		Escribir '====================================================='
		Escribir 'PASAJERO REGISTRADO EXITOSAMENTE'
		Escribir 'ID generado:  '+nuevoID
		Escribir 'Nombre:       '+nombre
		Escribir 'Pasaporte:    '+pasaporte
		Escribir 'Fecha nac.:   '+fechaNac+'  (Edad: '+ConvertirATexto(edad)+' anios)'
		Escribir 'Nacionalidad: '+nacionalidad
		Escribir 'Email:        '+email
		Escribir 'Telefono:     '+telefono
		Escribir 'Categoria:    nuevo'
		Escribir 'Millas:       0'
		Escribir '====================================================='
		Leer pausa
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: MostrarInfoPasajero
// ============================================================
Función MostrarInfoPasajero(pasajeros,reservas,vuelos,indP,contReservas)
	Definir j, reservasActivas Como Entero
	Definir ultimoVuelo Como Cadena
	Definir edad Como Entero
	edad <- CalcularEdad(pasajeros[indP,4])
	Escribir '====================================================='
	Escribir 'DATOS DEL PASAJERO'
	Escribir '====================================================='
	Escribir 'ID:           '+pasajeros[indP,1]
	Escribir 'Nombre:       '+pasajeros[indP,2]
	Escribir 'Pasaporte:    '+pasajeros[indP,3]
	Escribir 'Fecha nac.:   '+pasajeros[indP,4]+'  (Edad: '+ConvertirATexto(edad)+' anios)'
	Escribir 'Nacionalidad: '+pasajeros[indP,5]
	Escribir 'Categoria:    '+pasajeros[indP,6]
	Escribir 'Millas:       '+pasajeros[indP,7]
	Escribir 'Email:        '+pasajeros[indP,8]
	Escribir 'Telefono:     '+pasajeros[indP,9]
	Escribir '---------------------------------------------'
	reservasActivas <- 0
	ultimoVuelo <- 'Ninguno'
	Para j<-1 Hasta contReservas Hacer
		Si reservas[j,2]=pasajeros[indP,1] Entonces
			Si reservas[j,7]<>'cancelada' Entonces
				reservasActivas <- reservasActivas+1
			FinSi
			Si reservas[j,7]='check-in' O reservas[j,7]='abordado' Entonces
				ultimoVuelo <- reservas[j,3]
			FinSi
		FinSi
	FinPara
	Escribir 'Reservas activas:    '+ConvertirATexto(reservasActivas)
	Escribir 'Ultimo vuelo:        '+ultimoVuelo
	Escribir '====================================================='
FinFunción

// ============================================================
// SUBPROCESO: BuscarPasajero
// ============================================================
Función BuscarPasajero(pasajeros,reservas,vuelos,contPasajeros,contReservas)
	Definir criterioBusqueda, valorBusqueda, pausa Como Cadena
	Definir i, opcion, encontrados, indiceElegido, pos Como Entero
	Definir coincidencias Como Entero
	Definir listaIndices Como Entero
	Dimensionar listaIndices(200)
	Escribir '====================================================='
	Escribir '         BUSCAR PASAJERO'
	Escribir '====================================================='
	Escribir 'Buscar por:'
	Escribir '  1. ID de pasajero (exacto)'
	Escribir '  2. Pasaporte / DPI (exacto)'
	Escribir '  3. Nombre (parcial)'
	Escribir 'Seleccione una opcion:'
	Leer opcion
	Si opcion=1 Entonces
		Escribir 'Ingrese el ID del pasajero (ej: PSJ001):'
		Leer valorBusqueda
		encontrados <- 0
		Para i<-1 Hasta contPasajeros Hacer
			Si pasajeros[i,1]=valorBusqueda Entonces
				encontrados <- encontrados+1
				MostrarInfoPasajero(pasajeros,reservas,vuelos,i,contReservas)
			FinSi
		FinPara
		Si encontrados=0 Entonces
			Escribir 'No se encontro ningun pasajero con ID: '+valorBusqueda
		FinSi
	FinSi
	Si opcion=2 Entonces
		Escribir 'Ingrese el Pasaporte o DPI:'
		Leer valorBusqueda
		encontrados <- 0
		Para i<-1 Hasta contPasajeros Hacer
			Si pasajeros[i,3]=valorBusqueda Entonces
				encontrados <- encontrados+1
				MostrarInfoPasajero(pasajeros,reservas,vuelos,i,contReservas)
			FinSi
		FinPara
		Si encontrados=0 Entonces
			Escribir 'No se encontro ningun pasajero con pasaporte: '+valorBusqueda
		FinSi
	FinSi
	Si opcion=3 Entonces
		Escribir 'Ingrese parte del nombre a buscar:'
		Leer valorBusqueda
		coincidencias <- 0
		Para i<-1 Hasta contPasajeros Hacer
			Si Longitud(valorBusqueda)<=Longitud(pasajeros[i,2]) Entonces
				Para pos<-1 Hasta Longitud(pasajeros[i,2])-Longitud(valorBusqueda)+1 Hacer
					Si SubCadena(pasajeros[i,2],pos,pos+Longitud(valorBusqueda)-1)=valorBusqueda Entonces
						coincidencias <- coincidencias+1
						listaIndices[coincidencias] <- i
					FinSi
				FinPara
			FinSi
		FinPara
		Si coincidencias=0 Entonces
			Escribir 'No se encontro ningun pasajero con nombre que contenga: '+valorBusqueda
		FinSi
		Si coincidencias=1 Entonces
			MostrarInfoPasajero(pasajeros,reservas,vuelos,listaIndices[1],contReservas)
		FinSi
		Si coincidencias>1 Entonces
			Escribir 'Se encontraron '+ConvertirATexto(coincidencias)+' coincidencias:'
			Escribir '---------------------------------------------'
			Para i<-1 Hasta coincidencias Hacer
				Escribir ConvertirATexto(i)+'. '+pasajeros[listaIndices[i],1]+' - '+pasajeros[listaIndices[i],2]
			FinPara
			Escribir '---------------------------------------------'
			Escribir 'Ingrese el numero del pasajero a ver (0 para cancelar):'
			Leer indiceElegido
			Si indiceElegido>=1 Y indiceElegido<=coincidencias Entonces
				MostrarInfoPasajero(pasajeros,reservas,vuelos,listaIndices[indiceElegido],contReservas)
			FinSi
		FinSi
	FinSi
	Si opcion<>1 Y opcion<>2 Y opcion<>3 Entonces
		Escribir 'Opcion invalida.'
	FinSi
	Escribir 'Presione Enter para continuar...'
	Leer pausa
FinFunción

// ============================================================
// SUBPROCESO: MenuPasajeros
// ============================================================
Función MenuPasajeros(pasajeros Por Referencia,reservas,vuelos,contPasajeros Por Referencia,contReservas)
	Definir opcion Como Entero
	Definir repetirMenu Como Lógico
	repetirMenu <- Verdadero
	Mientras repetirMenu Hacer
		Escribir '+===================================================+'
		Escribir '|       MODULO 2: GESTION DE PASAJEROS             |'
		Escribir '+===================================================+'
		Escribir '| 1. Registrar nuevo pasajero                      |'
		Escribir '| 2. Buscar pasajero                               |'
		Escribir '| 0. Volver al menu principal                      |'
		Escribir '+===================================================+'
		Escribir 'Seleccione una opcion:'
		Leer opcion
		Según opcion Hacer
			1:
				RegistrarPasajero(pasajeros,contPasajeros)
			2:
				BuscarPasajero(pasajeros,reservas,vuelos,contPasajeros,contReservas)
			0:
				repetirMenu <- Falso
			De Otro Modo:
				Escribir 'Opcion invalida. Intente de nuevo.'
		FinSegún
	FinMientras
FinFunción

// ====================================================================================================================
// ============================================  MODULO 3: RESERVAS Y CHECK-IN  =======================================
// ====================================================================================================================
// ============================================================
// FUNCION: GenerarCodigoReserva
// ============================================================
Función codigo <- GenerarCodigoReserva(contReservas)
	Definir siguiente, num Como Entero
	Definir codigo, numStr Como Cadena
	siguiente <- contReservas+1
	numStr <- ConvertirATexto(siguiente)
	Mientras Longitud(numStr)<5 Hacer
		numStr <- '0'+numStr
	FinMientras
	codigo <- 'RES-'+numStr
FinFunción

// ============================================================
// FUNCION: CalcularPrecioConDescuentos
// ============================================================
Función precioFinal <- CalcularPrecioConDescuentos(precioBase,fechaNacPasajero,millasPasajero,clase)
	Definir precioClase, precioConDescuento, descuentoAplicado Como Real
	Definir edad, precioFinal Como Entero
	Si clase='economica' Entonces
		precioClase <- precioBase
	FinSi
	Si clase='ejecutiva' Entonces
		precioClase <- precioBase*2
	FinSi
	Si clase='primera' Entonces
		precioClase <- precioBase*3.5
	FinSi
	edad <- CalcularEdad(fechaNacPasajero)
	descuentoAplicado <- 0
	Si edad<=11 Entonces
		descuentoAplicado <- 0.25
	FinSi
	Si edad>=60 Entonces
		Si descuentoAplicado<0.15 Entonces
			descuentoAplicado <- 0.15
		FinSi
	FinSi
	Si millasPasajero>=1000 Entonces
		Si descuentoAplicado<0.10 Entonces
			descuentoAplicado <- 0.10
		FinSi
	FinSi
	precioConDescuento <- precioClase*(1-descuentoAplicado)
	precioFinal <- precioConDescuento
FinFunción

// ============================================================
// FUNCION: MostrarMapaAsientos
// ============================================================
Función MostrarMapaAsientos(vuelos,asientos,indVuelo)
	Definir tipoAvion, letrasColumna Como Cadena
	Definir filas, columnas, i, j, pos, capacidad, filaInicio, filaFin Como Entero
	tipoAvion <- vuelos[indVuelo,7]
	capacidad <- ConvertirANumero(vuelos[indVuelo,8])
	Si tipoAvion='Regional' Entonces
		filas <- 10
		columnas <- 4
		letrasColumna <- 'ABCD'
		filaInicio <- 1
		filaFin <- 10
	FinSi
	Si tipoAvion='Nacional' Entonces
		filas <- 15
		columnas <- 6
		letrasColumna <- 'ABCDEF'
		filaInicio <- 1
		filaFin <- 15
	FinSi
	Si tipoAvion='Internacional' Entonces
		filas <- 20
		columnas <- 8
		letrasColumna <- 'ABCDEFGH'
		filaInicio <- 1
		filaFin <- 20
	FinSi
	Escribir '=========================================='
	Escribir '         MAPA DE ASIENTOS'
	Escribir '   (O=Disponible  X=Ocupado)'
	Escribir '=========================================='
	Para i<-filaInicio Hasta filaFin Hacer
		Si i<10 Entonces
			Escribir ' '+ConvertirATexto(i)+'  'Sin Saltar
		SiNo
			Escribir ConvertirATexto(i)+'  'Sin Saltar
		FinSi
		Para j<-1 Hasta columnas Hacer
			pos <- (i-1)*columnas+j
			Escribir '['+asientos[indVuelo,pos]+']'Sin Saltar
			Si tipoAvion='Regional' Y j=2 Entonces
				Escribir ' || 'Sin Saltar
			FinSi
			Si tipoAvion='Nacional' Y j=3 Entonces
				Escribir ' || 'Sin Saltar
			FinSi
			Si tipoAvion='Internacional' Y j=2 Entonces
				Escribir ' || 'Sin Saltar
			FinSi
			Si tipoAvion='Internacional' Y j=6 Entonces
				Escribir ' || 'Sin Saltar
			FinSi
		FinPara
		Escribir ''
	FinPara
	Escribir '=========================================='
	Escribir 'Columnas: '
	Para j<-1 Hasta columnas Hacer
		Escribir '   '+SubCadena(letrasColumna,j,j)+'  'Sin Saltar
	FinPara
	Escribir ''
	Escribir '=========================================='
FinFunción

// ============================================================
// SUBPROCESO: CrearReserva
// ============================================================
Función CrearReserva(vuelos,pasajeros,reservas,asientos,contVuelos,contPasajeros,contReservas Por Referencia)
	Definir origen, destino, fecha, codigoVuelo, idPasajero, clase, metodoPago, pausa, confirmacion Como Cadena
	Definir i, indVuelo, indPasajero, fila, columna, pos, edad Como Entero
	Definir precioBase, precioFinal, millasPasajero Como Real
	Definir vueloEncontrado, pasajeroEncontrado, reservaExistente, hayError Como Lógico
	Definir fechaNacPasajero, emailPasajero, telefonoPasajero, nombrePasajero, nacionalidadPasajero Como Cadena
	hayError <- Falso
	Escribir '====================================================='
	Escribir '         CREAR NUEVA RESERVA'
	Escribir '====================================================='
	Escribir 'PASO 1 - Buscar vuelo'
	Escribir 'Ingrese origen:'
	Leer origen
	Escribir 'Ingrese destino:'
	Leer destino
	Escribir 'Ingrese fecha (DD/MM/AAAA):'
	Leer fecha
	vueloEncontrado <- Falso
	indVuelo <- 0
	Para i<-1 Hasta contVuelos Hacer
		Si vuelos[i,2]=origen Y vuelos[i,3]=destino Y vuelos[i,4]=fecha Y vuelos[i,9]='programado' Entonces
			vueloEncontrado <- Verdadero
			indVuelo <- i
			Escribir 'Vuelo encontrado: '+vuelos[i,1]+' - '+vuelos[i,2]+' -> '+vuelos[i,3]+' Hora: '+vuelos[i,5]
		FinSi
	FinPara
	Si  NO vueloEncontrado Entonces
		Escribir 'ERROR: No hay vuelos programados con esos criterios.'
		hayError <- Verdadero
	FinSi
	Si  NO hayError Entonces
		Escribir 'Seleccione el codigo del vuelo:'
		Leer codigoVuelo
		Si vuelos[indVuelo,1]<>codigoVuelo Entonces
			Escribir 'ERROR: Codigo de vuelo no valido.'
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'PASO 2 - Datos del pasajero'
		Escribir 'Ingrese ID del pasajero (si ya esta registrado) o 0 para registrar uno nuevo:'
		Leer idPasajero
		pasajeroEncontrado <- Falso
		indPasajero <- 0
		Si idPasajero<>'0' Entonces
			Para i<-1 Hasta contPasajeros Hacer
				Si pasajeros[i,1]=idPasajero Entonces
					pasajeroEncontrado <- Verdadero
					indPasajero <- i
				FinSi
			FinPara
		FinSi
		Si  NO pasajeroEncontrado Entonces
			Escribir 'Pasajero no registrado. Proceda a registrarlo:'
			RegistrarPasajero(pasajeros,contPasajeros)
			idPasajero <- pasajeros[contPasajeros,1]
			indPasajero <- contPasajeros
		FinSi
		reservaExistente <- Falso
		Para i<-1 Hasta contReservas Hacer
			Si reservas[i,2]=idPasajero Y reservas[i,3]=codigoVuelo Y reservas[i,7]<>'cancelada' Entonces
				reservaExistente <- Verdadero
			FinSi
		FinPara
		Si reservaExistente Entonces
			Escribir 'ERROR: El pasajero ya tiene una reserva activa en este vuelo.'
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'PASO 3 - Seleccion de clase'
		Escribir 'Clases disponibles:'
		Escribir '1. Economica (Precio base: $'+vuelos[indVuelo,10]+')'
		Escribir '2. Ejecutiva (Precio: $'+ConvertirATexto(ConvertirANumero(vuelos[indVuelo,10])*2)+')'
		Escribir '3. Primera (Precio: $'+ConvertirATexto(ConvertirANumero(vuelos[indVuelo,10])*3.5)+')'
		Escribir 'Seleccione una opcion:'
		Leer i
		Si i=1 Entonces
			clase <- 'economica'
		FinSi
		Si i=2 Entonces
			clase <- 'ejecutiva'
		FinSi
		Si i=3 Entonces
			clase <- 'primera'
		FinSi
	FinSi
	Si  NO hayError Entonces
		Escribir 'PASO 4 - Calculando descuentos...'
		precioBase <- ConvertirANumero(vuelos[indVuelo,10])
		millasPasajero <- ConvertirANumero(pasajeros[indPasajero,7])
		fechaNacPasajero <- pasajeros[indPasajero,4]
		precioFinal <- CalcularPrecioConDescuentos(precioBase,fechaNacPasajero,millasPasajero,clase)
		Escribir 'Precio original: $'+ConvertirATexto(precioBase)
		Escribir 'Precio final con descuentos: $'+ConvertirATexto(precioFinal)
	FinSi
	Si  NO hayError Entonces
		Escribir 'PASO 5 - Simulacion de pago'
		Escribir 'Metodos de pago disponibles:'
		Escribir '1. Efectivo'
		Escribir '2. Tarjeta'
		Escribir '3. Transferencia'
		Escribir 'Seleccione una opcion:'
		Leer i
		Si i=1 Entonces
			metodoPago <- 'efectivo'
		FinSi
		Si i=2 Entonces
			metodoPago <- 'tarjeta'
		FinSi
		Si i=3 Entonces
			metodoPago <- 'transferencia'
		FinSi
		Escribir 'Procesando pago por $'+ConvertirATexto(precioFinal)+'...'
		Escribir 'Pago exitoso!'
	FinSi
	Si  NO hayError Entonces
		contReservas <- contReservas+1
		reservas[contReservas,1]<-GenerarCodigoReserva(contReservas)
		reservas[contReservas,2]<-idPasajero
		reservas[contReservas,3]<-codigoVuelo
		reservas[contReservas,4]<-clase
		reservas[contReservas,5]<-'sin asignar'
		reservas[contReservas,6]<-'21/04/2026'
		reservas[contReservas,7]<-'confirmada'
		reservas[contReservas,8]<-ConvertirATexto(precioFinal)
		reservas[contReservas,9]<-'0'
		reservas[contReservas,10]<-metodoPago
		reservas[contReservas,11]<-ConvertirATexto(indVuelo)
		Escribir '====================================================='
		Escribir 'RESERVA CONFIRMADA'
		Escribir 'Codigo de reserva: '+reservas[contReservas,1]
		Escribir 'Pasajero: '+pasajeros[indPasajero,2]
		Escribir 'Vuelo: '+codigoVuelo+' ('+origen+' -> '+destino+')'
		Escribir 'Clase: '+clase
		Escribir 'Total pagado: $'+ConvertirATexto(precioFinal)
		Escribir '====================================================='
		Escribir 'Nota: Debe realizar check-in para asignar asiento.'
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: AsignarAsiento
// ============================================================
Función AsignarAsiento(vuelos,reservas,asientos,contReservas)
	Definir codigoReserva, asiento, claseReservada, tipoAvion, letraColumna, pausa Como Cadena
	Definir i, indReserva, indVuelo, fila, columna, pos, numColumnas, edadPasajero Como Entero
	Definir encontrado, asignado, hayError, esFilaEmergencia Como Lógico
	Definir idPasajero, fechaNacPasajero, pasajerosAux Como Cadena
	Dimensionar pasajerosAux(200,9)
	hayError <- Falso
	Escribir '====================================================='
	Escribir '         ASIGNAR ASIENTO'
	Escribir '====================================================='
	Escribir 'Ingrese el codigo de reserva:'
	Leer codigoReserva
	encontrado <- Falso
	indReserva <- 0
	Para i<-1 Hasta contReservas Hacer
		Si reservas[i,1]=codigoReserva Entonces
			encontrado <- Verdadero
			indReserva <- i
		FinSi
	FinPara
	Si  NO encontrado Entonces
		Escribir 'ERROR: No se encontro la reserva.'
		Leer pausa
		hayError <- Verdadero
	FinSi
	Si  NO hayError Y reservas[indReserva,7]<>'confirmada' Entonces
		Escribir 'ERROR: La reserva no esta en estado confirmada. Estado actual: '+reservas[indReserva,7]
		Leer pausa
		hayError <- Verdadero
	FinSi
	Si  NO hayError Entonces
		indVuelo <- ConvertirANumero(reservas[indReserva,11])
		claseReservada <- reservas[indReserva,4]
		tipoAvion <- vuelos[indVuelo,7]
		idPasajero <- reservas[indReserva,2]
		fechaNacPasajero <- '15/03/1990'
		edadPasajero <- CalcularEdad(fechaNacPasajero)
		Escribir 'Informacion de la reserva:'
		Escribir 'Vuelo: '+reservas[indReserva,3]
		Escribir 'Clase: '+claseReservada
		Escribir 'Pasajero: '+idPasajero
		MostrarMapaAsientos(vuelos,asientos,indVuelo)
		asignado <- Falso
		Repetir
			Escribir 'Ingrese el asiento deseado (ej: 3A) o 0 para cancelar:'
			Leer asiento
			Si asiento='0' Entonces
				Escribir 'Asignacion cancelada.'
				Leer pausa
				asignado <- Verdadero
				hayError <- Verdadero
			SiNo
				Si Longitud(asiento)<2 Entonces
					Escribir 'Formato invalido. Use fila+letra (ej: 3A)'
				SiNo
					letraColumna <- SubCadena(asiento,Longitud(asiento),Longitud(asiento))
					fila <- ConvertirANumero(SubCadena(asiento,1,Longitud(asiento)-1))
					Si tipoAvion='Regional' Entonces
						numColumnas <- 4
						Si fila<1 O fila>10 Entonces
							Escribir 'Fila fuera de rango (1-10)'
						FinSi
					FinSi
					Si tipoAvion='Nacional' Entonces
						numColumnas <- 6
						Si fila<1 O fila>15 Entonces
							Escribir 'Fila fuera de rango (1-15)'
						FinSi
					FinSi
					Si tipoAvion='Internacional' Entonces
						numColumnas <- 8
						Si fila<1 O fila>20 Entonces
							Escribir 'Fila fuera de rango (1-20)'
						FinSi
					FinSi
					Si letraColumna='A' O letraColumna='a' Entonces
						columna <- 1
					FinSi
					Si letraColumna='B' O letraColumna='b' Entonces
						columna <- 2
					FinSi
					Si letraColumna='C' O letraColumna='c' Entonces
						columna <- 3
					FinSi
					Si letraColumna='D' O letraColumna='d' Entonces
						columna <- 4
					FinSi
					Si letraColumna='E' O letraColumna='e' Y numColumnas>=5 Entonces
						columna <- 5
					FinSi
					Si letraColumna='F' O letraColumna='f' Y numColumnas>=6 Entonces
						columna <- 6
					FinSi
					Si letraColumna='G' O letraColumna='g' Y numColumnas>=7 Entonces
						columna <- 7
					FinSi
					Si letraColumna='H' O letraColumna='h' Y numColumnas=8 Entonces
						columna <- 8
					FinSi
					pos <- (fila-1)*numColumnas+columna
					esFilaEmergencia <- (tipoAvion='Nacional' O tipoAvion='Internacional') Y (fila=12 O fila=25)
					Si esFilaEmergencia Y edadPasajero<18 Entonces
						Escribir 'ERROR: Los asientos en fila de emergencia solo para mayores de 18 años.'
					SiNo
						Si asientos[indVuelo,pos]='O' Entonces
							asientos[indVuelo,pos]<-'X'
							reservas[indReserva,5]<-asiento
							asignado <- Verdadero
							Escribir 'Asiento '+asiento+' asignado exitosamente!'
							Leer pausa
						SiNo
							Escribir 'ERROR: El asiento '+asiento+' no esta disponible.'
						FinSi
					FinSi
				FinSi
			FinSi
		Hasta Que asignado=Verdadero
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: CancelarReservaModulo3
// ============================================================
Función CancelarReservaModulo3(vuelos,reservas,asientos,contReservas)
	Definir codigoReserva, motivo, confirmacion, pausa, fechaVueloStr, fechaReservaStr Como Cadena
	Definir i, indReserva, indVuelo, diasDiferencia, numAutorizacion, ddVuelo, mmVuelo, aaVuelo, ddRes, mmRes, aaRes Como Entero
	Definir precioPagado, reembolso, porcentajeReembolso Como Real
	Definir encontrado, hayError Como Lógico
	hayError <- Falso
	Escribir '====================================================='
	Escribir '         CANCELAR RESERVA'
	Escribir '====================================================='
	Escribir 'Ingrese el codigo de reserva:'
	Leer codigoReserva
	encontrado <- Falso
	indReserva <- 0
	Para i<-1 Hasta contReservas Hacer
		Si reservas[i,1]=codigoReserva Entonces
			encontrado <- Verdadero
			indReserva <- i
		FinSi
	FinPara
	Si  NO encontrado Entonces
		Escribir 'ERROR: No se encontro la reserva.'
		Leer pausa
		hayError <- Verdadero
	FinSi
	Si  NO hayError Entonces
		Si reservas[indReserva,7]<>'confirmada' Y reservas[indReserva,7]<>'pendiente' Entonces
			Escribir 'ERROR: Solo se pueden cancelar reservas en estado confirmada o pendiente.'
			Leer pausa
			hayError <- Verdadero
		FinSi
	FinSi
	Si  NO hayError Entonces
		indVuelo <- ConvertirANumero(reservas[indReserva,11])
		fechaVueloStr <- vuelos[indVuelo,4]
		fechaReservaStr <- reservas[indReserva,6]
		precioPagado <- ConvertirANumero(reservas[indReserva,8])
		ddVuelo <- ConvertirANumero(SubCadena(fechaVueloStr,1,2))
		mmVuelo <- ConvertirANumero(SubCadena(fechaVueloStr,4,5))
		aaVuelo <- ConvertirANumero(SubCadena(fechaVueloStr,7,10))
		ddRes <- ConvertirANumero(SubCadena(fechaReservaStr,1,2))
		mmRes <- ConvertirANumero(SubCadena(fechaReservaStr,4,5))
		aaRes <- ConvertirANumero(SubCadena(fechaReservaStr,7,10))
		diasDiferencia <- (aaVuelo-aaRes)*365+(mmVuelo-mmRes)*30+(ddVuelo-ddRes)
		Escribir 'Politica de reembolso:'
		Escribir '- Mas de 7 dias antes: 90%'
		Escribir '- Entre 3 y 7 dias: 50%'
		Escribir '- Menos de 3 dias: 25%'
		Escribir '- Dia del vuelo: 0%'
		Escribir 'Diferencia: '+ConvertirATexto(diasDiferencia)+' dias antes del vuelo.'
		Si diasDiferencia>7 Entonces
			porcentajeReembolso <- 0.90
		FinSi
		Si diasDiferencia>=3 Y diasDiferencia<=7 Entonces
			porcentajeReembolso <- 0.50
		FinSi
		Si diasDiferencia>=0 Y diasDiferencia<3 Entonces
			porcentajeReembolso <- 0.25
		FinSi
		Si diasDiferencia<0 Entonces
			porcentajeReembolso <- 0
		FinSi
		reembolso <- precioPagado*porcentajeReembolso
		Escribir 'Monto a reembolsar: $'+ConvertirATexto(reembolso)+' ('+ConvertirATexto(porcentajeReembolso*100)+'%)'
		Escribir 'Motivo de cancelacion (opcional):'
		Leer motivo
		Escribir 'Confirma la cancelacion? (S/N):'
		Leer confirmacion
		Si confirmacion='S' O confirmacion='s' Entonces
			reservas[indReserva,7]<-'cancelada'
			Si reservas[indReserva,5]<>'sin asignar' Entonces
				reservas[indReserva,5]<-'sin asignar'
			FinSi
			numAutorizacion <- Azar(899999)+100000
			Escribir '====================================================='
			Escribir 'CANCELACION CONFIRMADA'
			Escribir 'Reserva: '+codigoReserva
			Escribir 'Reembolso: $'+ConvertirATexto(reembolso)
			Escribir 'Autorizacion: '+ConvertirATexto(numAutorizacion)
			Escribir '====================================================='
			Leer pausa
		FinSi
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: RealizarCheckIn
// ============================================================
Función RealizarCheckIn(vuelos,pasajeros,reservas,asientos,contReservas)
	Definir codigoReserva, confirmacion, puerta, horaAbordaje Como Cadena
	Definir i, indReserva, indVuelo, numMaletas, pesoTotal, exceso, cargoExtra, ddVuelo, mmVuelo, aaVuelo Como Entero
	Definir limiteKg Como Real
	Definir encontrado, hayError, dentroRango Como Lógico
	hayError <- Falso
	Escribir '====================================================='
	Escribir '         REALIZAR CHECK-IN'
	Escribir '====================================================='
	Escribir 'Ingrese el codigo de reserva:'
	Leer codigoReserva
	encontrado <- Falso
	indReserva <- 0
	Para i<-1 Hasta contReservas Hacer
		Si reservas[i,1]=codigoReserva Entonces
			encontrado <- Verdadero
			indReserva <- i
		FinSi
	FinPara
	Si  NO encontrado Entonces
		Escribir 'ERROR: No se encontro la reserva.'
		hayError <- Verdadero
	FinSi
	Si  NO hayError Y reservas[indReserva,7]<>'confirmada' Entonces
		Escribir 'ERROR: La reserva no esta en estado confirmada. Estado actual: '+reservas[indReserva,7]
		hayError <- Verdadero
	FinSi
	Si  NO hayError Entonces
		indVuelo <- ConvertirANumero(reservas[indReserva,11])
		Escribir 'Informacion de la reserva:'
		Escribir 'Vuelo: '+reservas[indReserva,3]
		Escribir 'Clase: '+reservas[indReserva,4]
		Escribir 'Pasajero: '+reservas[indReserva,2]
		Si reservas[indReserva,5]='sin asignar' Entonces
			Escribir 'El pasajero no tiene asiento asignado. Debe asignar uno primero.'
			AsignarAsiento(vuelos,reservas,asientos,contReservas)
		FinSi
		Escribir 'Ingrese numero de maletas (0-3):'
		Leer numMaletas
		Escribir 'Ingrese peso total del equipaje (kg):'
		Leer pesoTotal
		Si reservas[indReserva,4]='economica' Entonces
			limiteKg <- 23
		FinSi
		Si reservas[indReserva,4]='ejecutiva' Entonces
			limiteKg <- 32
		FinSi
		Si reservas[indReserva,4]='primera' Entonces
			limiteKg <- 40
		FinSi
		exceso <- 0
		cargoExtra <- 0
		Si pesoTotal>limiteKg Entonces
			exceso <- pesoTotal-limiteKg
			cargoExtra <- exceso*10
			Escribir 'Exceso de equipaje: '+ConvertirATexto(exceso)+' kg'
			Escribir 'Cargo adicional: $'+ConvertirATexto(cargoExtra)
			Escribir 'Desea continuar con el pago? (S/N):'
			Leer confirmacion
			Si confirmacion<>'S' Y confirmacion<>'s' Entonces
				Escribir 'Check-in cancelado.'
				Leer pausa
				hayError <- Verdadero
			FinSi
		FinSi
		Si  NO hayError Entonces
			reservas[indReserva,9]<-ConvertirATexto(pesoTotal)
			reservas[indReserva,7]<-'check-in'
			puerta <- 'Puerta 45'
			Si vuelos[indVuelo,7]='Internacional' Entonces
				puerta <- 'Puerta 8'
			FinSi
			horaAbordaje <- '45 min antes'
			Escribir '====================================================='
			Escribir '              PASE DE ABORDAR'
			Escribir '====================================================='
			Escribir 'Reserva: '+reservas[indReserva,1]
			Escribir 'Pasajero: '+reservas[indReserva,2]
			Escribir 'Vuelo: '+reservas[indReserva,3]
			Escribir 'Ruta: '+vuelos[indVuelo,2]+' -> '+vuelos[indVuelo,3]
			Escribir 'Fecha: '+vuelos[indVuelo,4]+'  Hora: '+vuelos[indVuelo,5]
			Escribir 'Asiento: '+reservas[indReserva,5]
			Escribir 'Clase: '+reservas[indReserva,4]
			Escribir 'Puerta: '+puerta
			Escribir 'Abordaje: '+horaAbordaje
			Escribir 'Equipaje: '+ConvertirATexto(pesoTotal)+' kg'
			Si cargoExtra>0 Entonces
				Escribir 'Cargo extra: $'+ConvertirATexto(cargoExtra)
			FinSi
			Escribir '====================================================='
			Escribir 'Check-in completado exitosamente!'
		FinSi
	FinSi
FinFunción

// ============================================================
// SUBPROCESO: MenuReservas
// ============================================================
Función MenuReservas(vuelos,pasajeros,reservas,asientos,contVuelos,contPasajeros,contReservas Por Referencia)
	Definir opcion Como Entero
	Definir repetirMenu Como Lógico
	repetirMenu <- Verdadero
	Mientras repetirMenu Hacer
		Escribir '+===================================================+'
		Escribir '|       MODULO 3: RESERVAS Y CHECK-IN              |'
		Escribir '+===================================================+'
		Escribir '| 1. Crear nueva reserva                           |'
		Escribir '| 2. Asignar asiento                               |'
		Escribir '| 3. Cancelar reserva                              |'
		Escribir '| 4. Realizar check-in                             |'
		Escribir '| 0. Volver al menu principal                      |'
		Escribir '+===================================================+'
		Escribir 'Seleccione una opcion:'
		Leer opcion
		Según opcion Hacer
			1:
				CrearReserva(vuelos,pasajeros,reservas,asientos,contVuelos,contPasajeros,contReservas)
			2:
				AsignarAsiento(vuelos,reservas,asientos,contReservas)
			3:
				CancelarReservaModulo3(vuelos,reservas,asientos,contReservas)
			4:
				RealizarCheckIn(vuelos,pasajeros,reservas,asientos,contReservas)
			0:
				repetirMenu <- Falso
			De Otro Modo:
				Escribir 'Opcion invalida. Intente de nuevo.'
		FinSegún
	FinMientras
FinFunción

// ====================================================================================================================
// ============================================  MODULO 4: REPORTES Y ANALISIS  ======================================
// ====================================================================================================================
// ============================================================
// SUBPROCESO: ReporteOcupacion
// ============================================================
Función ReporteOcupacion(vuelos,reservas,asientos,contVuelos,contReservas)
	Definir i, j, indVuelo, capacidad, ocupados, asientosClase, ocupadosClase, filas, columnas, pos, claseFilaInicio, claseFilaFin, col Como Entero
	Definir tipoAvion, pausa Como Cadena
	Definir porcentaje Como Real
	Escribir '====================================================='
	Escribir '       REPORTE DE OCUPACION POR VUELO'
	Escribir '====================================================='
	Para i<-1 Hasta contVuelos Hacer
		Escribir '--- Vuelo: '+vuelos[i,1]+' ('+vuelos[i,2]+' -> '+vuelos[i,3]+') ---'
		capacidad <- ConvertirANumero(vuelos[i,8])
		tipoAvion <- vuelos[i,7]
		ocupados <- 0
		Para j<-1 Hasta capacidad Hacer
			Si asientos[i,j]='X' Entonces
				ocupados <- ocupados+1
			FinSi
		FinPara
		porcentaje <- (ocupados/capacidad)*100
		Escribir 'Ocupacion general: '+ConvertirATexto(ocupados)+'/'+ConvertirATexto(capacidad)+' ('+ConvertirATexto(porcentaje)+'%)'
		Si tipoAvion='Regional' Entonces
			filas <- 10
			columnas <- 4
			claseFilaInicio <- 1
			claseFilaFin <- 10
			asientosClase <- (claseFilaFin-claseFilaInicio+1)*columnas
			ocupadosClase <- 0
			Para j<-claseFilaInicio Hasta claseFilaFin Hacer
				Para col<-1 Hasta columnas Hacer
					pos <- (j-1)*columnas+col
					Si asientos[i,pos]='X' Entonces
						ocupadosClase <- ocupadosClase+1
					FinSi
				FinPara
			FinPara
			Escribir '  Economica: '+ConvertirATexto(ocupadosClase)+'/'+ConvertirATexto(asientosClase)+' ('+ConvertirATexto((ocupadosClase/asientosClase)*100)+'%)'
		FinSi
		Si tipoAvion='Nacional' Entonces
			filas <- 15
			columnas <- 6
			claseFilaInicio <- 1
			claseFilaFin <- 5
			asientosClase <- (claseFilaFin-claseFilaInicio+1)*columnas
			ocupadosClase <- 0
			Para j<-claseFilaInicio Hasta claseFilaFin Hacer
				Para col<-1 Hasta columnas Hacer
					Si asientos[i,pos]='X' Entonces
						ocupadosClase <- ocupadosClase+1
					FinSi
				FinPara
			FinPara
			Escribir '  Ejecutiva: '+ConvertirATexto(ocupadosClase)+'/'+ConvertirATexto(asientosClase)+' ('+ConvertirATexto((ocupadosClase/asientosClase)*100)+'%)'
			claseFilaInicio <- 6
			claseFilaFin <- 15
			asientosClase <- (claseFilaFin-claseFilaInicio+1)*columnas
			ocupadosClase <- 0
			Para j<-claseFilaInicio Hasta claseFilaFin Hacer
				Para col<-1 Hasta columnas Hacer
					pos <- (j-1)*columnas+col
					Si asientos[i,pos]='X' Entonces
						ocupadosClase <- ocupadosClase+1
					FinSi
				FinPara
			FinPara
			Escribir '  Economica: '+ConvertirATexto(ocupadosClase)+'/'+ConvertirATexto(asientosClase)+' ('+ConvertirATexto((ocupadosClase/asientosClase)*100)+'%)'
		FinSi
		Si tipoAvion='Internacional' Entonces
			filas <- 20
			columnas <- 8
			claseFilaInicio <- 1
			claseFilaFin <- 5
			asientosClase <- (claseFilaFin-claseFilaInicio+1)*columnas
			ocupadosClase <- 0
			Para j<-claseFilaInicio Hasta claseFilaFin Hacer
				Para col<-1 Hasta columnas Hacer
					pos <- (j-1)*columnas+col
					Si asientos[i,pos]='X' Entonces
						ocupadosClase <- ocupadosClase+1
					FinSi
				FinPara
			FinPara
			Escribir '  Primera Clase: '+ConvertirATexto(ocupadosClase)+'/'+ConvertirATexto(asientosClase)+' ('+ConvertirATexto((ocupadosClase/asientosClase)*100)+'%)'
			claseFilaInicio <- 6
			claseFilaFin <- 10
			asientosClase <- (claseFilaFin-claseFilaInicio+1)*columnas
			ocupadosClase <- 0
			Para j<-claseFilaInicio Hasta claseFilaFin Hacer
				Para col<-1 Hasta columnas Hacer
					pos <- (j-1)*columnas+col
					Si asientos[i,pos]='X' Entonces
						ocupadosClase <- ocupadosClase+1
					FinSi
				FinPara
			FinPara
			Escribir '  Ejecutiva: '+ConvertirATexto(ocupadosClase)+'/'+ConvertirATexto(asientosClase)+' ('+ConvertirATexto((ocupadosClase/asientosClase)*100)+'%)'
			claseFilaInicio <- 11
			claseFilaFin <- 20
			asientosClase <- (claseFilaFin-claseFilaInicio+1)*columnas
			ocupadosClase <- 0
			Para j<-claseFilaInicio Hasta claseFilaFin Hacer
				Para col<-1 Hasta columnas Hacer
					pos <- (j-1)*columnas+col
					Si asientos[i,pos]='X' Entonces
						ocupadosClase <- ocupadosClase+1
					FinSi
				FinPara
			FinPara
			Escribir '  Economica: '+ConvertirATexto(ocupadosClase)+'/'+ConvertirATexto(asientosClase)+' ('+ConvertirATexto((ocupadosClase/asientosClase)*100)+'%)'
		FinSi
		Escribir ''
	FinPara
	Leer pausa
FinFunción

// ============================================================
// SUBPROCESO: ReportePaisesMasVisitados
// ============================================================
Función ReportePaisesMasVisitados(vuelos,reservas,contVuelos,contReservas)
	Definir destinos, conteos Como Cadena
	Dimensionar destinos(10), conteos(10)
	Definir i, j, numDestinos, tempInt Como Entero
	Definir tempStr, destinoActual, pausa Como Cadena
	Definir encontrado Como Lógico
	Para i<-1 Hasta 10 Hacer
		destinos[i] <- ''
		conteos[i] <- '0'
	FinPara
	numDestinos <- 0
	Para i<-1 Hasta contVuelos Hacer
		destinoActual <- vuelos[i,3]
		encontrado <- Falso
		Para j<-1 Hasta numDestinos Hacer
			Si destinos[j]=destinoActual Entonces
				conteos[j] <- ConvertirATexto(ConvertirANumero(conteos[j])+1)
				encontrado <- Verdadero
			FinSi
		FinPara
		Si  NO encontrado Entonces
			numDestinos <- numDestinos+1
			destinos[numDestinos] <- destinoActual
			conteos[numDestinos] <- '1'
		FinSi
	FinPara
	Para i<-1 Hasta numDestinos-1 Hacer
		Para j<-1 Hasta numDestinos-i Hacer
			Si ConvertirANumero(conteos[j])<ConvertirANumero(conteos[j+1]) Entonces
				tempStr <- destinos[j]
				destinos[j] <- destinos[j+1]
				destinos[j+1]<-tempStr
				tempStr <- conteos[j]
				conteos[j] <- conteos[j+1]
				conteos[j+1]<-tempStr
			FinSi
		FinPara
	FinPara
	Escribir '====================================================='
	Escribir '       TOP 5 PAISES MAS VISITADOS'
	Escribir '====================================================='
	Para i<-1 Hasta 5 Hacer
		Si i<=numDestinos Entonces
			Escribir ConvertirATexto(i)+'. '+destinos[i]+' - '+conteos[i]+' vuelos'
		FinSi
	FinPara
	Leer pausa
FinFunción

// ============================================================
// SUBPROCESO: ReporteRutasMasPopulares
// ============================================================
Función ReporteRutasMasPopulares(vuelos,contVuelos)
	Definir rutas, conteos Como Cadena
	Dimensionar rutas(10), conteos(10)
	Definir i, j, numRutas Como Entero
	Definir tempStr, rutaActual, pausa Como Cadena
	Definir encontrado Como Lógico
	Para i<-1 Hasta 10 Hacer
		rutas[i] <- ''
		conteos[i] <- '0'
	FinPara
	numRutas <- 0
	Para i<-1 Hasta contVuelos Hacer
		rutaActual <- vuelos[i,2]+' -> '+vuelos[i,3]
		encontrado <- Falso
		Para j<-1 Hasta numRutas Hacer
			Si rutas[j]=rutaActual Entonces
				conteos[j] <- ConvertirATexto(ConvertirANumero(conteos[j])+1)
				encontrado <- Verdadero
			FinSi
		FinPara
		Si  NO encontrado Entonces
			numRutas <- numRutas+1
			rutas[numRutas] <- rutaActual
			conteos[numRutas] <- '1'
		FinSi
	FinPara
	Para i<-1 Hasta numRutas-1 Hacer
		Para j<-1 Hasta numRutas-i Hacer
			Si ConvertirANumero(conteos[j])<ConvertirANumero(conteos[j+1]) Entonces
				tempStr <- rutas[j]
				rutas[j] <- rutas[j+1]
				rutas[j+1]<-tempStr
				tempStr <- conteos[j]
				conteos[j] <- conteos[j+1]
				conteos[j+1]<-tempStr
			FinSi
		FinPara
	FinPara
	Escribir '====================================================='
	Escribir '       TOP 5 RUTAS MAS POPULARES'
	Escribir '====================================================='
	Para i<-1 Hasta 5 Hacer
		Si i<=numRutas Entonces
			Escribir ConvertirATexto(i)+'. '+rutas[i]+' - '+conteos[i]+' vuelos'
		FinSi
	FinPara
	Leer pausa
FinFunción

// ============================================================
// SUBPROCESO: ReporteEstadisticasFinancieras
// ============================================================
Función ReporteEstadisticasFinancieras(reservas,contReservas)
	Definir i Como Entero
	Definir ingresosTotales, reembolsosTotales, ingresosNetos Como Real
	Definir pausa Como Cadena
	ingresosTotales <- 0
	reembolsosTotales <- 0
	Para i<-1 Hasta contReservas Hacer
		Si reservas[i,7]='confirmada' O reservas[i,7]='check-in' O reservas[i,7]='abordado' Entonces
			ingresosTotales <- ingresosTotales+ConvertirANumero(reservas[i,8])
		FinSi
	FinPara
	Escribir '====================================================='
	Escribir '       ESTADISTICAS FINANCIERAS'
	Escribir '====================================================='
	Escribir 'Ingresos totales:        $'+ConvertirATexto(ingresosTotales)
	Escribir 'Reembolsos efectuados:   $'+ConvertirATexto(reembolsosTotales)
	Escribir 'Ingresos netos:          $'+ConvertirATexto(ingresosTotales-reembolsosTotales)
	Escribir '====================================================='
	Leer pausa
FinFunción

// ============================================================
// SUBPROCESO: MenuReportes
// ============================================================
Función MenuReportes(vuelos,reservas,asientos,contVuelos,contReservas)
	Definir opcion Como Entero
	Definir repetirMenu Como Lógico
	repetirMenu <- Verdadero
	Mientras repetirMenu Hacer
		Escribir '+===================================================+'
		Escribir '|       MODULO 4: REPORTES Y ANALISIS              |'
		Escribir '+===================================================+'
		Escribir '| 1. Ocupacion de pasajeros por vuelo              |'
		Escribir '| 2. Paises mas visitados (TOP 5)                  |'
		Escribir '| 3. Rutas mas populares (TOP 5)                   |'
		Escribir '| 4. Estadisticas financieras                      |'
		Escribir '| 0. Volver al menu principal                      |'
		Escribir '+===================================================+'
		Escribir 'Seleccione una opcion:'
		Leer opcion
		Según opcion Hacer
			1:
				ReporteOcupacion(vuelos,reservas,asientos,contVuelos,contReservas)
			2:
				ReportePaisesMasVisitados(vuelos,reservas,contVuelos,contReservas)
			3:
				ReporteRutasMasPopulares(vuelos,contVuelos)
			4:
				ReporteEstadisticasFinancieras(reservas,contReservas)
			0:
				repetirMenu <- Falso
			De Otro Modo:
				Escribir 'Opcion invalida. Intente de nuevo.'
		FinSegún
	FinMientras
FinFunción

// ====================================================================================================================
// ============================================  ALGORITMO PRINCIPAL  ================================================
// ====================================================================================================================
Algoritmo Proyecto2_Aerolinea
	Definir opcion Como Entero
	Definir repetirMenu Como Lógico
	Definir contVuelos, contPasajeros, contReservas Como Entero
	Definir vuelos Como Cadena
	Definir pasajeros Como Cadena
	Definir reservas Como Cadena
	Definir asientos Como Cadena
	Dimensionar vuelos(10,10)
	Dimensionar pasajeros(200,9)
	Dimensionar reservas(50,11)
	Dimensionar asientos(10,200)
	contVuelos <- 0
	contPasajeros <- 0
	contReservas <- 0
	// ============================================================
	// DATOS DE PRUEBA INICIALES
	// ============================================================
	contVuelos <- contVuelos+1
	vuelos[1,1]<-'AV101'
	vuelos[1,2]<-'Guatemala'
	vuelos[1,3]<-'Flores'
	vuelos[1,4]<-'25/04/2026'
	vuelos[1,5]<-'07:00'
	vuelos[1,6]<-'1'
	vuelos[1,7]<-'Regional'
	vuelos[1,8]<-'40'
	vuelos[1,9]<-'programado'
	vuelos[1,10]<-'75.00'
	InicializarAsientosVuelo(asientos,1,40)
	contVuelos <- contVuelos+1
	vuelos[2,1]<-'AV205'
	vuelos[2,2]<-'Guatemala'
	vuelos[2,3]<-'Cancun'
	vuelos[2,4]<-'26/04/2026'
	vuelos[2,5]<-'10:30'
	vuelos[2,6]<-'2'
	vuelos[2,7]<-'Nacional'
	vuelos[2,8]<-'90'
	vuelos[2,9]<-'programado'
	vuelos[2,10]<-'180.00'
	InicializarAsientosVuelo(asientos,2,90)
	contVuelos <- contVuelos+1
	vuelos[3,1]<-'AV310'
	vuelos[3,2]<-'Guatemala'
	vuelos[3,3]<-'Miami'
	vuelos[3,4]<-'28/04/2026'
	vuelos[3,5]<-'14:45'
	vuelos[3,6]<-'3'
	vuelos[3,7]<-'Internacional'
	vuelos[3,8]<-'160'
	vuelos[3,9]<-'programado'
	vuelos[3,10]<-'350.00'
	InicializarAsientosVuelo(asientos,3,160)
	contVuelos <- contVuelos+1
	vuelos[4,1]<-'AV402'
	vuelos[4,2]<-'Guatemala'
	vuelos[4,3]<-'San Salvador'
	vuelos[4,4]<-'18/04/2026'
	vuelos[4,5]<-'16:00'
	vuelos[4,6]<-'1'
	vuelos[4,7]<-'Nacional'
	vuelos[4,8]<-'90'
	vuelos[4,9]<-'abordando'
	vuelos[4,10]<-'120.00'
	InicializarAsientosVuelo(asientos,4,90)
	contPasajeros <- contPasajeros+1
	pasajeros[1,1]<-'PSJ001'
	pasajeros[1,2]<-'Carlos Lopez'
	pasajeros[1,3]<-'12345678'
	pasajeros[1,4]<-'15/03/1990'
	pasajeros[1,5]<-'Guatemala'
	pasajeros[1,6]<-'regular'
	pasajeros[1,7]<-'500'
	pasajeros[1,8]<-'carlos@gmail.com'
	pasajeros[1,9]<-'50112233'
	contPasajeros <- contPasajeros+1
	pasajeros[2,1]<-'PSJ002'
	pasajeros[2,2]<-'Maria Garcia'
	pasajeros[2,3]<-'87654321'
	pasajeros[2,4]<-'22/07/1985'
	pasajeros[2,5]<-'Mexico'
	pasajeros[2,6]<-'frecuente'
	pasajeros[2,7]<-'1500'
	pasajeros[2,8]<-'maria@hotmail.com'
	pasajeros[2,9]<-'55998877'
	contPasajeros <- contPasajeros+1
	pasajeros[3,1]<-'PSJ003'
	pasajeros[3,2]<-'Roberto Mendez'
	pasajeros[3,3]<-'11223344'
	pasajeros[3,4]<-'10/01/1955'
	pasajeros[3,5]<-'Guatemala'
	pasajeros[3,6]<-'regular'
	pasajeros[3,7]<-'200'
	pasajeros[3,8]<-'roberto@gmail.com'
	pasajeros[3,9]<-'22334455'
	contPasajeros <- contPasajeros+1
	pasajeros[4,1]<-'PSJ004'
	pasajeros[4,2]<-'Sofia Lopez'
	pasajeros[4,3]<-'99887766'
	pasajeros[4,4]<-'05/06/2016'
	pasajeros[4,5]<-'Guatemala'
	pasajeros[4,6]<-'nuevo'
	pasajeros[4,7]<-'0'
	pasajeros[4,8]<-'sofia@gmail.com'
	pasajeros[4,9]<-'11223344'
	contPasajeros <- contPasajeros+1
	pasajeros[5,1]<-'PSJ005'
	pasajeros[5,2]<-'Ana Martinez'
	pasajeros[5,3]<-'44556677'
	pasajeros[5,4]<-'18/09/1992'
	pasajeros[5,5]<-'Honduras'
	pasajeros[5,6]<-'nuevo'
	pasajeros[5,7]<-'0'
	pasajeros[5,8]<-'ana@yahoo.com'
	pasajeros[5,9]<-'33445566'
	contPasajeros <- contPasajeros+1
	pasajeros[6,1]<-'PSJ006'
	pasajeros[6,2]<-'Luis Perez'
	pasajeros[6,3]<-'55667788'
	pasajeros[6,4]<-'30/11/1978'
	pasajeros[6,5]<-'El Salvador'
	pasajeros[6,6]<-'regular'
	pasajeros[6,7]<-'800'
	pasajeros[6,8]<-'luis@gmail.com'
	pasajeros[6,9]<-'66778899'
	contPasajeros <- contPasajeros+1
	pasajeros[7,1]<-'PSJ007'
	pasajeros[7,2]<-'Elena Ruiz'
	pasajeros[7,3]<-'66778899'
	pasajeros[7,4]<-'14/02/2000'
	pasajeros[7,5]<-'Guatemala'
	pasajeros[7,6]<-'nuevo'
	pasajeros[7,7]<-'0'
	pasajeros[7,8]<-'elena@gmail.com'
	pasajeros[7,9]<-'77889900'
	contPasajeros <- contPasajeros+1
	pasajeros[8,1]<-'PSJ008'
	pasajeros[8,2]<-'Jorge Castro'
	pasajeros[8,3]<-'77889900'
	pasajeros[8,4]<-'25/08/1967'
	pasajeros[8,5]<-'Costa Rica'
	pasajeros[8,6]<-'frecuente'
	pasajeros[8,7]<-'2200'
	pasajeros[8,8]<-'jorge@correo.com'
	pasajeros[8,9]<-'88990011'
	contPasajeros <- contPasajeros+1
	pasajeros[9,1]<-'PSJ009'
	pasajeros[9,2]<-'Valeria Soto'
	pasajeros[9,3]<-'88990011'
	pasajeros[9,4]<-'03/04/1995'
	pasajeros[9,5]<-'Guatemala'
	pasajeros[9,6]<-'nuevo'
	pasajeros[9,7]<-'0'
	pasajeros[9,8]<-'valeria@gmail.com'
	pasajeros[9,9]<-'99001122'
	contPasajeros <- contPasajeros+1
	pasajeros[10,1]<-'PSJ010'
	pasajeros[10,2]<-'Miguel Fuentes'
	pasajeros[10,3]<-'33445566'
	pasajeros[10,4]<-'07/12/1950'
	pasajeros[10,5]<-'Mexico'
	pasajeros[10,6]<-'frecuente'
	pasajeros[10,7]<-'3100'
	pasajeros[10,8]<-'miguel@outlook.com'
	pasajeros[10,9]<-'00112233'
	// RESERVAS PA
	contReservas <- contReservas+1
	reservas[1,1]<-'RES-00001'
	reservas[1,2]<-'PSJ001'
	reservas[1,3]<-'AV101'
	reservas[1,4]<-'economica'
	reservas[1,5]<-'3A'
	reservas[1,6]<-'18/04/2026'
	reservas[1,7]<-'confirmada'
	reservas[1,8]<-'75.00'
	reservas[1,9]<-'0'
	reservas[1,10]<-'tarjeta'
	reservas[1,11]<-'1'
	asientos[1,(3-1)*4+1]<-'X'
	contReservas <- contReservas+1
	reservas[2,1]<-'RES-00002'
	reservas[2,2]<-'PSJ002'
	reservas[2,3]<-'AV205'
	reservas[2,4]<-'ejecutiva'
	reservas[2,5]<-'2B'
	reservas[2,6]<-'18/04/2026'
	reservas[2,7]<-'confirmada'
	reservas[2,8]<-'360.00'
	reservas[2,9]<-'0'
	reservas[2,10]<-'transferencia'
	reservas[2,11]<-'2'
	asientos[2,(2-1)*6+2]<-'X'
	contReservas <- contReservas+1
	reservas[3,1]<-'RES-00003'
	reservas[3,2]<-'PSJ008'
	reservas[3,3]<-'AV310'
	reservas[3,4]<-'primera'
	reservas[3,5]<-'1A'
	reservas[3,6]<-'17/04/2026'
	reservas[3,7]<-'confirmada'
	reservas[3,8]<-'1225.00'
	reservas[3,9]<-'0'
	reservas[3,10]<-'tarjeta'
	reservas[3,11]<-'3'
	asientos[3,(1-1)*8+1]<-'X'
	contReservas <- contReservas+1
	reservas[4,1]<-'RES-00004'
	reservas[4,2]<-'PSJ005'
	reservas[4,3]<-'AV205'
	reservas[4,4]<-'economica'
	reservas[4,5]<-'sin asignar'
	reservas[4,6]<-'18/04/2026'
	reservas[4,7]<-'pendiente'
	reservas[4,8]<-'180.00'
	reservas[4,9]<-'0'
	reservas[4,10]<-'efectivo'
	reservas[4,11]<-'2'
	contReservas <- contReservas+1
	reservas[5,1]<-'RES-00005'
	reservas[5,2]<-'PSJ003'
	reservas[5,3]<-'AV101'
	reservas[5,4]<-'economica'
	reservas[5,5]<-'sin asignar'
	reservas[5,6]<-'15/04/2026'
	reservas[5,7]<-'cancelada'
	reservas[5,8]<-'75.00'
	reservas[5,9]<-'0'
	reservas[5,10]<-'tarjeta'
	reservas[5,11]<-'1'
	contReservas <- contReservas+1
	reservas[6,1]<-'RES-00006'
	reservas[6,2]<-'PSJ006'
	reservas[6,3]<-'AV402'
	reservas[6,4]<-'ejecutiva'
	reservas[6,5]<-'3C'
	reservas[6,6]<-'17/04/2026'
	reservas[6,7]<-'check-in'
	reservas[6,8]<-'240.00'
	reservas[6,9]<-'15'
	reservas[6,10]<-'tarjeta'
	reservas[6,11]<-'4'
	asientos[4,(3-1)*6+3]<-'X'
	contReservas <- contReservas+1
	reservas[7,1]<-'RES-00007'
	reservas[7,2]<-'PSJ007'
	reservas[7,3]<-'AV101'
	reservas[7,4]<-'economica'
	reservas[7,5]<-'5B'
	reservas[7,6]<-'18/04/2026'
	reservas[7,7]<-'confirmada'
	reservas[7,8]<-'75.00'
	reservas[7,9]<-'0'
	reservas[7,10]<-'efectivo'
	reservas[7,11]<-'1'
	asientos[1,(5-1)*4+2]<-'X'
	contReservas <- contReservas+1
	reservas[8,1]<-'RES-00008'
	reservas[8,2]<-'PSJ009'
	reservas[8,3]<-'AV310'
	reservas[8,4]<-'economica'
	reservas[8,5]<-'sin asignar'
	reservas[8,6]<-'18/04/2026'
	reservas[8,7]<-'pendiente'
	reservas[8,8]<-'350.00'
	reservas[8,9]<-'0'
	reservas[8,10]<-'transferencia'
	reservas[8,11]<-'3'
	contReservas <- contReservas+1
	reservas[9,1]<-'RES-00009'
	reservas[9,2]<-'PSJ010'
	reservas[9,3]<-'AV205'
	reservas[9,4]<-'ejecutiva'
	reservas[9,5]<-'4A'
	reservas[9,6]<-'17/04/2026'
	reservas[9,7]<-'confirmada'
	reservas[9,8]<-'486.00'
	reservas[9,9]<-'0'
	reservas[9,10]<-'tarjeta'
	reservas[9,11]<-'2'
	asientos[2,(4-1)*6+1]<-'X'
	contReservas <- contReservas+1
	reservas[10,1]<-'RES-00010'
	reservas[10,2]<-'PSJ004'
	reservas[10,3]<-'AV101'
	reservas[10,4]<-'economica'
	reservas[10,5]<-'sin asignar'
	reservas[10,6]<-'18/04/2026'
	reservas[10,7]<-'pendiente'
	reservas[10,8]<-'56.25'
	reservas[10,9]<-'0'
	reservas[10,10]<-'efectivo'
	reservas[10,11]<-'1'
	repetirMenu <- Verdadero
	Mientras repetirMenu Hacer
		Escribir '+===================================================+'
		Escribir '|   SISTEMA DE GESTION DE AEROLINEA                |'
		Escribir '+===================================================+'
		Escribir '| 1. Gestion de Vuelos                             |'
		Escribir '| 2. Gestion de Pasajeros                          |'
		Escribir '| 3. Reservas y Check-in                           |'
		Escribir '| 4. Reportes y Analisis                           |'
		Escribir '| 0. Salir                                         |'
		Escribir '+===================================================+'
		Escribir 'Seleccione una opcion:'
		Leer opcion
		Limpiar Pantalla
		Según opcion Hacer
			1:
				MenuVuelos(vuelos,pasajeros,reservas,asientos,contVuelos,contPasajeros,contReservas)
				Limpiar Pantalla
			2:
				MenuPasajeros(pasajeros,reservas,vuelos,contPasajeros,contReservas)
				Limpiar Pantalla
			3:
				MenuReservas(vuelos,pasajeros,reservas,asientos,contVuelos,contPasajeros,contReservas)
				Limpiar Pantalla
			4:
				MenuReportes(vuelos,reservas,asientos,contVuelos,contReservas)
				Limpiar Pantalla
			0:
				Escribir 'Hasta luego!'
				repetirMenu <- Falso
			De Otro Modo:
				Escribir 'Opcion invalida.'
		FinSegún
	FinMientras
FinAlgoritmo
