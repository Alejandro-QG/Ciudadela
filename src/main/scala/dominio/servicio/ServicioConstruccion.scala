package dominio.servicio

import dominio.modelo.{CanchaFutbol, Casa, Construccion, Coordenada, Edificio, EnProgreso, FechaConstruccion, Gimnasio, Lago, Material, OrdenConstruccion, Pendiente}

object ServicioConstruccion {
  def agregarConstruccion(materiales: List[Material], ordenes: List[OrdenConstruccion]): (List[Material], List[OrdenConstruccion]) = {
    println("Ingrese el tipo de construcción:\n1. Casa\n2. Lago\n3. Cancha de Fútbol\n4. Edificio\n5. Gimnasio")
    val tipoConstruccion = scala.io.StdIn.readInt()
    val construccion: Construccion = tipoConstruccion match {
      case 1 => Casa()
      case 2 => Lago()
      case 3 => CanchaFutbol()
      case 4 => Edificio()
      case 5 => Gimnasio()
      case _ => throw new IllegalArgumentException("Tipo de construcción no válido")
    }
    val puedeConstruirse = construccion.evaluarMaterialesDisponibles(materiales)
    if (puedeConstruirse) {
      println("Ingrese las coordenadas X:")
      val coordenadaX = scala.io.StdIn.readDouble()
      println("Ingrese las coordenadas Y:")
      val coordenadaY = scala.io.StdIn.readDouble()
      val coordenadaNueva = Coordenada(coordenadaX, coordenadaY)
      val existeConstruccion = ordenes.exists(_.coordenada == coordenadaNueva)
      if (existeConstruccion) {
        println("Ya existe una construcción en esas coordenadas. No se puede agregar otra.")
        (materiales, ordenes)
      } else {
        val fechaFinMasLejana = obtenerFechaFinMasLejana(ordenes)
        val hoy = java.time.LocalDate.now()
        val fechaInicio = fechaFinMasLejana.map(_.plusDays(1)).getOrElse(hoy.plusDays(1))
        val fechaFin = fechaInicio.plusDays(construccion.cantidadDiasConstruccion)
        val estado = if (fechaInicio.isAfter(hoy)) Pendiente() else EnProgreso()
        val ordenConstruccion = OrdenConstruccion(estado, FechaConstruccion(fechaInicio, fechaFin, hoy), coordenadaNueva, construccion)
        println(s"Construcción agregada exitosamente: $ordenConstruccion")
        val nuevosMateriales = construccion.materialesNecesarios.foldLeft(materiales) { (acc, matNecesario) =>
          acc.map {
            case m if m.getClass == matNecesario.getClass => m.retirar(matNecesario.asInstanceOf[{def cantidad: Int}].cantidad)
            case m => m
          }
        }
        val nuevasOrdenes = GestorOrdenes(ordenes).agregarOrden(ordenConstruccion)
        (nuevosMateriales, nuevasOrdenes)
      }
    } else {
      println("No hay materiales suficientes para realizar la construcción.")
      (materiales, ordenes)
    }
  }

  def consultarFechaFinalizacion(ordenes: List[OrdenConstruccion]): Unit = {
    val fechaMax = obtenerFechaFinMasLejana(ordenes)
    fechaMax match {
      case Some(fecha) => println(s"La fecha estimada de finalización de la ciudadela es: $fecha")
      case None        => println("No hay construcciones registradas.")
    }
  }

  private def obtenerFechaFinMasLejana(ordenes: List[OrdenConstruccion]) =
    ordenes.map(_.fechaConstruccion.fechaFin).sortWith(_ isAfter _).headOption
}
