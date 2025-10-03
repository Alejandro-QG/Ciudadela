package dominio.servicio

import dominio.modelo._

import scala.concurrent.ExecutionContext.Implicits.global

object Ciudadela {

  def iniciar(): Unit = {
    println("Bienvenido al sistema de gestión de la *CIUDADELA DEL FUTURO*")
    val materialesIniciales = List(Cemento(0), Grava(0), Arena(0), Madera(0), Adobe(0))
    val ordenesIniciales = List.empty[OrdenConstruccion]
    val fechaInicial = java.time.LocalDate.now()
    bucle(materialesIniciales, ordenesIniciales, esDeNoche = false, fechaInicial)
  }

  @annotation.tailrec
  private def bucle(materiales: List[Material], ordenes: List[OrdenConstruccion], esDeNoche: Boolean, fechaSistema: java.time.LocalDate): Unit = {
    val momento = if (esDeNoche) "noche" else "mañana"
    println(s"\nSe encuentra en la *${momento.toUpperCase}* de la fecha: $fechaSistema indique qué desea hacer:")
    println("1. Agregar construcción\n2. Agregar materiales\n3. Consultar materiales disponibles\n4. Ver informe de construcciones\n5. Consultar fecha de finalización de la ciudadela")
    println(s"6. Finalizar $momento")
    val opcion = scala.io.StdIn.readInt()

    val ordenesActualizadas = if (esDeNoche)
      GestorOrdenes(ordenes).actualizarOrdenesNoche(ordenes, fechaSistema)
    else
      GestorOrdenes(ordenes).actualizarOrdenesManana(ordenes, fechaSistema)

    opcion match {
      case 1 =>
        val (nuevosMateriales, nuevasOrdenes) = ServicioConstruccion.agregarConstruccion(materiales, ordenesActualizadas)
        bucle(nuevosMateriales, nuevasOrdenes, esDeNoche, fechaSistema)
      case 2 =>
        val nuevosMateriales = ServicioMateriales.agregarMateriales(materiales)
        bucle(nuevosMateriales, ordenesActualizadas, esDeNoche, fechaSistema)
      case 3 =>
        ServicioMateriales.listarMaterialesDisponibles(materiales)
        bucle(materiales, ordenesActualizadas, esDeNoche, fechaSistema)
      case 4 =>
        Informe().generarInforme(ordenesActualizadas)
        bucle(materiales, ordenesActualizadas, esDeNoche, fechaSistema)
      case 5 =>
        ServicioConstruccion.consultarFechaFinalizacion(ordenesActualizadas)
        bucle(materiales, ordenesActualizadas, esDeNoche, fechaSistema)
      case 6 =>
        if (esDeNoche)
          bucle(materiales, ordenesActualizadas, esDeNoche = false, fechaSistema.plusDays(1))
        else
          bucle(materiales, ordenesActualizadas, esDeNoche = true, fechaSistema)
      case _ =>
        println("Opción no válida, por favor intente de nuevo.")
        bucle(materiales, ordenesActualizadas, esDeNoche, fechaSistema)
    }
  }
}
