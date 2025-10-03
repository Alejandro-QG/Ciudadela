package dominio.servicio

import dominio.modelo.{EnProgreso, Finalizado, OrdenConstruccion, Pendiente}

case class GestorOrdenes(ordenes: List[OrdenConstruccion] = List()) {

  def agregarOrden(nuevaOrden: OrdenConstruccion): List[OrdenConstruccion] = {
    ordenes :+ nuevaOrden
  }

  def actualizarOrdenesManana(ordenes: List[OrdenConstruccion], fechaSistema: java.time.LocalDate): List[OrdenConstruccion] =
    ordenes.map { orden =>
      if (orden.fechaConstruccion.fechaInicio == fechaSistema && orden.estado.isInstanceOf[Pendiente])
        orden.copy(estado = EnProgreso())
      else orden
    }

  def actualizarOrdenesNoche(ordenes: List[OrdenConstruccion], fechaSistema: java.time.LocalDate): List[OrdenConstruccion] =
    ordenes.map { orden =>
      if (orden.fechaConstruccion.fechaFin == fechaSistema && orden.estado.isInstanceOf[EnProgreso])
        orden.copy(estado = Finalizado())
      else orden
    }
}

