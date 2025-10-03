package dominio.servicio

import dominio.modelo._

case class Bodega(materiales: List[Material] = List(Cemento(0), Grava(0), Arena(0), Madera(0), Adobe(0))) {

  def inicializarMateriales(): List[Material] = {
    val tipos = List(Cemento(0), Grava(0), Arena(0), Madera(0), Adobe(0))
    tipos.map { tipo =>
      materiales.find(_.getClass == tipo.getClass).getOrElse(tipo)
    }
  }

  def actualizarMateriales(material: Material, cantidad: Int, agregar: Boolean): List[Material] = {
    inicializarMateriales().map {
      case m if m.getClass == material.getClass =>
        if (agregar) m.recargar(cantidad) else m.retirar(cantidad)
      case m => m
    }
  }
}
