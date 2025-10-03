package dominio.servicio

import dominio.modelo.{Adobe, Arena, Cemento, Grava, Madera, Material}

object ServicioMateriales {
  def agregarMateriales(materiales: List[Material]): List[Material] = {
    println("Ingrese el tipo de material a agregar:\n1. Cemento\n2. Grava\n3. Arena\n4. Madera\n5. Adobe")
    val tipoMaterial = scala.io.StdIn.readInt()
    println("Ingrese la cantidad a agregar:")
    val cantidad = scala.io.StdIn.readInt()
    val material: Material = tipoMaterial match {
      case 1 => Cemento(cantidad)
      case 2 => Grava(cantidad)
      case 3 => Arena(cantidad)
      case 4 => Madera(cantidad)
      case 5 => Adobe(cantidad)
      case _ => throw new IllegalArgumentException("Tipo de material no válido")
    }
    val nuevosMateriales = Bodega(materiales).actualizarMateriales(material, cantidad, agregar = true)
    println(s"Material agregado: $material")
    println("Bodega actualizada con los nuevos materiales: \n".concat(Bodega(nuevosMateriales).toString))
    nuevosMateriales
  }

  def listarMaterialesDisponibles(materiales: List[Material]): Unit = {
    println("Materiales disponibles en la bodega:")
    materiales.foreach { material =>
      println(s"- $material")
    }
  }
}
