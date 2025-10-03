package dominio.modelo

trait Construccion {

  val cantidadDiasConstruccion: Int
  val materialesNecesarios: List[Material]

  def evaluarMaterialesDisponibles(materialesDisponibles: List[Material]): Boolean = {
    materialesNecesarios.forall { materialNecesario =>
      materialesDisponibles.exists { materialDisponible =>
        (materialNecesario, materialDisponible) match {
          case (Cemento(cantNecesaria), Cemento(cantDisponible)) => cantDisponible >= cantNecesaria
          case (Grava(cantNecesaria), Grava(cantDisponible))     => cantDisponible >= cantNecesaria
          case (Arena(cantNecesaria), Arena(cantDisponible))     => cantDisponible >= cantNecesaria
          case (Madera(cantNecesaria), Madera(cantDisponible))   => cantDisponible >= cantNecesaria
          case (Adobe(cantNecesaria), Adobe(cantDisponible))     => cantDisponible >= cantNecesaria
          case _                                                 => false
        }
      }
    }
  }

}

case class Casa() extends Construccion {
  override val cantidadDiasConstruccion: Int = 3
  override val materialesNecesarios: List[Material] = List(Cemento(100), Grava(50), Arena(90), Madera(20), Adobe(100))

}

case class Lago() extends Construccion {
  override val cantidadDiasConstruccion: Int = 2
  override val materialesNecesarios: List[Material] = List(Cemento(50), Grava(60), Arena(80), Madera(10), Adobe(20))
}

case class CanchaFutbol() extends Construccion {
  override val cantidadDiasConstruccion: Int = 1
  override val materialesNecesarios: List[Material] = List(Cemento(20), Grava(20), Arena(20), Madera(20), Adobe(20))
}

case class Edificio() extends Construccion {
  override val cantidadDiasConstruccion: Int = 6
  override val materialesNecesarios: List[Material] = List(Cemento(200), Grava(100), Arena(180), Madera(40), Adobe(200))
}

case class Gimnasio() extends Construccion {
  override val cantidadDiasConstruccion: Int = 2
  override val materialesNecesarios: List[Material] = List(Cemento(50), Grava(25), Arena(45), Madera(10), Adobe(50))
}
