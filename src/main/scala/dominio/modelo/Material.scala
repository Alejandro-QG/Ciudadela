package dominio.modelo

trait Material {
  def cantidad: Int

  protected def retirarMaterial(cantidadARetirar: Int, constructor: Int => Material, mensajeError: String): Material = {
    if (cantidad >= 0) constructor(cantidad - cantidadARetirar)
    else throw new Exception(mensajeError)
  }

  protected def recargarMaterial(cantidadARecargar: Int, constructor: Int => Material): Material = {
    constructor(cantidad + cantidadARecargar)
  }

  def recargar(cantidad: Int): Material
  def retirar(cantidad: Int): Material
}

case class Cemento(cantidad: Int) extends Material {
  override def retirar(cantidadARetirar: Int): Material =
    retirarMaterial(cantidadARetirar, Cemento.apply, "No hay suficiente cemento disponible")

  override def recargar(cantidadARecargar: Int): Material =
    recargarMaterial(cantidadARecargar, Cemento.apply)
}

case class Grava(cantidad: Int) extends Material {
  override def retirar(cantidadARetirar: Int): Material =
    retirarMaterial(cantidadARetirar, Grava.apply, "No hay suficiente material disponible")

  override def recargar(cantidadARecargar: Int): Material =
    recargarMaterial(cantidadARecargar, Grava.apply)
}

case class Arena(cantidad: Int) extends Material {
  override def retirar(cantidadARetirar: Int): Material =
    retirarMaterial(cantidadARetirar, Arena.apply, "No hay suficiente material disponible")

  override def recargar(cantidadARecargar: Int): Material =
    recargarMaterial(cantidadARecargar, Arena.apply)
}

case class Madera(cantidad: Int) extends Material {
  override def retirar(cantidadARetirar: Int): Material =
    retirarMaterial(cantidadARetirar, Madera.apply, "No hay suficiente material disponible")

  override def recargar(cantidadARecargar: Int): Material =
    recargarMaterial(cantidadARecargar, Madera.apply)
}

case class Adobe(cantidad: Int) extends Material {
  override def retirar(cantidadARetirar: Int): Material =
    retirarMaterial(cantidadARetirar, Adobe.apply, "No hay suficiente material disponible")

  override def recargar(cantidadARecargar: Int): Material =
    recargarMaterial(cantidadARecargar, Adobe.apply)
}
