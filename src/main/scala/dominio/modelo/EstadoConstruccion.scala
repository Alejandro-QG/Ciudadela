package dominio.modelo

trait EstadoConstruccion

case class Pendiente() extends EstadoConstruccion
case class EnProgreso() extends EstadoConstruccion
case class Finalizado() extends EstadoConstruccion
