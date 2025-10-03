package dominio.servicio

import dominio.modelo.{EnProgreso, Finalizado, OrdenConstruccion, Pendiente}

import java.io.{BufferedWriter, FileWriter}
import scala.concurrent.{ExecutionContext, Future}

case class Informe() {

  def generarInforme(ordenes: List[OrdenConstruccion])(implicit ec: ExecutionContext): Future[Unit] = Future {
    val archivo = new BufferedWriter(new FileWriter("informe.txt"))
    escribirPendientes(archivo, ordenes)
    escribirFinalizadasAgrupadas(archivo, ordenes)
    escribirEnProgreso(archivo, ordenes)
    archivo.close()
  }

  private def escribirPendientes(archivo: BufferedWriter, ordenes: List[OrdenConstruccion]): Unit = {
    val pendientes = ordenes.filter(_.estado.isInstanceOf[Pendiente])
    archivo.write("Construcciones Pendientes:\n")
    if (pendientes.isEmpty) {
      archivo.write("No hay construcciones registradas en este item\n")
    } else {
      pendientes.foreach { orden =>
        archivo.write(s"- ${orden.construccion.getClass.getSimpleName} en ${orden.coordenada} (Inicio: ${orden.fechaConstruccion.fechaInicio}, Fin: ${orden.fechaConstruccion.fechaFin})\n")
      }
    }
    archivo.write("\n")
  }

  private def escribirFinalizadasAgrupadas(archivo: BufferedWriter, ordenes: List[OrdenConstruccion]): Unit = {
    val finalizadas = ordenes.filter(_.estado.isInstanceOf[Finalizado])
    val agrupadas = finalizadas.groupBy(_.construccion.getClass.getSimpleName)
    archivo.write("Construcciones Finalizadas (agrupadas por tipo):\n")
    if (finalizadas.isEmpty) {
      archivo.write("No hay construcciones registradas en este item\n")
    } else {
      agrupadas.foreach { case (tipo, lista) =>
        archivo.write(s"$tipo:\n")
        lista.foreach { orden =>
          archivo.write(s"  - Coordenadas: ${orden.coordenada} (Inicio: ${orden.fechaConstruccion.fechaInicio}, Fin: ${orden.fechaConstruccion.fechaFin})\n")
        }
      }
    }
    archivo.write("\n")
  }

  private def escribirEnProgreso(archivo: BufferedWriter, ordenes: List[OrdenConstruccion]): Unit = {
    val enProgreso = ordenes.filter(_.estado.isInstanceOf[EnProgreso])
    archivo.write("Construcciones En Progreso:\n")
    if (enProgreso.isEmpty) {
      archivo.write("No hay construcciones registradas en este item\n")
    } else {
      enProgreso.foreach { orden =>
        archivo.write(s"- ${orden.construccion.getClass.getSimpleName} en ${orden.coordenada} (Inicio: ${orden.fechaConstruccion.fechaInicio}, Fin: ${orden.fechaConstruccion.fechaFin})\n")
      }
    }
  }
}
