//Ana Mikaelsa Sandoval Camacho
//92944
//Problema4

abstract class ServicioEvento(val nombre: String, val precioBase: Double) {
    def costoFinal: Double
    def descripcion: String = s"Servicio: $nombre | Precio Base: $precioBase Bs"
}

trait Personalizable { def personalizar(tematica: String): String = s"Aplicando tematica: $tematica" }
trait Transportable { def costoTransporte(distanciaKm: Double): Double = distanciaKm * 5.0 }

class Catering(nombre: String, precioBase: Double, val numeroInvitados: Int, val cotsoPorPlato: Double) extends ServicioEvento(nombre, precioBase) with Personalizable {
    override def costoFinal: Double = precioBase + (numeroInvitados * cotsoPorPlato)
    def +(otro: Catering): Catering = new Catering(s"${this.nombre} + ${otro.nombre}", this.precioBase + otro.precioBase, this.numeroInvitados + otro.numeroInvitados, (this.cotsoPorPlato + otro.cotsoPorPlato) / 2)
}

class Fotografia(nombre: String, precioBase: Double, val horasCobertura: Int, val costoPorHoraExtra: Double) extends ServicioEvento(nombre, precioBase) with Transportable {
    override def costoFinal: Double = if horasCobertura > 5 then precioBase + ((horasCobertura - 5) * costoPorHoraExtra) else precioBase
    def +(horasExtra: Int): Fotografia = new Fotografia(nombre, precioBase, horasCobertura + horasExtra, costoPorHoraExtra)
}

object Catering {
    def apply(nombre: String, numeroInvitados: Int): Catering = {
        val invitadosValidos = if numeroInvitados < 10 then 10 else numeroInvitados
        new Catering(nombre, 500.0, invitadosValidos, 30.0)
    }
}

object Fotografia {
    def apply(nombre: String, horasCobrtura: Int): Fotografia = {
        val horasValidas = if horasCobrtura < 2 then 2 else horasCobrtura
        new Fotografia(nombre, 800.0, horasValidas, 100.0)
    }
}

object SistemaEventos {
    def mostrarReporte(servicio: ServicioEvento): Unit = {
        println(servicio.descripcion)
        println(s"Costo Final: ${servicio.costoFinal} Bs\n")
    }

    def main(args: Array[String]): Unit = {
        val catering1 = Catering("Almuerzo Ejecutivo", 50)
        val catering2 = Catering("Cena de Gala", 100)
        val foto1 = Fotografia("Sesion de Fotos", 8)
        val foto2 = Fotografia("Cobertura Rapida", 1)

        mostrarReporte(catering1)
        mostrarReporte(foto1)

        println(catering1.personalizar("Rustica"))
        println(s"Costo de transporte para la fotografia: ${foto1.costoTransporte(15)} Bs\n")

        val cateringFusionado = catering1 + catering2
        mostrarReporte(cateringFusionado)

        val fotoExtendida = foto1 + 2
        mostrarReporte(fotoExtendida)
        
        println(s"Foto original mantiene sus horas: ${foto1.horasCobertura} horas")
        println(s"Foto nueva tiene: ${fotoExtendida.horasCobertura} horas")
    }
}