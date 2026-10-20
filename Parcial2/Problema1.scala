//Ana Mikaelsa Sandoval Camacho
//92944
//Problema1

object Problema1{

def crearTransformacion(factor: Double, desplazamineto: Double): Double => Double = {
    (x: Double) => factor * x + desplazamineto
}

//Contruccion de funciones especiificas
def main(args: Array[String]): Unit = {
    val corregirError: Double => Double = crearTransformacion(1, -1.5)
    val calibrarsensor: Double => Double = crearTransformacion(1.04, 0.0)
    val convertirFahrenheit: Double => Double = crearTransformacion(1.8, 32.0)
//Composición de funciones
    val procesarTemperatura: Double => Double = corregirError andThen (calibrarsensor) andThen(convertirFahrenheit)

    //println(procesarTemperatura(20))
    //println(procesarTemperatura(30))
    //println(procesarTemperatura(10))
}
}