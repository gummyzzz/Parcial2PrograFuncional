//Ana Mikaelsa Sandoval Camacho
//92944
//Problema3

object Problema3 {

    def procesarRango(
        desde: Int,
        hasta: Int,
        transformar: Int => Int,
        combinar: (Int, Int) => Int,
        valorInicial: Int
    ): Int = {
        if desde == hasta then combinar(valorInicial, transformar(desde))
        else {
            val transformado = transformar(desde)
            val resultadoSiguienteRango = procesarRango(
                desde + 1, hasta, transformar, combinar, valorInicial
            )
            combinar(transformado, resultadoSiguienteRango)
        }
    }

    def buscar(
        desde: Int,
        hasta: Int,
        condicion: Int => Boolean
    ): Int = {
        if desde > hasta then -1
        else if condicion(desde) then desde
        else buscar(desde + 1, hasta, condicion)
    }

    def contarDivisores(n: Int): Int = {
        def contarAux(i: Int, acum: Int): Int = {
            if i * i > n then acum
            else if n % i == 0 then {
                if i * i == n then contarAux(i + 1, acum + 1)
                else contarAux(i + 1, acum + 2)
            }
            else contarAux(i + 1, acum)
        }
        if n <= 0 then 0 else contarAux(1, 0)
    }

    def esPrimo(n: Int): Boolean = {
        if n < 2 then false
        else {
            def esPrimoAux(i: Int): Boolean = {
                if i * i > n then true
                else if n % i == 0 then false
                else esPrimoAux(i + 1)
            }
            esPrimoAux(2)
        }
    }

    def maximo(a: Int, b: Int): Int = {
        if a > b then a else b
    }

    //def main(args: Array[String]): Unit = {
        //println(procesarRango(5, 10, contarDivisores, maximo, 0))
        //println(procesarRango(22, 26, contarDivisores, maximo, 0))

        //println(buscar(6, 11, esPrimo))
        //println(buscar(24, 28, esPrimo))
        //println(buscar(14, 18, esPrimo))
    //}
}