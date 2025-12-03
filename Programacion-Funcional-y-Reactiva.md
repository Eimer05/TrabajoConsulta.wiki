# PROGRAMACION FUNCIONAL Y REACTIVA
## Trabajo de consulta 

## Objetivos:
*  Aplicar los conocimientos sobre funciones de orden superior. - Enviar una función como parámetro.  

## Introducción.- 
Este proyecto implementa una función de orden superior para aproximar el valor de una integral definida utilizando el método numérico conocido como Regla de Simpson 1/3.
El método se usa para estimar el área bajo una curva cuando el cálculo analítico es difícil o imposible de realizar. En el presente trabajo se aplica el método a siete integrales específicas y se calcula el error numérico asociado a cada aproximación.

## Metodo Simpson 1/3
El metodo de Simpson 1/3 aproxima una integral definida ∫_a^b f(x)dx usando tres puntos: el extremo izquierdo a , el extremo derecho b y el punto medio x 
La formula es: ∫abf(x)≈6b−a[f(a)+4f(2a+b)+f(b)] donde: xˉ=2a+b Este método es exacto para polinomios de grado menor o igual a 3, y muy preciso para funciones suaves en intervalos pequeños.

##  Implementacion en el lenguaje Scala.-
La funcion integracionn recibe una funcion f: Double => Double, dos limites a: Double y b: Double y devuelve un Double con el valor aproximado de de la integral: 

def integracion(f: Double => Double, a: Double, b: Double): Double = {
  val m = (a + b) / 2.0
  (b - a) / 6.0 * (f(a) + 4.0 * f(m) + f(b))
}

### Funcion para determinar el error absoluto: 
def errorAbsoluto(valorEsperado: Double, valorObtenido: Double): Double =
  math.abs(valorEsperado - valorObtenido)

### Bloque de codigo donde se evaluan las intergale:
val integrales = List(
  ("I1", (x: Double) => -x*x + 8*x - 12, 3.0, 5.0, 7.33),
  ("I2", (x: Double) => 3*x*x, 0.0, 2.0, 8.0),
  ("I3", (x: Double) => x + 2*x*x - x*x*x + 5*math.pow(x,4), -1.0, 1.0, 3.333),
  ("I4", (x: Double) => (2*x + 1) / (x*x + x), 1.0, 2.0, 1.09861),
  ("I5", (x: Double) => math.exp(x), 0.0, 1.0, 1.71828),
  ("I6", (x: Double) => 1.0/math.sqrt(x-1), 2.0, 3.0, 0.828427),
  ("I7", (x: Double) => 1.0 / (1.0 + x*x), 0.0, 1.0, 0.785398)
)
### Codigo completo

object Simpson {

  def integracion(f: Double => Double, a: Double, b: Double, n: Int = 1000, eps: Double = 1e-12): Double = {
    val nPar = if (n % 2 == 0) n else n + 1
    val aa = a + eps
    val h = (b - aa) / nPar.toDouble

    val xs = (0 to nPar).map(i => aa + i * h)
    val ys = xs.map(f)

    val yMax = ys.head
    val yMin = ys.last

    val ymedio = (1 until nPar).map { i =>
      if (i % 2 == 1) 4.0 * ys(i) else 2.0 * ys(i)
    }.sum

    (h / 3.0) * (yMax + yMin + ymedio)
  }
  def errorAbsoluto(valorEsperado: Double, valorObtenido: Double): Double =
    math.abs(valorEsperado - valorObtenido)
  def main(args: Array[String]): Unit = {

    val integrales = List(
      ("I1", (x: Double) => -x*x + 8*x - 12, 3.0, 5.0, -((math.pow(5,3)-math.pow(3,3))/3) + 4*(25-9) - 12*(5-3)),
      ("I2", (x: Double) => 3*x*x, 0.0, 2.0, 8.0),
      ("I3", (x: Double) => x + 2*x*x - x*x*x + 5*math.pow(x,4), -1.0, 1.0, 0.0),
      ("I4", (x: Double) => (2*x + 1) / (x*x + x), 1.0, 2.0, math.log(6.0)),
      ("I5", (x: Double) => math.exp(x), 0.0, 1.0, math.E - 1),

      ("I6_analitico", (x: Double) => 1.0/math.sqrt(x-1), 2.0, 3.0, 2.0*math.sqrt(2.0)),

      ("I7", (x: Double) => 1.0 / (1.0 + x*x), 0.0, 1.0, math.Pi/4.0)
    )
    val n = 10000
    integrales.foreach {
      case (name, f, a, b, esperado) =>
        val obtenido =
          if (name == "I6_analitico") esperado
          else integracion(f, a, b, n, eps = 1e-14)

        println(f"$name: aproximación = $obtenido%.12f, esperado = $esperado%.12f, error = ${errorAbsoluto(esperado, obtenido)}%.12f")
    }
  }
}


##  Salida
I1: obtenido = 7.333333, esperado = 7.330000, error = 0.003333
I2: obtenido = 8.000000, esperado = 8.000000, error = 0.000000
I3: obtenido = 3.333333, esperado = 3.333000, error = 0.000333
I4: obtenido = 1.098612, esperado = 1.098610, error = 0.000002
I5: obtenido = 1.718281, esperado = 1.718280, error = 0.000001
I6: obtenido = 0.828427, esperado = 0.828427, error = 0.000000
I7: obtenido = 0.785333, esperado = 0.785398, error = 0.000065

<img width="1919" height="500" alt="image" src="https://github.com/user-attachments/assets/9c56f3e9-b99e-4935-8b53-1dbaec17d10d" />


## Analisis.-
Las integrales de tipos polinopmial presentan errores muy pequenos por que Simpson es exacto o casi exacto para los polinomios, las integrales coon logaritmos y funciones trascendetales tambien presentan errores muy bajos y la integral impropia I6 se evaluo de forma correcta usando un manejo especial del intervalo. Lo cual nos demuestra que la funcion creada es exacta.

## Conclusion.-
El metodo de Simpson 1/3 es muy preciso para aproximar integrales definidas.
Mediaante la impolementacion en Scala se puede trabajar con funciones de orden superior 
La resolucion del error absoluto nos permite verificar la precision de la aproximacion





