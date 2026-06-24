package object Opinion {
  import Comete._
  import common._
  import scala.collection.parallel.CollectionConverters._

  type SpecificBelief = Vector[Double] //creencias de todos los agentes
  type GenericBeliefConf = Int => SpecificBelief //generador de creencias para n agentes
  type AgentsPolMeasure = (SpecificBelief, DistributionValues) => Double

  def rho(alpha: Double, beta: Double): AgentsPolMeasure = {
    (sb: SpecificBelief, d: DistributionValues) => { //función anónima que recibe las creencias y los valores de distribución
      val k = d.length
      val numAgentes = sb.length.toDouble

      val pi_b: Frequency = Vector.tabulate(k) { i => //vector de frecuencias pi
        val conteo = sb.count { b => //cuenta cuántos agentes caen en cada intervalo
          if (i == 0) {
            b >= 0.0 && b < d(1)/2.0 //primer intervalo
          } else if (i == k - 1) {
            b >= (d(k-2)+d(k-1))/2.0 && b <= 1.0 //último intervalo
          } else {
            b >= (d(i-1)+d(i))/2.0 && b < (d(i)+d(i+1))/2.0 //intervalos intermedios
          }
        }
        conteo / numAgentes //calcula la proporción para este intervalo respecto al total
      }

      val dist: Distribution = (pi_b, d) //crea la tupla de distribución empaquetando pi y d
      val medidaBase = rhoCMT_Gen(alpha, beta) //calcula la medida comete con los parametros dados

      normalizar(medidaBase)(dist) //aplica la normalización a la medida y la evalúa pasándole la distribución
    }
  }

  type WeightedGraph = (Int, Int) => Double
  type SpecificWeightedGraph = (WeightedGraph, Int)
  type GenericWeightedGraph = Int => SpecificWeightedGraph
  type FunctionUpdate = (SpecificBelief, SpecificWeightedGraph) => SpecificBelief

  def showWeightedGraph(swg: SpecificWeightedGraph): IndexedSeq[IndexedSeq[Double]] = {
    val (wg, n) = swg
    Vector.tabulate(n, n)((i, j) => wg(i, j))
  }

  def confBiasUpdate(sb: SpecificBelief, swg: SpecificWeightedGraph): SpecificBelief = {
    val (wg, n) = swg
    val numAgentes = math.min(sb.length, n)

    Vector.tabulate(numAgentes) { i =>
      val influenciadores = (0 until numAgentes).filter(j => wg(j, i) > 0.0)

      val cambio =
        if (influenciadores.isEmpty) 0.0
        else {
          val suma = influenciadores.map { j =>
            val beta = 1.0 - math.abs(sb(j) - sb(i))
            beta * wg(j, i) * (sb(j) - sb(i))
          }.sum

          suma / influenciadores.length.toDouble
        }

      sb(i) + cambio
    }
  }

  def simulate(fu: FunctionUpdate, swg: SpecificWeightedGraph, b0: SpecificBelief, t: Int): IndexedSeq[SpecificBelief] = {
    (1 to t).scanLeft(b0)((b, _) => fu(b, swg)).toIndexedSeq
  }

  def rhoPar(alpha: Double, beta: Double): AgentsPolMeasure = {
    (sb: SpecificBelief, d: DistributionValues) => {
      val k = d.length
      val numAgentes = sb.length.toDouble

      val pi_b: Frequency = (0 until k).par.map { i =>
        val conteo = sb.par.count { b =>
          if (i == 0) {
            b >= 0.0 && b < d(1) / 2.0
          } else if (i == k - 1) {
            b >= (d(k - 2) + d(k - 1)) / 2.0 && b <= 1.0
          } else {
            b >= (d(i - 1) + d(i)) / 2.0 && b < (d(i) + d(i + 1)) / 2.0
          }
        }
        conteo / numAgentes
      }.toVector

      val dist: Distribution = (pi_b, d)
      val medidaBase = rhoCMT_Gen(alpha, beta)

      normalizar(medidaBase)(dist)
    }
  }

  def confBiasUpdatePar(sb: SpecificBelief, swg: SpecificWeightedGraph): SpecificBelief = {
    val (wg, n) = swg
    val numAgentes = math.min(sb.length, n)

    (0 until numAgentes).par.map { i =>
      val influenciadores = (0 until numAgentes).filter(j => wg(j, i) > 0.0)

      val cambio =
        if (influenciadores.isEmpty) 0.0
        else {
          val suma = influenciadores.par.map { j =>
            val beta = 1.0 - math.abs(sb(j) - sb(i))
            beta * wg(j, i) * (sb(j) - sb(i))
          }.sum

          suma / influenciadores.length.toDouble
        }

      sb(i) + cambio
    }.toVector
  }
}
