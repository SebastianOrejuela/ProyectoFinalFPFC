package object Opinion {
  import Comete._
  import common._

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

  // Dejo comentados los tipos de las personas 3 y 4 para que no salgan errores en otras partes
  // type WeightedGraph = (Int, Int) => Double
  // type SpecificWeightedGraph = (WeightedGraph, Int)
  // type FunctionUpdate = (SpecificBelief, SpecificWeightedGraph) => SpecificBelief
  // def showWeightedGraph(swg: SpecificWeightedGraph): IndexedSeq[IndexedSeq[Double]] = ???
  // def confBiasUpdate(sb: SpecificBelief, swg: SpecificWeightedGraph): SpecificBelief = ???
  // def simulate(fu: FunctionUpdate, swg: SpecificWeightedGraph, b0: SpecificBelief, t: Int): IndexedSeq[SpecificBelief] = ???
  // def rhoPar(alpha: Double, beta: Double): AgentsPolMeasure = ???
  // def confBiasUpdatePar(sb: SpecificBelief, swg: SpecificWeightedGraph): SpecificBelief = ???
}