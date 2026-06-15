package object Comete {
  type DistributionValues = Vector[Double] //valores de la distribución
  type Frequency = Vector[Double] //frecuencia de cada valor de la distribución (cantidad de personas que votaron por yi/total de la población
  type Distribution = (Frequency, DistributionValues) //Distribucion (pi,dv) donde pi es la frecuencia de cada valor dv
  type MedidaPol = Distribution => Double

  def min_p(f: Double => Double, min: Double, max: Double, prec: Double): Double = {
    if (max-min<prec){
      (min + max)/2.0
    } else {
      val m1= min +(max-min)/3.0 //primer tercio del intervalo [Min, Max
      val m2 = max -(max-min)/3.0 //segundo tercio del intervalo [Min, Max]
      if (f(m1)< f(m2)){ //si el valor de la función en m1 es menor que el valor de la función en m2, entonces el mínimo se encuentra en el intervalo [min, m2]
        min_p(f,min,m2,prec) //se llama recursivamente a la función en ese caso
      }
      else min_p(f, m1, max, prec) //en caso contrario, el mínimo se encuentra en el intervalo [m1, max], por lo que se llama recursivamente a la función en ese intervalo
    }
  }

  def rhoCMT_Gen(alpha: Double, beta: Double): MedidaPol = {
    (dist: Distribution) => {  //función anónima que toma una distribución y devuelve un Double, que es el resultado de la medida de polarización para esa distribución
      val (pi,dv) = dist //reconocimiento de patrones, desempaqueta la tupla

      def rhoAux(p: Double): Double ={ //función anidada
      pi.zip(dv) //empareja cada frecuencia con su valor correspondiente, creando una secuencia de tuplas (piI, dvI)
      .map{ case (piI, dvI) => //reconocimiento de patrones para desempaquetar cada tupla en piI y dvI
        math.pow(piI, alpha)*math.pow(math.abs(dvI-p), beta)
      }
      .sum}
      val pMin=min_p(rhoAux,0.0,1.0, 0.0001)
      rhoAux(pMin)
    }
  }

  def normalizar(m: MedidaPol): MedidaPol = {
    (dist: Distribution) => {
      val(_, dv) = dist //reconocimiento de patrones para desempaquetar la tupla

      val worstCaseFreq: Frequency = //vector de tipo Frequency
        Vector.tabulate(dv.length)(i => //tabulate genera un vector de longitud dv.length (longitud del vector de valores de la distribución), donde cada elemento se calcula usando la función proporcionada
        if (i==0 || i== dv.length - 1) 0.5 else 0.0) //peor caso posible: 50% en el 0.0 y 50% en el 1.0, y 0% en el resto de los valores

      val worstCase: Distribution = (worstCaseFreq, dv) //crea la distribución del peor caso

      m(dist)/m(worstCase) //normalización
    }
  }

}
