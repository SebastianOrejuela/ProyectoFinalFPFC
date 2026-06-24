import Opinion._

def i1(nags: Int): SpecificWeightedGraph = {
  ((i: Int, j: Int) =>
    if (i == j) 1.0
    else if (i < j) 1.0 / (j - i).toDouble
    else 0.0,
    nags)
}

def i2(nags: Int): SpecificWeightedGraph = {
  ((i: Int, j: Int) =>
    if (i == j) 1.0
    else if (i < j) (j - i).toDouble / nags.toDouble
    else (nags - (i - j)).toDouble / nags.toDouble,
    nags)
}

def uniformBelief(nags: Int): SpecificBelief = {
  Vector.tabulate(nags)((i: Int) => (i + 1).toDouble / nags.toDouble)
}

def midlyBelief(nags: Int): SpecificBelief = {
  val middle = nags / 2
  Vector.tabulate(nags)((i: Int) =>
    if (i < middle) math.max(0.25 - 0.01 * (middle - i - 1), 0)
    else math.min(0.75 + 0.01 * (i - middle), 1))
}

val sbu10 = uniformBelief(10)
val sbm10 = midlyBelief(10)

showWeightedGraph(i1(10))
showWeightedGraph(i2(10))

confBiasUpdate(sbu10, i1(10))
confBiasUpdate(sbm10, i1(10))
