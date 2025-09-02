package housemoran.tech

import housemoran.tech.models.Employee

class DecicionTree {

  def predict(employee: Employee): String = {
    ""
  }
}

object DecicionTree {
  def train(x: Vector[Vector[String]], y: Vector[String]): Unit = {
    val tree =
  }

  def buildTree(x: Vector[Vector[String]], y: Vector[String], availableFeatures: Vector[Int]): String = {
    val label_count = y.distinct.map(label => y.count(meh => meh.equals(label)))
    val total = y.length

    val entropy: Vector[Int] => Float = (p: Vector[Int]) => {
      p.map(f => f.toFloat).reduce((acc, d) => acc - ((d / total) * math.log(d / total)).toFloat)
    }

    val gain = (feature: Int) => {
      val col_vec = x.map(feature_vec => feature_vec(feature))
      val col_values = col_vec.distinct
      val y_values = y.distinct
      val gain_matrix = Array.ofDim[Int](col_values.length, y_values.length) // Built up Gain matrix below...
      col_values.indices.foreach(i => {
        val value = col_values(i)
        col_vec.indices
          .filter(j => col_vec(i).equals(value))
          .foreach(j => {
            val col = y_values.indexOf(y(j))
            gain_matrix(i)(col) += 1
          })
      })
      col_values.indices.foldLeft(0.0f)((acc, d) => acc + (gain_matrix(d).sum/total)*entropy(gain_matrix(d).toVector))
    }

    val info_main = entropy(label_count)
    val info_features = availableFeatures.indices.map(feature => feature -> (info_main - gain(feature))).toMap.max



  }

}