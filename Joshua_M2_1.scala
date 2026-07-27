import scala.io.Source

object StudentPerformanceAnalysis extends App {

  val resourcePath = "/student_performance.csv"
  val stream = getClass.getResourceAsStream(resourcePath)

  if (stream == null) {
    println(s"Error: File '$resourcePath' not found in resources folder!")
    sys.exit(1)
  }

  val file = Source.fromInputStream(stream)

  // Parsing Column 0 (Hours Studied) and Column 5 (Performance Index)
  val data = file.getLines().drop(1).flatMap { line =>
    val cols = line.split(",", -1).map(_.trim)
    if (cols.length > 5) {
      for {
        x <- cols(0).toDoubleOption // Column 0: Hours Studied
        y <- cols(5).toDoubleOption // Column 5: Performance Index (0 - 100)
      } yield (x, y)
    } else None
  }.toList

  file.close()

  if (data.length < 3) {
    println("Error: Not enough valid numeric rows found to compute correlation.")
    sys.exit(1)
  }

  val (x, y) = data.unzip
  val n = x.length.toDouble

  // Means
  val meanX = x.sum / n
  val meanY = y.sum / n

  // Pearson correlation numerator and denominator
  val num = x.zip(y).map { case (xi, yi) => (xi - meanX) * (yi - meanY) }.sum
  val den = math.sqrt(
    x.map(xi => math.pow(xi - meanX, 2)).sum *
      y.map(yi => math.pow(yi - meanY, 2)).sum
  )

  val r = if (den == 0.0) 0.0 else num / den

  // Relationship Interpretation
  val relation = if (r > 0.7) "Strong Positive"
  else if (r > 0.3) "Moderate Positive"
  else if (r > 0.0) "Weak Positive"
  else if (r < -0.7) "Strong Negative"
  else if (r < -0.3) "Moderate Negative"
  else "Weak Negative"

  // t-test for significance
  val df = n - 2.0
  val tStat = if (math.abs(r) == 1.0) Double.PositiveInfinity
  else r * math.sqrt(df / (1.0 - math.pow(r, 2)))

  // Critical value check (|t| > 1.96 for alpha = 0.05 when N > 100)
  val isSignificant = math.abs(tStat) > 1.96

  // Formatted Output
  println("==================================================")
  println("   STUDENT PERFORMANCE: HOURS STUDIED vs. INDEX   ")
  println("==================================================")
  println(f"Dataset Size             : ${n.toInt}%d records")
  println(f"Pearson Correlation (r)  : $r%.4f ($relation)")
  println(f"t-Statistic              : $tStat%.4f")
  println(f"Significant (α = 0.05)   : $isSignificant")
}