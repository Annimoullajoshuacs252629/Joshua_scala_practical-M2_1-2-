object MovingAverageUtils {
def calculateSMA(prices: List[Double], k: Int): List[Option[Double]] = {
    if (k <= 0 || prices.length < k) List.fill(prices.length)(None)
    else {
      val padding = List.fill(k - 1)(None)
      val sma = prices.sliding(k).map(win => Some(win.sum / k.toDouble)).toList
      padding ++ sma
    }
  }

   def calculateWMA(prices: List[Double], k: Int): List[Option[Double]] = {
    if (k <= 0 || prices.length < k) List.fill(prices.length)(None)
    else {
      val weights = (1 to k).toList
      val weightSum = weights.sum.toDouble
      val padding = List.fill(k - 1)(None)

      val wma = prices.sliding(k).map { win =>
        val weightedSum = win.zip(weights).map { case (p, w) => p * w }.sum
        Some(weightedSum / weightSum)
      }.toList

      padding ++ wma
    }
  }

 def calculateEMA(prices: List[Double], k: Int): List[Option[Double]] = {
    if (k <= 0 || prices.length < k) List.fill(prices.length)(None)
    else {
      val alpha = 2.0 / (k + 1.0)
      val initialSMA = prices.take(k).sum / k.toDouble
      val padding = List.fill(k - 1)(None)

      // Use scanLeft across remaining data using previous EMA value
      val emaList = prices.drop(k).scanLeft(initialSMA) { (prevEma, price) =>
        (price * alpha) + (prevEma * (1.0 - alpha))
      }.map(Some(_))

      padding ++ emaList
    }
  }
}

object TestApp extends App {
  val data = List(20.0, 22.0, 24.0, 21.0, 23.0, 25.0, 28.0, 26.0)
  val window = 3

  val sma = MovingAverageUtils.calculateSMA(data, window)
  val wma = MovingAverageUtils.calculateWMA(data, window)
  val ema = MovingAverageUtils.calculateEMA(data, window)

  println(f"${"Index"}%-5s | ${"Value"}%-6s | ${"SMA(3)"}%-8s | ${"WMA(3)"}%-8s | ${"EMA(3)"}%-8s")
  println("-" * 45)
  data.indices.foreach { i =>
    val sStr = sma(i).map(v => f"$v%6.2f").getOrElse("   N/A")
    val wStr = wma(i).map(v => f"$v%6.2f").getOrElse("   N/A")
    val eStr = ema(i).map(v => f"$v%6.2f").getOrElse("   N/A")
    println(f"$i%-5d | ${data(i)}%6.2f | $sStr%-8s | $wStr%-8s | $eStr%-8s")
  }
}