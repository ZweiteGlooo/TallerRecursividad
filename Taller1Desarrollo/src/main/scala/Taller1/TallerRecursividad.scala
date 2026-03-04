package Taller1

object TallerRecursividad {
  def main(args: Array[String]): Unit = {
    println(TallerRecursividad.factorial(6))
    println(TallerRecursividad.sumatoria(10))
    println(TallerRecursividad.prod(6,4))
    println(TallerRecursividad.sumaNat(5,6))
    println(TallerRecursividad.dif(7,2))
  }


  def suc(n: Int): Int = {
    n + 1
  }

  def pred(n: Int): Int = {
    if (n == 0) 0 else n - 1
  }

  def potencia(x: Int, n: Int): Int = {
    if (n == 0) 1 else x * potencia(x, pred(n))
  }

  def factorial(n: Int): Int = {
    if (n == 0) 1 else n * factorial(pred(n))
  }

  def sumatoria(n: Int): Int = {
    if (n == 0) n else n + sumatoria(pred(n))
  }

  def sumaNat(x: Int, y: Int): Int = {
    if (x == 0) y else suc(sumaNat(pred(x), y))
  }

  def dif(x: Int, y: Int): Int = {
    if (x < y) 0
    else dif(pred(x),pred(y))
  }

  def prod(x: Int, y: Int): Int = {
    if (x == 0 || y == 0) 0
    else if (y == 1) x
    else sumaNat(x, prod(x, pred(y)))
  }
}
