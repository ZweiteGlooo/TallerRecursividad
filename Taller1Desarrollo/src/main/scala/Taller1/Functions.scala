package Taller1

import scala.math

class Functions {
  def main(args: Array[String]): Unit = {
    println(sumaNat(2, 1))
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
    if(x<y) 0
    else sumaNat(x,dif(x,pred(y)))
  }

  def prod(x: Int, y: Int): Int = {
    if (x==0 || y==0)0
    else if (y==1) x
    else sumaNat(x, prod(x, pred(y)))
  }
}
