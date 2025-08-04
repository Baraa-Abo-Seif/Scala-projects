import scala.collection.mutable.Map
import scala.util.matching.Regex

object Main {
  def factorial(i: Int): Int = {
    def fact(i: Int, factor: Int): Int = {
      if (i <= 1)
        factor
      else fact(i - 1, i * factor)
    }
    fact(i, 1)

  }

  def main(args: Array[String]): Unit = {

    val re = new Regex("Ahmad")

    val text = "Ahmad is a professor at UOP. UOP is a nice place for Ahmad and the students are " +
      "very polite! Ahmad respects the students"

    println(re.replaceFirstIn(text, "Rami"))



    val pattern = new Regex("c.t")

    val matches = pattern.findAllIn(text)

    matches.foreach(println)

      var map = Map("2"->6,"3"->5,"1"->2)
    map("2") = 5
    val num = 2

    num match {
      case 1 => "One"
      case 2 => print("Two")
      case 3 => "Three"
      case _ => "Other"
    }

    println(num)


    print(map)
  }
}
