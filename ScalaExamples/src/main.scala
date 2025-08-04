import scala.util.matching.Regex

@main
def main(): Unit = {
  //Paragraph created by ChatGPT
  val text = "HelloooWorld! Welcome to the exciting realm of endless " +
    "possibilities. Is this his 100, 1000, or 10000? It's a numerical " +
    "conundrum that piques curiosity. Let's delve deeper into the realm " +
    "of numbers and explore their fascinating significance. On the " +
    "horizon lies a date that holds promise and anticipation: 12-31-2023." +
    " As this day approaches, embrace the spirit of determination and " +
    "unwavering commitment. Give100% in every venture you embark upon, " +
    "for it is through wholehearted dedication that we unlock our true " +
    "potential and achieve remarkable feats. Remember, the world eagerly " +
    "awaits your contributions, so seize the moment and make your mark. " +
    "Embrace the power of these words and let them guide you on your " +
    "journey towards success and fulfillment. "
  val pattern1 = "\\W".r//non-word character

  val pattern2 = "\\w".r//word character or number

  val pattern3 = "\\d+".r//number

  val pattern4 = "\\w+".r//word

  val pattern5 = "[Hh]ello".r//Hello or hello

  val pattern6 = """[aeiou]""".r//cractar a e i o u

  val pattern7 = """(\d{2})-(\d{2})-(\d{4})""".r//NN-NN-NNNN

  val pattern8 = "\\d{3,4}".r//sequence (0-9) expected to occur between 3 and 4

  val pattern9 = "Is".r//find Is

  val pattern10 = "lo+".r//find loo or looo or loooo ...

  //-----------------------------------------------------------------------------
  val matches = pattern1.findFirstIn(text)
  matches.foreach(println)

  val matches2 = pattern2.findFirstIn(text)
  matches2.foreach(println)

  val matches3 = pattern3.findFirstIn(text)
  matches3.foreach(println)

  val matches4 = pattern4.findFirstIn(text)
  matches4.foreach(println)

  val matches5 = pattern5.findFirstIn(text)
  matches5.foreach(println)

  val matches6 = pattern6.findFirstIn(text)
  matches6.foreach(println)

  val matches7 = pattern7.findFirstIn(text)
  matches7.foreach(println)

  val matches8 = pattern8.findFirstIn(text)
  matches8.foreach(print)

  val matches9 = pattern9.findFirstIn(text)
  matches9.foreach(println)

  val matches10 = pattern10.findFirstIn(text)
  matches10.foreach(println)








}