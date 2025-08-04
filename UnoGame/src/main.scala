[4:19 PM] براء مهند درويش ابو سيف
class UnoGame {
  private var players: List[String] = List("Player 1", "Player 2")
  private var currentPlayer: String = scala.util.Random.shuffle(players).head
  private var deck: List[(Option[String], String)] = createDeck()
  private var discardPile: List[(Option[String], String)] = List(drawCard())
  private var playersHands: Map[String, List[(Option[String], String)]] =
    players.map(player => player -> List.fill(7)(drawCard())).toMap
  private var skipTurn: Boolean = false
  private var reverseOrder: Boolean = false
  private def createDeck(): List[(Option[String], String)] = {
    val colors: List[String] = List("Red", "Blue", "Green", "Yellow")
    val numbers: List[String] = (1 to 9).map(_.toString).toList ++ List("Skip", "Reverse", "Draw Two")
    val specialCards: List[String] = List("Wild", "Wild Draw Four")
    val initialDeck: List[(Option[String], String)] =
      for {
        color <- colors
        number <- numbers
      } yield (Some(color), number)
    val shuffledDeck = scala.util.Random.shuffle(initialDeck ++ specialCards.map(card => (None, card)))
    shuffledDeck
  }

  private def drawCard(): (Option[String], String) = {
    if (deck.isEmpty) shuffleDiscardPile()
    val card = deck.head
    deck = deck.tail
    card
  }
  private def shuffleDiscardPile(): Unit = {
    val topCard = discardPile.last
    discardPile = discardPile.init
    scala.util.Random.shuffle(discardPile)
    deck ++= discardPile
    discardPile = List(topCard)
  }
  def displayGameState(): Unit = {
    println(s"Current player: $currentPlayer")
    println(s"Top card: ${discardPile.last}")
    println(s"${currentPlayer}'s hand: ${scala.util.Random.shuffle(playersHands(currentPlayer))}")
  }
  private def isValidMove(playedCard: (Option[String], String)): Boolean = {
    val topCard = discardPile.last
    playedCard._1 == topCard._1 || playedCard._2 == topCard._2 || playedCard._2 == "Wild" || playedCard._2 == "Wild Draw Four"
  }
  def playTurn(cardIndex: Int, chosenColor: Option[String] = None): Unit = {
    if (skipTurn) {
      skipTurn = false
      reverseOrder = false
      nextPlayer()
      return
    }
    var hand = scala.util.Random.shuffle(playersHands(currentPlayer))
    if (cardIndex == -1) {
      val drawnCard = drawCard()
      hand = hand :+ drawnCard
      playersHands += (currentPlayer -> scala.util.Random.shuffle(hand))
      println(s"$currentPlayer drew a card: $drawnCard")
      nextPlayer()
    } else if (cardIndex >= 0 && cardIndex < hand.length) {
      val playedCard = hand(cardIndex)
      if (isValidMove(playedCard)) {
        playersHands = playersHands + (currentPlayer -> scala.util.Random.shuffle(hand.patch(cardIndex, Nil, 1)))
        if (playedCard._2 == "Wild" || playedCard._2 == "Wild Draw Four") {
          val (color, card) = chosenColor match {
            case Some(c) => (Some(c), playedCard._2)
            case None =>
              println("Choose a color for the Wild card:")
              val inputColor = scala.io.StdIn.readLine().capitalize
              val validColors = List("Red", "Blue", "Green", "Yellow")
              val chosenColor = Stream.continually {
                println("Invalid color. Choose a valid color (Red, Blue, Green, Yellow):")
                scala.io.StdIn.readLine().capitalize
              } find validColors.contains
              (Some(chosenColor.get), playedCard._2)
          }
          println(s"$currentPlayer played $card and chose $color as the color.")
          discardPile :+= (color, card)
          if (playedCard._2 == "Wild Draw Four") {
            val nextPlayer = getNextPlayer()
            playersHands = playersHands + (nextPlayer -> (scala.util.Random.shuffle(playersHands(nextPlayer)) ::: List.fill(4)(drawCard())))
            this.nextPlayer()
          }
        } else {
          discardPile :+= playedCard
          if (playedCard._2 == "Draw Two") {
            val nextPlayer = getNextPlayer()
            playersHands = playersHands + (nextPlayer -> (scala.util.Random.shuffle(playersHands(nextPlayer)) ::: List.fill(2)(drawCard())))
            this.nextPlayer()
          } else if (playedCard._2 == "Skip") {
            skipTurn = true
          } else if (playedCard._2 == "Reverse") {
            reverseOrder = true
          }
          nextPlayer()
        }
      } else {
        println("Invalid move. Try again.")
      }
    } else {
      println("Invalid input. Try again.")
    }
  }
  private def getNextPlayer(): String = {
    val currentIndex = players.indexOf(currentPlayer)
    val nextIndex = (currentIndex + 1) % players.length
    players(nextIndex)
  }
  private def nextPlayer(): Unit = {
    if (reverseOrder) players = players.reverse
    else currentPlayer = getNextPlayer()
  }
  def isWinner: Boolean = playersHands.values.exists(_.isEmpty)
}
object UnoGame {
  def main(args: Array[String]): Unit = {
    val unoGame = new UnoGame()
    while (!unoGame.isWinner) {
      unoGame.displayGameState()
      println("Enter the index of the card you want to play, or enter -1 to draw a card: ")
      try {
        val userInput = scala.io.StdIn.readInt()
        unoGame.playTurn(userInput)
      } catch {
        case _: NumberFormatException => println("Invalid input. Enter a valid number.")
      }
    }
    println(s"Congratulations! ${unoGame.currentPlayer} is the winner!")
  }
}
 