import scala.util.Random

@main
def main(): Unit = {

  /**
   * Generate the UNO deck of 108 cards.
   * @return deck: List[String]
   */

  def buildDeck(): List[String] = {
    var deck: List[String] = List.empty[String]
    val colours: List[String] = List("Red", "Green", "Yellow", "Blue")
    val values: List[Any] = List(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, "Draw Two", "Skip", "Reverse")
    val wilds: List[String] = List("Wild", "Wild Draw Four")

    for (colour <- colours) {
      for (value <- values) {
        val cardVal: String = s"$colour $value"
        deck = cardVal :: deck
        if (value != 0) {
          deck = cardVal :: deck
        }
      }
    }

    for (_ <- 1 to 4) {
      deck = wilds(0) :: deck
      deck = wilds(1) :: deck
    }

    deck
  }

  /**
   * Shuffles a list of items passed into it.
   * @param deck: List[String]
   * @return deck: List[String]
   */
  def shuffleDeck(deck: List[String]): List[String] = {
    val random: Random = new Random()
    var shuffledDeck: List[String] = deck

    for (cardPos <- deck.indices) {
      val randPos: Int = random.nextInt(deck.length)
      shuffledDeck = shuffledDeck.updated(cardPos, deck(randPos))
      shuffledDeck = shuffledDeck.updated(randPos, deck(cardPos))
    }

    shuffledDeck
  }

  /**
   * Draw card function that draws a specified number of cards off the top of the deck.
   * @param numCards: Int
   * @param unoDeck: List[String]
   * @return cardsDrawn: List[String]
   */
  def drawCards(numCards: Int, unoDeck: List[String]): List[String] = {
    var cardsDrawn: List[String] = List.empty[String]

    for (_ <- 1 to numCards) {
      val drawnCard: String = unoDeck.head
      cardsDrawn = drawnCard :: cardsDrawn
      cardsDrawn = cardsDrawn.reverse
    }

    cardsDrawn
  }

  /**
   * Print formatted list of player's hand.
   * @param player: Int
   * @param playerHand: List[String]
   */
  def showHand(player: Int, playerHand: List[String]): Unit = {
    println(s"Player ${player + 1}'s Turn")
    println("Your Hand")
    println("------------------")
    for ((card, index) <- playerHand.zipWithIndex) {
      println(s"${index + 1}) $card")
    }
    println()
  }

  /**
   * Check whether a player is able to play a card or not.
   * @param colour: String
   * @param value: String
   * @param playerHand: List[String]
   * @return Boolean
   */
  def canPlay(colour: String, value: String, playerHand: List[String]): Boolean = {
    playerHand.exists { card =>
      card.contains("Wild") || card.contains(colour) || card.contains(value)
    }
  }

  var unoDeck: List[String] = buildDeck()
  unoDeck = shuffleDeck(unoDeck)
  unoDeck = shuffleDeck(unoDeck)
  var discards: List[String] = List(unoDeck.head)
  unoDeck = unoDeck.tail

  var players: List[List[String]] = List.empty[List[String]]
  val colours: List[String] = List("Red", "Green", "Yellow", "Blue")
  var numPlayers: Int = scala.io.StdIn.readLine("How many players? ").toInt

  while (numPlayers < 2 || numPlayers > 4) {
    numPlayers = scala.io.StdIn.readLine("Invalid. Please enter a number between 2-4. How many players? ").toInt
  }

  for (_ <- 1 to numPlayers) {
    players = drawCards(5, unoDeck) :: players
  }

  var playerTurn: Int = 0
  var playDirection: Int = 1
  var playing: Boolean = true
  var winner: String = ""

  val splitCard: Array[String] = discards.head.split(" ", 2)
  var currentColour: String = splitCard(0)
  var cardVal: String = ""

  if (currentColour != "Wild") {
    cardVal = splitCard(1)
  } else {
    cardVal = "Any"
  }

  while (playing) {
    showHand(playerTurn, players(playerTurn))
    println(s"Card on top of discard pile: ${discards.last}")

    if (canPlay(currentColour, cardVal, players(playerTurn))) {
      var cardChosen: Int = scala.io.StdIn.readLine("Which card do you want toplay? ").toInt

      while (!canPlay(currentColour, cardVal, List(players(playerTurn)(cardChosen - 1)))) {
        cardChosen = scala.io.StdIn.readLine("Not a valid card. Which card do you want to play? ").toInt
      }

      println(s"You played ${players(playerTurn)(cardChosen - 1)}")
      discards = players(playerTurn)(cardChosen - 1) :: discards
      players = players.updated(playerTurn, players(playerTurn).patch(cardChosen - 1, Nil, 1))

      if (players(playerTurn).isEmpty) {
        playing = false
        winner = s"Player ${playerTurn + 1}"
      } else {
        val splitCard: Array[String] = discards.head.split(" ", 2)
        currentColour = splitCard(0)

        if (splitCard.length == 1) {
          cardVal = "Any"
        } else {
          cardVal = splitCard(1)
        }

        if (currentColour == "Wild") {
          for ((colour, index) <- colours.zipWithIndex) {
            println(s"${index + 1}) $colour")
          }

          var newColour: Int = scala.io.StdIn.readLine("What colour would you like to choose? ").toInt

          while (newColour < 1 || newColour > 4) {
            newColour = scala.io.StdIn.readLine("Invalid option. What colour would you like to choose? ").toInt
          }

          currentColour = colours(newColour - 1)
        }

        cardVal match {
          case "Reverse" =>
            playDirection *= -1
          case "Skip" =>
            playerTurn += playDirection

            if (playerTurn >= numPlayers) {
              playerTurn = 0
            } else if (playerTurn < 0) {
              playerTurn = numPlayers - 1
            }
          case "Draw Two" =>
            var playerDraw: Int = playerTurn + playDirection

            if (playerDraw == numPlayers) {
              playerDraw = 0
            } else if (playerDraw < 0) {
              playerDraw = numPlayers - 1
            }

            players = players.updated(playerDraw, players(playerDraw) ::: drawCards(2, unoDeck))
          case "Draw Four" =>
            var playerDraw: Int = playerTurn + playDirection

            if (playerDraw == numPlayers) {
              playerDraw = 0
            } else if (playerDraw < 0) {
              playerDraw = numPlayers - 1
            }

            players = players.updated(playerDraw, players(playerDraw) ::: drawCards(4, unoDeck))
          case _ =>
        }

        println()
      }
    } else {
      println("You can't play. You have to draw a card.")
      players = players.updated(playerTurn, players(playerTurn) ::: drawCards(1, unoDeck))
    }

    playerTurn += playDirection

    if (playerTurn >= numPlayers) {
      playerTurn = 0
    } else if (playerTurn < 0) {
      playerTurn = numPlayers - 1
    }
  }

  println("Game Over")
  println(s"$winner is the Winner!")}