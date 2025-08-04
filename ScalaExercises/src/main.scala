object Main {
  def main(args: Array[String]): Unit = {
    val building = new Building(numOfElevators = 2)
    building.requestElevator(10, 4)
    building.requestElevator(2,2)
    building.requestElevator(3,4)
    println(building.elevatorInfo())
    building.moveAndRemovePassengers(0, 5, 3)
    println("*"*80)
    println(building.elevatorInfo())

  }
}

class Building(val numOfFloors: Int = 5, val numOfElevators: Int = 2) {

  private val elevators: Array[Elevator] = Array.fill(numOfElevators)(new Elevator(building = this))

  def requestElevator(numberOfPassengers: Int, requestedFloor: Int): String = {
    // Choose the elevator with the shortest distance to the requested floor
    val selectedElevator = elevators.minBy(elevator => Math.abs(elevator.currentFloor - requestedFloor))

    // Move the elevator to the requested floor
    val moveToResult = selectedElevator.moveTo(requestedFloor)

    if (moveToResult == "Success") {
      // Add passengers to the selected elevator
      val addPassengersResult = selectedElevator.addPassengers(numberOfPassengers)
      if (addPassengersResult == "Success")
        "Success"
      else
        "Invalid"
    } else {
      "Invalid"
    }

  }

  def moveAndRemovePassengers(elevatorIndex: Int, newFloor: Int, outPassengers: Int): String = {
    if (elevatorIndex >= 0 && elevatorIndex < numOfElevators) {
      val selectedElevator = elevators(elevatorIndex)
      val moveToResult = selectedElevator.moveTo(newFloor)

      if (moveToResult == "Success") {
        val removePassengersResult = selectedElevator.removePassengers(outPassengers)
        if (removePassengersResult == "Success")
          "Success"
        else
          "Invalid"
      } else {
        "Invalid"
      }
    } else {
      "Invalid"
    }
  }

  def elevatorInfo(): String = {
    val elevatorInfoList = for {
      (elevator, index) <- elevators.zipWithIndex
    } yield s"Elevator $index - ${elevator.info()}"

    elevatorInfoList.mkString("\n")
  }
}

class Elevator(var currentFloor : Int = 1,private var building: Building = new Building()) {
  private val maxNumberOfPassengers: Int = 12
  private var numberOfPassengers: Int = 0

  def moveTo(newFloor: Int): String = {
    if (newFloor >= 1 && newFloor <= building.numOfFloors) {
      currentFloor = newFloor
      "Success"
    }
    else
      "Invalid"
  }

  def addPassengers(newPassengers: Int): String = {
    if ((newPassengers + numberOfPassengers) <= maxNumberOfPassengers) {
      numberOfPassengers += newPassengers
      "Success"
    }
    else
      "Invalid"
  }

  def removePassengers(outPassengers: Int): String={
    if(outPassengers > 0 && outPassengers <= numberOfPassengers) {
      numberOfPassengers -= outPassengers
      "Success"
    }
    else
      "Invalid"
  }

  def info(): String = {
    "Floor = "+currentFloor+"\nPassengers = "+numberOfPassengers
  }
}
