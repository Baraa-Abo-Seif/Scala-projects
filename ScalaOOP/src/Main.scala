import scala.io.StdIn._
 object Main {
  def main(args: Array[String]): Unit = {
    println("ent person floor")
    var person=readInt()
    println("ent elevator floor")
    var elevator=readInt()

      if (person > 0 && elevator > 0 && person < 3 && elevator < 3)
        if (person == elevator) {
          //if person equal elevator
          println("open door elevator")
          println("person entered elevator")
          println("close door elevator")
          if (elevator == 2)
          //if elevotor floor tow
            println("down elevator")
          else {
            //if elevator floor own
            println("Up elevator")
          }
        }
        else if (person > elevator)
          //if evleatoe lesa than preson
          println("Up elevator")
          println("open door elevator")
          println("person entered elevator")
          println("close door elevator")
        else {
          //if  lesa preson than evleatoe
          println("down elevator")
          println("open door elevator")
          println("person entered elevator")
          println("close door elevator")
        }
      if (person > 0 && elevator > 0 && person < 3 && elevator < 3) {



      }
      else {
        println("this floor Under future construction :)")
      }
    var tamp=elevator
    var cont=0
    while (elevator!=0) {
      // Check if the elevator floor is within the valid range (1 to 2)

      if (elevator<3&&elevator>0){
      if (tamp>elevator) {
        println("down elevator ")
      } else if (tamp<elevator){
        println("up elevator")
      }
      tamp=elevator}
      else {
        println("this floor Under future construction :)")
      }
      println("if you end the elevator please ent 0 to exits")
      println("ent elevator floor")
      elevator = readInt()
      cont+=1
      if (cont==3) {
        println("stoop play please")
      }
      if (cont==5) {
        println("***** stoop play -_- ):****")
      }
      if(cont==9)
        println("elevator is broken")
        elevator=0


    }
    println("open door elevator")
    println("person exits elevator")
    println("close door elevator")
   }
  }

