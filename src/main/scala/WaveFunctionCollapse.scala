import scala.util.Random
import scala.collection.mutable.Buffer
import o1.grid.*
import o1.grid.CompassDir.{North, West, South, East}

class WaveFunctionCollapse(width: Int, height: Int) extends Grid[Square](width, height):

  def initialElements =
    val allLocations = (0 until this.size).map( n => GridPos(n % this.width, n / this.width) )
    allLocations.map( loc => Square(this, loc) )

end WaveFunctionCollapse


class Square(grid: WaveFunctionCollapse, location: GridPos):
  var tile: Option[String] = None
  val plausibleTiles       = collection.mutable.Buffer[String]() ++ AllTiles.allStrings

  // Add new methods here - we will discuss these during lecture


