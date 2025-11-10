import o1.Pos

import scala.util.Random
import scala.collection.mutable.Buffer
import o1.grid.*
import o1.grid.CompassDir.{East, North, South, West}

import scala.collection.mutable.ArrayBuffer


/**
 * Map of the world - randomly generated with the wave function collapse algorithm.
 * @param width width of the world
 * @param height height of the world
 */
class WaveFunctionCollapse(width: Int, height: Int) extends Grid[Square](width, height):
  //joo siis rehellisesti niin tää koko player toiminta perustuu vaaan maagisiin numeroihin
  //ja en oikeen jaksanut tehdä kaunista koodia niin tää on vähän spagettia :(
    
  var playerY = 64

  // Creates the elements of the map - used internally

  def initialElements =
    val allLocations = (0 until this.size).map( n => GridPos(n % this.width, n / this.width) )
    allLocations.map( loc => Square(this, loc) )

  def getPositions = this.getContents.map(_.map(_.location))

  override def swap(location1: GridPos, location2: GridPos): Unit =
      val temp = this(location1)
      this(location1) = this(location2)
      this(location2) = temp
      this(location1).location = location1
      this(location2).location = location2

  def slide(dir: CompassDir) =
    dir match {
        case CompassDir.North => this.getPositions.transpose.flatten.foreach(p => this.safeElementAt(p.neighbor(dir)).foreach(w => this.swap(w.location, p)))
        case CompassDir.East => this.allPositions.reverse.foreach(p => this.safeElementAt(p.neighbor(dir)).foreach(w => this.swap(w.location, p)))
        case CompassDir.South => this.getPositions.transpose.flatten.reverse.foreach(p => this.safeElementAt(p.neighbor(dir)).foreach(w => this.swap(w.location, p)))
        case CompassDir.West => this.allPositions.foreach(p => this.safeElementAt(p.neighbor(dir)).foreach(w => this.swap(w.location, p)))
    }

  def clearBorder(dir: CompassDir) =
    dir match {
        case CompassDir.West => this.getPositions.head.foreach(pos => {
            this.update(pos, Square(this, pos))
            this.safeElementAt(pos.neighbor(East)).foreach(_.updateNeighbors(CompassDir.West))
        })
        case CompassDir.South => this.getPositions.transpose.last.foreach(pos => {
            this.update(pos, Square(this, pos))
            this.safeElementAt(pos.neighbor(North)).foreach(_.updateNeighbors(CompassDir.South))
        })
        case CompassDir.East => this.getPositions.last.foreach(pos => {
            this.update(pos, Square(this, pos))
            this.safeElementAt(pos.neighbor(West)).foreach(_.updateNeighbors(CompassDir.East))
        })
        case CompassDir.North => this.getPositions.transpose.head.foreach(pos => {
            this.update(pos, Square(this, pos))
            this.safeElementAt(pos.neighbor(South)).foreach(_.updateNeighbors(CompassDir.North))
        })
    }

  /**
   * Selects the square with the smallest entropy and collapses it.
   */
  def collapseOne(): Option[Int] =
    val best  = this.allElements
      .filter(_.tile.isEmpty)
      .minByOption(_.entropy)


    best.map(_.collapse()).map(s => this.gridPosFlattened(s.location))

  /**
   * Returns a String representation of the map for rendering purposes.
   * @return a vector of strings representing the state of the grid
   */
  def renderableElements: Vector[String] =
    this.allElements.map(
      square => square.tile match
        case Some(tile) => tile
        case None => "00000000a"
    )

end WaveFunctionCollapse

/**
 * Helper class for storing where a square's neighbors are and which boundaries in this square are adjacent to boundaries in the other square.
 * @param mine my boundary index
 * @param dir compass direction where to find the neighboring square
 * @param theirs the other square's boundary index
 */

case class Neighbor(mine: Int, dir: CompassDir, theirs: Int)

/**
 * List of neighbors and boundary indices.
 */

val neighborBoundaries = Vector(
    Neighbor(0, West,  2),
    Neighbor(0, North, 6),
    Neighbor(1, North, 5),
    Neighbor(2, North, 4),
    Neighbor(2, East,  0),
    Neighbor(3, East,  7),
    Neighbor(4, East,  6),
    Neighbor(4, South, 2),
    Neighbor(5, South, 1),
    Neighbor(6, South, 0),
    Neighbor(6, West,  4),
    Neighbor(7, West,  3),
)


