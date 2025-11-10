import o1.CompassDir
import o1.grid.GridPos

import scala.collection.mutable
import scala.util.Random
import scala.collection.mutable.{ArrayBuffer, Buffer}

class Square(grid: WaveFunctionCollapse, var location: GridPos):
  var tile: Option[String] = None
  val boundary       = Buffer.fill[Option[Char]](8)(None)
  val plausibleTiles = ArrayBuffer[String]() ++ AllTiles.allStrings


  /**
    * Fixes a single element in the boundary and removes incompatible tiles.
    * @param placeOnBoundary index of the element on the boundary
    * @param value value to be set in the boundary
    */
  def fix(placeOnBoundary: Int, value: Char): Unit =
    plausibleTiles.filterInPlace(_.toCharArray.apply(placeOnBoundary) == value)
    boundary(placeOnBoundary) = Some(value)
  end fix

  def locationInGridFlattened = this.grid.gridPosFlattened(this.location)

  /**
   * Calculates the entropy of the tile, that is - the number of plausible tiles.
   * @return the number of plausible tiles
   */
  def entropy: Int = plausibleTiles.size

  /**
  * Selects a random tile from all plausible tiles. Updates neighboring tiles if necessary.
  */

  def collapse(): Square =
    val random = Random.shuffle(plausibleTiles)
    if random.nonEmpty then
      println(this.plausibleTiles)
      this.tile = Some(random.head)
      random.head.filter(s => s == '1' || s == '0' || s == '2').foldLeft(0)((prev, curr) => {
        this.boundary(prev) = Some(curr)
        //grid.neighbors(location, false).foreach(this.propagateChange(
        this.propagateChange(prev, curr)
        prev + 1
      })
    this


  /**
   * Propagates the change in this square's boundary to boundaries and plausible tiles of neighboring squares.
   * @param boundaryIndex index in this squares boundary
   * @param fixedValue the value to be set in the boundary
   */
  def propagateChange(boundaryIndex: Int, fixedValue: Char): Unit =
    neighborBoundaries.filter(_.mine == boundaryIndex)
        .foreach(neighbors => this.grid.safeElementAt(this.location.neighbor(neighbors.dir)).map(
          _.fix(neighbors.theirs, fixedValue)
        ))
  end propagateChange

  def updateNeighbors(dir: CompassDir): Unit =
    val boundaryIndeces = dir match {
      case CompassDir.North => Vector(0, 1, 2)
      case CompassDir.East => Vector(2, 3, 4)
      case CompassDir.South => Vector(4, 5, 6)
      case CompassDir.West => Vector(6 ,7 , 0)
    }

    boundaryIndeces.foreach(boundaryIndex => neighborBoundaries.filter(_.mine == boundaryIndex)
        .foreach(neighbors => this.grid.safeElementAt(this.location.neighbor(neighbors.dir)).map(
          _.fix(neighbors.theirs, this.tile.map(_.apply(boundaryIndex)).getOrElse('1'))
        )))

  override def toString = s"square\n$location\n$boundary\n$plausibleTiles\n----------"

end Square
