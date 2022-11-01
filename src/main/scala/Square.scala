import o1.grid.GridPos

import scala.collection.mutable.{ArrayBuffer, Buffer}

class Square(grid: WaveFunctionCollapse, val location: GridPos):
  var tile: Option[String] = None
  val boundary       = Buffer.fill[Option[Char]](8)(None)
  val plausibleTiles = ArrayBuffer[String]() ++ AllTiles.allStrings


  /**
    * Fixes a single element in the boundary and removes incompatible tiles. Updates neigboring tiles if they exist.
    * @param placeOnBoundary index of the element on the boundary
    * @param value value to be set in the boundary
    */
  def fix(placeOnBoundary: Int, value: Char): Unit =
    ???
  end fix

  /**
   * Calculates the entropy of the tile, that is - the number of plausible tiles.
   * @return the number of plausible tiles
   */
  def entropy: Int = plausibleTiles.size

  /**
  * Selects a random tile from all plausible tiles. Updates neighboring tiles if necessary.
  */
  def collapse(): Unit =
    ???
  end collapse

  /**
   * Propagates the change in this square's boundary to boundaries and plausible tiles of neighboring squares.
   * @param boundaryIndex index in this squares boundary
   * @param fixedValue the value to be set in the boundary
   */
  def propagateChange(boundaryIndex: Int, fixedValue: Char): Unit =
    ???
  end propagateChange

end Square
