import scala.swing.*
import scala.swing.event.*
import o1.*

import java.awt.Image
import java.io.File
import javax.imageio.ImageIO
import javax.swing.ImageIcon
import javax.swing.SwingUtilities
/**
 * A swing application that uses wave function collapse to randomly generate landmasses and water
 *
 * Art is by https://hellchains.itch.io/water-cliff-tileset
 */

object Main extends SimpleSwingApplication:

  val world = WaveFunctionCollapse(10, 10)

  def renderableElements : Vector[String] =
    world.allElements.map(
      square => square.tile match
        case Some(tile) => tile
        case None => "00000000a"
    )
  end renderableElements

  def top = new MainFrame {
    title = "Land and sea"
    val button = new Button {
      text = "New world"
    }

    //get all elements you want to render in the grid, they will appear in order from left to right one row at a time
    //this function should call another object that will draw its contents when called and will draw a new picture every time

    val grid = new GridPanel(10,10) {
      renderableElements
        .map(tile => new Label{icon = AllTiles.images(tile)})
        .foreach(contents += _)
    }

    contents = new BoxPanel(Orientation.Vertical) {
      contents += grid
      contents += button
      border = Swing.EmptyBorder(30, 30, 10, 30)
    }

    listenTo(button)

    reactions += {
      case ButtonClicked(b) =>
        //clears  the grid
        grid.contents.clear()
        //and re-renders new elements
        renderableElements
          .map(tile => new Label{icon = AllTiles.images(tile)})
          .foreach(grid.contents += _)
        grid.revalidate()
    }

  }
end Main