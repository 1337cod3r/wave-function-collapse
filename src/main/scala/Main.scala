import scala.swing.*
import scala.swing.event.*
import o1.*
import o1.grid.CompassDir

import java.awt
import java.awt.event.{KeyAdapter, KeyEvent}
import java.awt.{AlphaComposite, BasicStroke, Color, Image}
import java.io.File
import javax.imageio.ImageIO
import javax.swing.{AbstractAction, ImageIcon, JComponent, JLayeredPane, KeyStroke, SwingUtilities}


class Dir(var direction: CompassDir, var changed: Boolean)
/**
 * A swing application that uses wave function collapse to randomly generate landmasses and water
 *
 * Art is by https://hellchains.itch.io/water-cliff-tileset
 * 
 * 
 * Tosiaan niin tää toimii sillee et se generoi äärettömän kartan siihen suuntan joka on valittu.
 * Suuntaa pystyy vaihtaa käyttämällä a ja d näppäimiä. KOSKA ei piirretty joka ikistä mahdollista 
 * jalkakäytävä tilea niin joskus on mahdollista että ohjelma bugii koska se generoi puoleksi semmosen
 * kartan joka vaatisi semmosta ruutua jota ei olla tehty. Se tapahtuu suht harvoin ja pelkästään
 * jos niitä jalkakäytävä kulma ja reuna osia tulee peräkkäin tietyllä tavalla
 */


object Main extends SimpleSwingApplication:

  //BECAUSE IMAGES ARE 64X64 ITS 640*10!!!
  val gridSizeX = 12
  val gridSizeY = 12
  val boundariesX = 64 * gridSizeX
  val boundariesY = 64 * gridSizeY
  // Contructs a new world
  var world = WaveFunctionCollapse(gridSizeX, gridSizeY)

  // Replaces the world (used by the UI when a button is pressed)
  def newWorld() =
    world = WaveFunctionCollapse(gridSizeX, gridSizeY)


  // Construsts the main window
  def top = new MainFrame {
    title = "Hiljainen Pikku Kaupunki"

    // Button for restarting the algorithm and clearing the window
    val button = new Button {
      text = "Uus maiilma"
    }



    /**
     * Collapses a single tile and redraws the grid.
     */
    val dir = Dir(CompassDir.East, false)
    def update() =
      redrawGrid(world.collapseOne())

    // Collapse one tile in every 0.1 seconds.
    javax.swing.Timer(0, e => update()).start()
    val timer = javax.swing.Timer(1, e => move(dir))
    timer.setInitialDelay(3000)
    timer.start()

    //gets all elements we want to render and places them in a grid. They will appear in order from left to right one row at a time

    val grid = new GridPanel(gridSizeY, gridSizeX) {
      world.renderableElements
        .map(tile => new Label{icon = AllTiles.images(tile)})
        .foreach(contents += _)
    }




    // places the grid and the button inside the MainFrame on top of each other
    val layered = new Component {
      preferredSize = new Dimension(boundariesX, boundariesY)
      override lazy val peer: JLayeredPane = JLayeredPane()
      peer.add(grid.peer)
      //peer.moveToFront(character.peer)
      grid.peer.setBounds(0, 0, boundariesX, boundariesY)
    }
    val window = new ScrollPane(grid) {
        horizontalScrollBarPolicy = ScrollPane.BarPolicy.Never
        verticalScrollBarPolicy = ScrollPane.BarPolicy.Never
        preferredSize = new Dimension(640, 640)
        maximumSize = preferredSize
        minimumSize = preferredSize
        this.peer.getViewport.setViewPosition(java.awt.Point(64,64))
    }

    val mainPanel = new BoxPanel(Orientation.Vertical) {
      contents += window
      contents += button
      border = Swing.EmptyBorder(30, 30, 10, 30)
    }


    /**
     * Redraws the while grid by rebuilding the whole interface. The approach is ineffective and is only used here to keep the example simple.
     */
    def redrawGrid(location: Option[Int]) =
      //location corresponds to which element in array of all images this square is
      location.foreach(idx => {
        grid.contents(idx) =  new Label{
        icon = AllTiles.images(world.renderableElements(idx))
          }})
      grid.revalidate()


    val im = grid.peer.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW)
    val am = grid.peer.getActionMap

    var longitudeCount = 0
    var latitudeCount = 0

    def move(dir: Dir) =
      if dir.changed then
        //window.peer.getViewport.setViewPosition(new Point(64, 64))
        //count = 0
        dir.changed = false
      dir.direction match {
        case CompassDir.East => {
          if longitudeCount < 64 then
            window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x + 1, window.peer.getViewport.getViewPosition.y))
            longitudeCount += 1
          else
            world.slide(CompassDir.West)
            world.clearBorder(CompassDir.East)
            window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x - 64, window.peer.getViewport.getViewPosition.y))
            world.allPositions.indices.foreach(i => redrawGrid(Some(i)))
            longitudeCount = 0
        }
        case CompassDir.North => {
          if latitudeCount > -64 then
            window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x, window.peer.getViewport.getViewPosition.y - 1))
            latitudeCount -= 1
          else
            world.slide(CompassDir.South)
            world.clearBorder(CompassDir.North)
            window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x, window.peer.getViewport.getViewPosition.y + 64))
            world.allPositions.indices.foreach(i => redrawGrid(Some(i)))
            latitudeCount = 0
        }
        case CompassDir.West => {
          if longitudeCount > -64 then
            window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x - 1, window.peer.getViewport.getViewPosition.y))
            longitudeCount -= 1
          else
            world.slide(CompassDir.East)
            world.clearBorder(CompassDir.West)
            window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x + 64, window.peer.getViewport.getViewPosition.y))
            world.allPositions.indices.foreach(i => redrawGrid(Some(i)))
            longitudeCount = 0
        }
        case CompassDir.South => {
          if latitudeCount < 64 then
            window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x, window.peer.getViewport.getViewPosition.y + 1))
            latitudeCount += 1
          else
            world.slide(CompassDir.North)
            world.clearBorder(CompassDir.South)
            window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x, window.peer.getViewport.getViewPosition.y - 64))
            world.allPositions.indices.foreach(i => redrawGrid(Some(i)))
            latitudeCount = 0
        }
      }



      am.put("d", new AbstractAction {
        override def actionPerformed(e: awt.event.ActionEvent): Unit =
          dir.direction = dir.direction.clockwise
          dir.changed = true
          world.allPositions.indices.foreach(i => redrawGrid(Some(i)))
      })
      im.put(KeyStroke.getKeyStroke(KeyEvent.VK_D, 0), "d")

    am.put("a", new AbstractAction {
      override def actionPerformed(e: awt.event.ActionEvent): Unit =
        dir.direction = dir.direction.counterClockwise
        dir.changed = true
        world.allPositions.indices.foreach(i => redrawGrid(Some(i)))
    })
    im.put(KeyStroke.getKeyStroke(KeyEvent.VK_A, 0), "a")


    listenTo(mainPanel.keys)
    mainPanel.requestFocus()

    contents = mainPanel
    listenTo(button)

    reactions += {
      case ButtonClicked(b) =>
        Main.newWorld()
        //redrawGrid()
    }

  }
end Main