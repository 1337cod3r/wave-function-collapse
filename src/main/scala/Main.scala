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
/**
 * A swing application that uses wave function collapse to randomly generate landmasses and water
 *
 * Art is by https://hellchains.itch.io/water-cliff-tileset
 */

object Main extends SimpleSwingApplication:

  //BECAUSE IMAGES ARE 64X64 ITS 640*10!!!
  val gridSizeX = 11
  val gridSizeY = 8
  val boundariesX = 64 * gridSizeX
  val boundariesY = 64 * gridSizeY
  // Contructs a new world
  var world = WaveFunctionCollapse(gridSizeX, gridSizeY)

  // Replaces the world (used by the UI when a button is pressed)
  def newWorld() =
    world = WaveFunctionCollapse(gridSizeX, gridSizeY)


  // Construsts the main window
  def top = new MainFrame {
    title = "Land and sea"

    // Button for restarting the algorithm and clearing the window
    val button = new Button {
      text = "New world"
    }



    /**
     * Collapses a single tile and redraws the grid.
     */
    def update() =
      redrawGrid(world.collapseOne())

    // Collapse one tile in every 0.1 seconds.
    javax.swing.Timer(1, e => update()).start()


    //gets all elements we want to render and places them in a grid. They will appear in order from left to right one row at a time

    val grid = new GridPanel(gridSizeY, gridSizeX) {
      world.renderableElements
        .map(tile => new Label{icon = AllTiles.images(tile)})
        .foreach(contents += _)
    }

    var characterPostion = Pos(0,0)
    val character = new GridPanel(1,1) {
    contents += new Label{icon = AllTiles.images("pixil-frame-0")}
    opaque = false
    }



    // places the grid and the button inside the MainFrame on top of each other
    val layered = new Component {
      preferredSize = new Dimension(boundariesX, boundariesY)
      override lazy val peer: JLayeredPane = JLayeredPane()
      peer.add(character.peer)
      peer.add(grid.peer)
      //peer.moveToFront(character.peer)
      character.peer.setBounds(characterPostion.x.toInt, characterPostion.y.toInt, 64, 64)
      grid.peer.setBounds(0, 0, boundariesX, boundariesY)
    }
    val window = new ScrollPane(layered) {
        horizontalScrollBarPolicy = ScrollPane.BarPolicy.Never
        verticalScrollBarPolicy = ScrollPane.BarPolicy.Never
        preferredSize = new Dimension(576, 512)
        maximumSize = preferredSize
        minimumSize = preferredSize
        this.peer.getViewport.setViewPosition(java.awt.Point(0,64))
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
      character.contents(0) = new Label{icon = AllTiles.images("pixil-frame-0")}
      character.revalidate()
      grid.revalidate()


    val im = layered.peer.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW)
    val am = layered.peer.getActionMap

      am.put("w", new AbstractAction {
        override def actionPerformed(e: awt.event.ActionEvent): Unit =
          characterPostion = characterPostion.add(0, -5)
          characterPostion = characterPostion.clampX(0, boundariesX)
          characterPostion = characterPostion.clampY(0, boundariesY)
          character.peer.setBounds(characterPostion.x.toInt, characterPostion.y.toInt, 64, 64)
          world.slide(CompassDir.West)
          world.allPositions.indices.foreach(i => redrawGrid(Some(i)))
      })
      im.put(KeyStroke.getKeyStroke(KeyEvent.VK_W, 0), "w")
    var count = 0
    am.put("d", new AbstractAction {
      override def actionPerformed(e: awt.event.ActionEvent): Unit =
        characterPostion = characterPostion.add(5, 0)
        characterPostion = characterPostion.clampX(0, boundariesX)
        characterPostion = characterPostion.clampY(0, boundariesY)
        character.peer.setBounds(characterPostion.x.toInt, characterPostion.y.toInt, 64, 64)
        if count < 60 then
          window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x + 2, window.peer.getViewport.getViewPosition.y))
          count += 2
        else
          window.peer.getViewport.setViewPosition(new Point(window.peer.getViewport.getViewPosition.x - 64, window.peer.getViewport.getViewPosition.y))
          world.slide(CompassDir.West)
          world.clearBorder(CompassDir.East)
          world.allPositions.indices.foreach(i => redrawGrid(Some(i)))
          count = 0
    })
    im.put(KeyStroke.getKeyStroke(KeyEvent.VK_D, 0), "d")

    am.put("s", new AbstractAction {
      override def actionPerformed(e: awt.event.ActionEvent): Unit =
        characterPostion = characterPostion.add(0, 5)
        characterPostion = characterPostion.clampX(0, boundariesX)
        characterPostion = characterPostion.clampY(0, boundariesY)
        character.peer.setBounds(characterPostion.x.toInt, characterPostion.y.toInt, 64, 64)
    })
    im.put(KeyStroke.getKeyStroke(KeyEvent.VK_S, 0), "s")

    am.put("a", new AbstractAction {
      override def actionPerformed(e: awt.event.ActionEvent): Unit =
        characterPostion = characterPostion.add(-5, 0)
        characterPostion = characterPostion.clampX(0, boundariesX)
        characterPostion = characterPostion.clampY(0, boundariesY)
        character.peer.setBounds(characterPostion.x.toInt, characterPostion.y.toInt, 64, 64)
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