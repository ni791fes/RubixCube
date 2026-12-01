package project.view

import project.model.*

def quit(): Unit = 
  println("bye")

def typo(arg: String): Unit = 
  println("[typo]-> " + arg + " is not a valid argument!")

def helpMenu(): Unit =
  println("Moves: F R U B L D; suffix: 2, '\n" +
          "scramble | scramble <moves> | solve <moves> | undo | reset | help | q")

def statusPrint(state: GameState): Unit =
  println(state.statusMessage)

