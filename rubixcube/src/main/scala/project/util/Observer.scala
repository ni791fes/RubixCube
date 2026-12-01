package project.util

trait Observer[T]:
  def update(value: T): Unit

trait Observable[T]:
  private var subscribers: List[Observer[T]] = Nil

  def observers: List[Observer[T]] = subscribers

  def add(observer: Observer[T]): Unit =
    subscribers = subscribers :+ observer

  def remove(observer: Observer[T]): Unit =
    subscribers = subscribers.filterNot(_ == observer)

  def notifyObservers(value: T): Unit =
    subscribers.foreach(_.update(value))
