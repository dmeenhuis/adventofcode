package adventofcode
package utilities

opaque type Grid[A] = Vector[Vector[A]]

object Grid:
  def unit[A](grid: Vector[Vector[A]]): Grid[A] =
    grid

  def empty[A]: Grid[A] =
    Vector.empty[Vector[A]]

  def fill[A](x: Int, y: Int)(value: => A): Grid[A] =
    Vector.fill(y, x)(value)

  extension [A](self: Grid[A])
    def apply(x: Int)(y: Int): A =
      self.get(x, y)

    def apply(x: Int, y: Int)(value: => A): Grid[A] =
      self.set(x, y)(value)

    def set(x: Int, y: Int)(value: => A): Grid[A] =
      self.updated(y, self(y).updated(x, value))

    def get(x: Int, y: Int): A =
      self(y)(x)

    def getRow(y: Int): Vector[A] =
      self(y)

    def getCol(x: Int): Vector[A] =
      self.map(_(x))

    def lift(x: Int, y: Int): Option[A] =
      for
        y <- self.lift(y)
        x <- y.lift(x)
      yield x

    def findAll(p: A => Boolean): Iterator[A] =
      iterate
        .dropWhile(a => !p(a))

    def find(p: A => Boolean): Option[A] =
      iterate
        .dropWhile(a => !p(a))
        .nextOption()

    def swap(x1: Int, y1: Int)(x2: Int, y2: Int): Grid[A] =
      self
        .set(x1, y1)(self.get(x2, y2))
        .set(x2, y2)(self.get(x1, y1))

    def findWithIndex(p: ((Int, Int, A)) => Boolean): Option[(Int, Int, A)] =
      iterateWithIndex
        .dropWhile(a => !p(a))
        .nextOption()

    def map[B](f: A => B): Grid[B] =
      self.map(_.map(f))

    def flatMap[B](f: A => Vector[B]): Grid[B] =
      self.map(_.flatMap(f))

    def mapWithIndex[B](f: (A, Int, Int) => B): Grid[B] =
      self
        .zipWithIndex
        .map: (va: Vector[A], y: Int) =>
          va
            .zipWithIndex
            .map: (a: A, x: Int) =>
              f(a, x, y)

    def flatten: Vector[A] =
      self.flatten

    def count(f: A => Boolean): Int =
      self.map(_.count(f)).sum

    def exists(f: A => Boolean): Boolean =
      self.count(f) > 0

    def contains(a: A): Boolean =
      self.exists((_: A) == a)

    def size: (Int, Int) =
      (self(0).length, self.length)

    def iterate: Iterator[A] =
      for
        y <- self.iterator
        x <- y.iterator
      yield x

    def iterateWithIndex: Iterator[(Int, Int, A)] =
      for
        (r, y) <- self.iterator.zipWithIndex
        (c, x) <- r.iterator.zipWithIndex
      yield (x, y, c)

    def transpose: Grid[A] =
      self.transpose

    def rotateClockwise: Grid[A] =
      self.transpose.map(_.reverse)

    def shift(dx: Int, dy: Int): Grid[A] =
      if self.isEmpty || self(0).isEmpty then self
      else
        val height = self.length
        val width  = self(0).length
        Vector.tabulate(height, width): (y, x) =>
          self(Math.floorMod(y - dy, height))(Math.floorMod(x - dx, width))

    // Rotates so that the direction (dx, dy) points along +x, scaling the grid by |(dx, dy)| to stay on integer cells.
    def rotate(dx: Int, dy: Int)(empty: => A): Grid[A] =
      if self.isEmpty || self(0).isEmpty || (dx == 0 && dy == 0) then self
      else
        val height = self.length
        val width  = self(0).length

        def transform(x: Int, y: Int): (Int, Int) = (dx * x + dy * y, dx * y - dy * x)

        val corners = for x <- Seq(0, width - 1); y <- Seq(0, height - 1) yield transform(x, y)
        val minX    = corners.map(_._1).min
        val minY    = corners.map(_._2).min
        val maxX    = corners.map(_._1).max
        val maxY    = corners.map(_._2).max

        self.iterateWithIndex.foldLeft(Grid.fill(maxX - minX + 1, maxY - minY + 1)(empty)):
          case (grid, (x, y, a)) =>
            val (nx, ny) = transform(x, y)
            grid.set(nx - minX, ny - minY)(a)

    def asString: String =
      self.map(_.mkString(" ")).mkString("\n", "\n", "\n")