package fpinscala.exercises.datastructures

/** `List` data type, parameterized on a type, `A`. */
enum List[+A]:
  /** A `List` data constructor representing the empty list. */
  case Nil
  /** Another data constructor, representing nonempty lists. Note that `tail` is another `List[A]`,
    which may be `Nil` or another `Cons`.
   */
  case Cons(head: A, tail: List[A])

object List: // `List` companion object. Contains functions for creating and working with lists.
  def sum(ints: List[Int]): Int = ints match // A function that uses pattern matching to add up a list of integers
    case Nil => 0 // The sum of the empty list is 0.
    case Cons(x,xs) => x + sum(xs) // The sum of a list starting with `x` is `x` plus the sum of the rest of the list.

  def product(doubles: List[Double]): Double = doubles match
    case Nil => 1.0
    case Cons(0.0, _) => 0.0
    case Cons(x,xs) => x * product(xs)

  def apply[A](as: A*): List[A] = // Variadic function syntax
    if as.isEmpty then Nil
    else Cons(as.head, apply(as.tail*))

  @annotation.nowarn // Scala gives a hint here via a warning, so let's disable that
  val result = List(1,2,3,4,5) match
    case Cons(x, Cons(2, Cons(4, _))) => x
    case Nil => 42
    case Cons(x, Cons(y, Cons(3, Cons(4, _)))) => x + y
    case Cons(h, t) => h + sum(t)
    case _ => 101

  def append[A](a1: List[A], a2: List[A]): List[A] =
    a1 match
      case Nil => a2
      case Cons(h,t) => Cons(h, append(t, a2))

  def foldRight[A,B](as: List[A], acc: B, f: (A, B) => B): B = // Utility functions
    as match
      case Nil => acc
      case Cons(x, xs) => f(x, foldRight(xs, acc, f))

  def sumViaFoldRight(ns: List[Int]): Int =
    foldRight(ns, 0, (x,y) => x + y)

  def productViaFoldRight(ns: List[Double]): Double =
    foldRight(ns, 1.0, _ * _) // `_ * _` is more concise notation for `(x,y) => x * y`; see sidebar

  def tail[A](l: List[A]): List[A] = 
    l match
      case Nil => sys.error("List is empty")
      case Cons(h, t) => t

  def setHead[A](l: List[A], h: A): List[A] =
    l match
      case Nil => sys.error("List is empty") 
      case Cons(h1, t) => Cons(h, t)

  def drop[A](l: List[A], n: Int): List[A] =
    if n > 0 then
      l match
        case Nil => Nil 
        case Cons(_, t) => drop(t, n - 1)
    else
      l 

  def dropWhile[A](l: List[A], f: A => Boolean): List[A] =
    l match
      case Nil => Nil 
      case Cons(h, t) =>
        if f(h) then dropWhile(t, f)
        else
          l

  def init[A](l: List[A]): List[A] =
    l match
      case Nil => sys.error("List is empty") 
      case Cons(_, Nil) => Nil
      case Cons(h, t) => Cons(h, init(t))

  def length[A](l: List[A]): Int =
    foldRight(as=l, acc=0, f=(_, y) => 1 + y) 

  @annotation.tailrec
  def foldLeft[A,B](l: List[A], acc: B, f: (B, A) => B): B =
    l match
      case Nil => acc
      case Cons(h, t) => foldLeft(t, f(acc, h), f)

  def sumViaFoldLeft(ns: List[Int]): Int =
    foldLeft(l=ns, acc=0, f=_+_) 

  def productViaFoldLeft(ns: List[Double]): Double =
    foldLeft(l=ns, acc=1, f=_*_)

  def lengthViaFoldLeft[A](l: List[A]): Int =
    foldLeft(l, acc=0, f=(acc,_) => acc + 1)

  def reverse[A](l: List[A]): List[A] =
    foldLeft(l, acc=Nil, f=(acc: List[A], h) => Cons(h, acc))
  
  def foldRightViaFoldLeft[A, B](l: List[A], acc: B, f: (A, B) => B): B =
    foldLeft(reverse(l), acc, (b: B, a: A) => f(a, b))

  def appendViaFoldRight[A](l: List[A], r: List[A]): List[A] = 
    foldRightViaFoldLeft(l, r, Cons(_,_))

  def concat[A](l: List[List[A]]): List[A] =
    foldRightViaFoldLeft(l, Nil: List[A], appendViaFoldRight(_, _))

  def incrementEach(l: List[Int]): List[Int] =
    foldRight(l, Nil: List[Int], (h, t) => Cons(h + 1, t)) 

  def doubleToString(l: List[Double]): List[String] =
    foldRight(l, Nil: List[String], (h, t) => Cons(h.toString, t)) 

  def map[A,B](l: List[A], f: A => B): List[B] =
    foldRight(l, Nil: List[B], (h, t) => Cons(f(h), t))

  def filter[A](as: List[A], f: A => Boolean): List[A] =
    foldRight(as, Nil: List[A], (h, t) => if f(h) then Cons(h, t) else t)

  def flatMap[A,B](as: List[A], f: A => List[B]): List[B] =
    foldRight(as, Nil: List[B], (h, t) => append(f(h), t))
    // concat(map(as, f))

  def filterViaFlatMap[A](as: List[A], f: A => Boolean): List[A] =
    flatMap(as, (a => if f(a) then Cons(a, Nil) else Nil))


  def addPairwise(a: List[Int], b: List[Int]): List[Int] =
    (a, b) match
      case (_, Nil) => Nil 
      case (Nil, _) => Nil
      case (Cons(h1, t1), Cons(h2, t2)) => Cons(h1 + h2, addPairwise(t1, t2)) 


  def zipWith[A, B](a: List[A], b: List[B], f: (A, B) => A): List[A] =
    (a, b) match
      case (_, Nil) => Nil 
      case (Nil, _) => Nil
      case (Cons(h1, t1), Cons(h2, t2)) => Cons(f(h1, h2), zipWith(t1, t2, f)) 


  @annotation.tailrec
  def hasSubsequence[A](sup: List[A], sub: List[A]): Boolean =
    @annotation.tailrec
    def startsWith(l: List[A], prefix: List[A]): Boolean =
      (l, prefix) match
        case (_, Nil) => true 
        case (Cons(h1, t1), Cons(h2, t2)) => if h1 == h2 then startsWith(t1, t2) else false
        case (Nil, _) => false

    sup match
      case Nil => startsWith(Nil, sub) 
      case _ if startsWith(sup, sub) => true
      case Cons(_, t) => hasSubsequence(t, sub)