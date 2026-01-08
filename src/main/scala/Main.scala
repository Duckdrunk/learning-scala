import lists.MyList

object Main extends App {
  val list = new MyList[Int]

  list.add(30)
  list.add(20)
  list.add(30)
  list.add(40)

  val flatMapped = list.flatMap(x => new MyList(x, x*10.0))

  val foldedLeft = flatMapped.foldLeft(100.0)((acc,x) => acc+x)


  val reduced = list.reduce(_+_)

//  println(flatMapped)
//  println(foldedLeft)
    println(list)
    println(reduced)
}