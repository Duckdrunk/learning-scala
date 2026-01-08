package lists

class MyList[T](val elmnts : T*) {
  private var head: Node[T] = null
  private var tail: Node[T] = null

  private var length: Int = 0

  def isEmpty: Boolean = head == null

  def size: Int = length

  override def toString: String = {
    val sb = new StringBuilder("(")
    var pivot = head
    while (pivot != null){
      if(pivot.next != null){
        sb.append(pivot.value + ", ")
      }else{
        sb.append(pivot.value)
      }
      pivot = pivot.next
    }
    sb.append(")")
    sb.toString()
  }

  // Funciones básicas de una lista

  def add(element: T): Unit = {
    val newNodo =  Node(element,null)
    if(head == null){
      head = newNodo
      tail = newNodo
    } else {
      tail.next = newNodo
      tail = newNodo
    }
    length+=1
  }

  def add2(element: T): Unit = {
    val newNodo =  Node(element,null)
    if(head == null){
      head = newNodo
      //tail = newNodo
    } else {
      head.next = newNodo
    }
    length+=1
  }

  for(e <- elmnts) add(e)

  def get(index : Int): T = {
    if(head == null || index >= size || index < 0){
      throw new ArrayIndexOutOfBoundsException(s"Invalid Index: $index")
    }
    var count: Int = 0
    var pivot: Node[T] = head

    while (count < index){
      pivot = pivot.next
      count+= 1
    }
    pivot.value
  }

  def find(element: T): Int = {
    if(head != null) {
      var count: Int = 0
      var pivot: Node[T] = head
      while (count < size){
        if(pivot.value.equals(element)){
          return count
        }
        count+=1
        pivot = pivot.next
      }
    }
    -1
  }

  def contains(element : T): Boolean = {
    if(head != null){
      var pivot: Node[T] = head
      while (pivot.next != null){
        if(pivot.value.equals(element)){
          return true
        }
        pivot = pivot.next
      }
    }
    false
  }

  //Implementando cosas de programación funcional

  def foreach(f: T => Unit): Unit = {
    var pivot = head
    while (pivot != null){
      f(pivot.value)
      pivot = pivot.next
    }
  }

  def filter(f: T => Boolean): MyList[T] = {
    val newList = new MyList[T]
    var pivot = head
    while (pivot != null){
      if(f(pivot.value)){
        newList.add(pivot.value)
      }
      pivot = pivot.next
    }
    newList
  }

  def map[U](f: T => U): MyList[U] = {
    val newList = new MyList[U]
    var pivot = head
    while (pivot != null){
      newList.add(f(pivot.value))
      pivot = pivot.next
    }
    newList
  }

  def flatMap[U](f: T => MyList[U]): MyList[U] = {
    val newList = new MyList[U]
    var pivot = head
    while (pivot != null){
      f(pivot.value).foreach(u => {
        newList.add(u)
      })
      pivot = pivot.next
    }
    newList
  }

  //Doble funcion
  def foldLeft[U](init: U)(f: (U,T) => U): U = {
    var result: U = init
    var pivot = head

    while (pivot != null){
      result = f(result,pivot.value)
      pivot = pivot.next
    }
    result
  }

  def reduce(f: (T,T) => T): T = {
    if (head == null) throw new UnsupportedOperationException("Empty list")

    var pivot = head.next
    var result: T = head.value

    while (pivot != null){
      result = f(result,pivot.value)
      pivot = pivot.next
    }
    result
  }


}
