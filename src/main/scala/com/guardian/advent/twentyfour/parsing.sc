val l = List(1, 2)

l.flatMap {
  i => if(i == 1) List(1)
  else List(i, i + 1, i + 2)

}