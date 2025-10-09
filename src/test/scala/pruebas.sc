import Huffman._

val arbolEjemplo = hacerNodoArbolH(
  hacerNodoArbolH(Hoja('x', 1), Hoja('e', 1)),
  Hoja('t', 2)
)

val lc = cadenaALista("La_vida_es_dura")
val lho = listaDeHojasOrdenadas(ocurrencias(lc))
listaUnitaria(lho)
crearArbolDeHuffman(lc)

val a = 'a'
val b = 'b'
val c = 'c'
val d = 'd'
val e = 'e'
val f = 'f'
val g = 'g'
val h = 'h'

val ah = crearArbolDeHuffman(List(
  a, a, a, a, a, a, a, a, a, a, a, a, a, a, a,
  b, b, b, b, b, b, b, b,
  c, c, c, c, c,
  d, d, d,
  e, e, e, e, e, e, e, e, e, e, e,
  f, f, f, f,
  g,
  h, h
))

val cod_a = codificar(ah)(List(a))
val cod_b = codificar(ah)(List(b))
val cod_c = codificar(ah)(List(c))
val cod_d = codificar(ah)(List(d))
val cod_e = codificar(ah)(List(e))
val cod_f = codificar(ah)(List(f))
val cod_g = codificar(ah)(List(g))
val cod_h = codificar(ah)(List(h))


peso(Hoja('a', 5))
peso(Nodo(Hoja('a',2), Hoja('b',3), List('a','b'), 5))
peso(Nodo(Hoja('x',1), Nodo(Hoja('y',2), Hoja('z',4), List('y','z'),6),List('x','y','z'),7))
peso(Hoja('c', 0))
peso(Nodo(Hoja('a',1), Hoja('b',1), List('a','b'),2))

cars(Hoja('a', 3))
cars(Nodo(Hoja('a',1), Hoja('b',2), List('a','b'),3))
cars(Nodo(Hoja('x',1), Nodo(Hoja('y',2), Hoja('z',4), List('y','z'),6), List('x','y','z'),7))
cars(Nodo(Hoja('m',1), Hoja('n',1), List('m','n'),2))
cars(Nodo(Hoja('x',0), Hoja('y',0), List('x','y'),0))

hacerNodoArbolH(Hoja('a',1), Hoja('b',2))
hacerNodoArbolH(Hoja('x',4), Hoja('y',4))
hacerNodoArbolH(Hoja('a',0), Hoja('b',0))
hacerNodoArbolH(Nodo(Hoja('a',1),Hoja('b',1), List('a','b'),2), Hoja('c',3))
hacerNodoArbolH(Hoja('z',10), Hoja('z',10))

cadenaALista("abc")
cadenaALista("")
cadenaALista("aa")
cadenaALista(" ")
cadenaALista("Hola!!")

ocurrencias(List('a','a','b'))
ocurrencias(List())
ocurrencias(List('x','x','x'))
ocurrencias(List('a','b','a','c','b'))
ocurrencias(List(' '))

listaDeHojasOrdenadas(List(('a',2),('b',1)))
listaDeHojasOrdenadas(List())
listaDeHojasOrdenadas(List(('x',3),('y',3)))
listaDeHojasOrdenadas(List(('a',1),('z',10)))
listaDeHojasOrdenadas(List(('a',5)))

listaUnitaria(List(Hoja('a',1)))
listaUnitaria(List(Hoja('a',1), Hoja('b',1)))
listaUnitaria(List())
listaUnitaria(List(Nodo(Hoja('x',1),Hoja('y',1),List('x','y'),2)))
listaUnitaria(List(Hoja('a',1), Nodo(Hoja('x',1),Hoja('y',1), List('x','y'),2)))

combinar(List(Hoja('a',1), Hoja('b',2)))
combinar(List(Hoja('a',1)))
combinar(List())
combinar(List(Hoja('a',1), Hoja('b',1), Hoja('c',5)))
combinar(List(Hoja('x',3), Hoja('y',3)))

hastaQue(listaUnitaria, combinar)(List(Hoja('a',1)))
hastaQue(listaUnitaria, combinar)(List(Hoja('a',1),Hoja('b',1)))
hastaQue(listaUnitaria, combinar)(List(Hoja('a',1),Hoja('b',2),Hoja('c',3)))
hastaQue(listaUnitaria, combinar)(List(Hoja('b',1), Hoja('b',1)))
hastaQue(listaUnitaria, combinar)(List(Hoja('x',5)))

crearArbolDeHuffman("aabb".toList)
crearArbolDeHuffman("aaaa".toList)
crearArbolDeHuffman("abc".toList)
crearArbolDeHuffman("x".toList)
crearArbolDeHuffman("aaaa bbb".toList)

val arbolSimple = Nodo(Hoja('a',1), Hoja('b',1), List('a','b'), 2)

decodificar(arbolSimple, List(0))
decodificar(arbolSimple, List(1))
decodificar(arbolSimple, List(0,1,0))
decodificar(arbolSimple, List(0,0,0))
decodificar(arbolSimple, List())

codificar(arbolSimple)(List('a'))
codificar(arbolSimple)(List('b'))
codificar(arbolSimple)(List())
codificar(arbolSimple)(List('a','b','a'))
codificar(arbolSimple)(List('x'))

codigoEnBits(List(('a',List(0))))('a')
codigoEnBits(List())('a')
codigoEnBits(List(('a',List(0)),('b',List(1,0))))('b')
codigoEnBits(List(('a',List(0)),('b',List(1))))('z')
codigoEnBits(List(('a',List(0)),('a',List(1))))('a')

mezclarTablasDeCodigos(List(('a',List(0))), List(('b',List(1))))
mezclarTablasDeCodigos(List(), List(('b',List(1))))
mezclarTablasDeCodigos(List(), List())
mezclarTablasDeCodigos(List(('a',List(0))), List(('a',List(1))))
mezclarTablasDeCodigos(List(('x',List(1))), List(('y',List(0))))

convertir(Hoja('a',1))
convertir(Nodo(Hoja('a',1),Hoja('b',1),List('a','b'),2))
convertir(arbolSimple)
convertir(Nodo(Hoja('x',2), Nodo(Hoja('y',3), Hoja('z',5), List('y','z'),8), List('x','y','z'),10))
convertir(Nodo(Hoja('a',1),Hoja('a',1),List('a','a'),2))

codificarRapido(arbolSimple)(List('a','b'))
codificarRapido(arbolSimple)(List())
codificarRapido(arbolSimple)(List('a','b','a','b'))
codificarRapido(Hoja('a',1))(List('a'))
codificarRapido(arbolSimple)(List('x'))

