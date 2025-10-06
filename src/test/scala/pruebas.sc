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