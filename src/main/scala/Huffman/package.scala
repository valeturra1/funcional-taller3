package object Huffman {
  abstract class ArbolH
  case class Nodo(izq: ArbolH, der: ArbolH,
                  cars: List[Char], peso: Int) extends ArbolH
  case class Hoja(car: Char, peso: Int) extends ArbolH

  // Parte 1: Funciones esenciales y sencillas
  def peso(arbol: ArbolH): Int = arbol match {
    case Hoja(_, p) => p
    case Nodo(_, _, _, p) => p
  }

  def cars(arbol: ArbolH): List[Char] = arbol match {
    case Hoja(c, _) => List(c)
    case Nodo(_, _, cs, _) => cs
  }

  def hacerNodoArbolH(izq: ArbolH, der: ArbolH) =
    Nodo(izq, der, cars(izq) ::: cars(der), peso(izq) + peso(der))

  // Parte 2: Construyendo arboles de Huffman
  /**
   * En este taller estamos trabajando con listas de caracteres.
   * La funcion cadenaALista crea una lista de caracteres correspondiente a una cadena dada
   **/
  def cadenaALista(cad: String): List[Char] = cad.toList

  def ocurrencias(cars: List[Char]): List[(Char, Int)] = {
    def contarOcurrencias(cs: List[Char], acc: Map[Char, Int]): Map[Char, Int] = cs match {
      case Nil => acc
      case c :: tail => contarOcurrencias(tail, acc + (c -> (acc.getOrElse(c, 0) + 1)))
    }
    contarOcurrencias(cars, Map()).toList
  }

  def listaDeHojasOrdenadas(frecs: List[(Char, Int)]): List[Hoja] = {
    frecs.sortBy(_._2).map { case (c, f) => Hoja(c, f) }
  }

  def listaUnitaria(arboles: List[ArbolH]): Boolean = arboles match {
    case _ :: Nil => true
    case _ => false
  }

  def combinar(arboles: List[ArbolH]): List[ArbolH] = arboles match {
    case Nil => Nil
    case a :: Nil => List(a)
    case a1 :: a2 :: tail =>
      val nuevoNodo = hacerNodoArbolH(a1, a2)
      insertarOrdenado(nuevoNodo, tail)
  }

  // Funcion auxiliar para insertar un arbol manteniendo el orden
  private def insertarOrdenado(arbol: ArbolH, lista: List[ArbolH]): List[ArbolH] = lista match {
    case Nil => List(arbol)
    case h :: t =>
      if (peso(arbol) <= peso(h)) arbol :: lista
      else h :: insertarOrdenado(arbol, t)
  }

  def hastaQue(cond: List[ArbolH] => Boolean, mezclar: List[ArbolH] => List[ArbolH])
              (listaOrdenadaArboles: List[ArbolH]): List[ArbolH] = {
    if (cond(listaOrdenadaArboles)) listaOrdenadaArboles
    else hastaQue(cond, mezclar)(mezclar(listaOrdenadaArboles))
  }

  def crearArbolDeHuffman(cars: List[Char]): ArbolH = {
    hastaQue(listaUnitaria, combinar)(listaDeHojasOrdenadas(ocurrencias(cars))).head
  }

  // Part3 3: Decodificar
  type Bit = Int

  def decodificar(arbol: ArbolH, bits: List[Bit]): List[Char] = {
    def decodificarAux(arbolActual: ArbolH, bits: List[Bit]): List[Char] = arbolActual match {
      case Hoja(c, _) =>
        if (bits.isEmpty) List(c)
        else c :: decodificarAux(arbol, bits)
      case Nodo(izq, der, _, _) => bits match {
        case Nil => Nil
        case 0 :: tail => decodificarAux(izq, tail)
        case 1 :: tail => decodificarAux(der, tail)
      }
    }
    decodificarAux(arbol, bits)
  }

  // Parte 4a: Codificando usando arboles de Huffman
  def codificar(arbol: ArbolH)(texto: List[Char]): List[Bit] = {
    def buscarCodigo(a: ArbolH, c: Char, camino: List[Bit]): List[Bit] = a match {
      case Hoja(car, _) => if (car == c) camino else Nil
      case Nodo(izq, der, _, _) =>
        val codigoIzq = buscarCodigo(izq, c, camino :+ 0)
        if (codigoIzq.nonEmpty) codigoIzq
        else buscarCodigo(der, c, camino :+ 1)
    }

    texto match {
      case Nil => Nil
      case c :: tail => buscarCodigo(arbol, c, Nil) ::: codificar(arbol)(tail)
    }
  }

  // Parte 4b: Codificando usando tablas de codigos
  type TablaCodigos = List[(Char, List[Bit])]

  def codigoEnBits(tabla: TablaCodigos)(car: Char): List[Bit] = tabla match {
    case Nil => Nil
    case (c, bits) :: tail => if (c == car) bits else codigoEnBits(tail)(car)
  }

  def mezclarTablasDeCodigos(a: TablaCodigos, b: TablaCodigos): TablaCodigos = {
    def agregarBit(tabla: TablaCodigos, bit: Bit): TablaCodigos = tabla match {
      case Nil => Nil
      case (c, bits) :: tail => (c, bit :: bits) :: agregarBit(tail, bit)
    }
    agregarBit(a, 0) ::: agregarBit(b, 1)
  }

  def convertir(arbol: ArbolH): TablaCodigos = arbol match {
    case Hoja(c, _) => List((c, Nil))
    case Nodo(izq, der, _, _) =>
      mezclarTablasDeCodigos(convertir(izq), convertir(der))
  }

  def codificarRapido(arbol: ArbolH)(texto: List[Char]): List[Bit] = {
    val tabla = convertir(arbol)
    def codificarConTabla(texto: List[Char]): List[Bit] = texto match {
      case Nil => Nil
      case c :: tail => codigoEnBits(tabla)(c) ::: codificarConTabla(tail)
    }
    codificarConTabla(texto)
  }
}