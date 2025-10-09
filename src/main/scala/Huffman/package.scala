package object Huffman {
  abstract class ArbolH
  case class Nodo(izq: ArbolH, der: ArbolH,
                  cars: List[Char], peso: Int) extends ArbolH
  case class Hoja(car: Char, peso: Int) extends ArbolH

  // Parte 1: Funciones esenciales y sencillas
  def peso(arbol: ArbolH): Int = {
    arbol match {
      case Hoja(car, peso) => peso
      case Nodo(izq, der, cars, peso) => peso
    }

  }

  def cars(arbol: ArbolH): List[Char] = {
    arbol match {
      case Hoja(car, peso) => List(car)
      case Nodo(izq, der, cars, peso) => cars
    }
    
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
    val agrupados = cars.groupBy(x => x)
    val contados = agrupados.map { case (c, lista) => (c, lista.length) }
    contados.toList

  }

  def listaDeHojasOrdenadas(frecs: List[(Char, Int)]): List[Hoja] = {
    frecs.map { case (car, peso) => Hoja(car, peso) }.sortBy(hoja => (hoja.peso, hoja.car))

  }

  def listaUnitaria(arboles: List[ArbolH]): Boolean = {
    arboles match {
      case _ :: Nil => true
      case _ => false
    }

  }

  def combinar(arboles: List[ArbolH]): List[ArbolH] = {
    arboles match {
      case arbol1 :: arbol2 :: resto =>
        val nuevoNodo = hacerNodoArbolH(arbol1, arbol2)
        val listaCompleta = nuevoNodo :: resto
        listaCompleta.sortBy {
          case Hoja(c, p) => (p, c)
          case Nodo(_, _, cs, p) => (p, cs.min)
        }
      case _ => arboles
    }

  }

  def hastaQue(cond: List[ArbolH] => Boolean, mezclar: List[ArbolH] => List[ArbolH])
              (listaOrdenadaArboles: List[ArbolH]): List[ArbolH] = {
    if (cond(listaOrdenadaArboles)) {
      listaOrdenadaArboles
    } else {
      val nuevaLista = mezclar(listaOrdenadaArboles)
      hastaQue(cond, mezclar)(nuevaLista)
    }

  }

  def crearArbolDeHuffman(cars: List[Char]): ArbolH = {
    hastaQue(listaUnitaria, combinar)(listaDeHojasOrdenadas(ocurrencias(cars))).head

  }

  // Parte 3: Decodificar
  type Bit = Int

  def decodificar(arbol: ArbolH, bits: List[Bit]): List[Char] = {
    def decodificarAux(arbolActual: ArbolH, bitsR: List[Bit]): List[Char] = {
      arbolActual match {
        case Hoja(car, _) => car :: decodificarAux(arbol, bitsR)
        case Nodo(izq, der, _, _) =>
          bitsR match {
            case 0 :: cola => decodificarAux(izq, cola)
            case 1 :: cola => decodificarAux(der, cola)
            case Nil => List()
            case _ => List()
          }
      }
    }
    decodificarAux(arbol, bits)

  }

  // Parte 4a: Codificando usando arboles de Huffman
  def codificar(arbol: ArbolH)(texto: List[Char]): List[Bit] = {
    def codificarAux(arbolActual: ArbolH, char: Char): List[Bit] = {
      arbolActual match {
        case Hoja(_, _) => List()
        case Nodo(izq, der, _, _) =>
          if (cars(izq).contains(char)) {
            0 :: codificarAux(izq, char)
          } else {
            1 :: codificarAux(der, char)
          }
      }
    }

    var resultado: List[Bit] = List()
    for (char <- texto) {
      resultado = resultado ::: codificarAux(arbol, char)
    }
    resultado

  }

  // Parte 4b: Codificando usando tablas de codigos
  type TablaCodigos = List[(Char, List[Bit])]

  def codigoEnBits(tabla: TablaCodigos)(car: Char): List[Bit] = {
    tabla match {
      case Nil => List()
      case (charActual, codigoActual) :: resto =>
        if (charActual == car) {
          codigoActual
        } else codigoEnBits(resto)(car)
    }

  }

  def mezclarTablasDeCodigos(a: TablaCodigos, b: TablaCodigos): TablaCodigos = {
    val parteIzq = a.map { case (char, codigo) => (char, 0 :: codigo) }
    val parteDer = b.map { case (char, codigo) => (char, 1 :: codigo) }
    parteIzq ::: parteDer

  }

  def convertir(arbol: ArbolH): TablaCodigos = {
    arbol match {
      case Hoja(car, _) => List((car, List()))
      case Nodo(izq, der, _, _) =>
        val tablaIzq = convertir(izq)
        val tablaDer = convertir(der)
        mezclarTablasDeCodigos(tablaIzq, tablaDer)
    }

  }

  def codificarRapido(arbol: ArbolH)(texto: List[Char]): List[Bit] = {
    val tabla = convertir(arbol)
    texto.flatMap(codigoEnBits(tabla))
  }
  
}