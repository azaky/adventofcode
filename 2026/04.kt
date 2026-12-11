fun main() {
    val barcodes = generateSequence(::readlnOrNull).toList()

    val minInstructions = { barcode: String ->
        (1..barcode.length).first { len ->
            (0 until len).all { i ->
                val chars = (i until barcode.length step len).map { barcode[it] }.toHashSet()
                (chars.contains('?') && chars.size <= 2) || chars.size <= 1
            }
        }
    }

    val ansPart1 = barcodes.sumOf(minInstructions)
    val ansPart2 = minInstructions(barcodes.joinToString(""))

    println(ansPart1)
    println(ansPart2)
}
