fun main() {
    var freq: MutableMap<Int, Int> = mutableMapOf()
    generateSequence(::readlnOrNull).map { it.toInt() }.forEach { freq[it] = (freq[it] ?: 0) + 1 }
    val sortedFreq = freq.entries.sortedBy { it.value }.map { it.key }
    val top3 = sortedFreq.takeLast(3)
    val bottom3 = sortedFreq.take(3)
    val ansPart1 = top3.reduce { acc, value -> acc * value }
    val ansPart2 = bottom3.reduce { acc, value -> acc * value }
    println(ansPart1)
    println(ansPart2)
}
