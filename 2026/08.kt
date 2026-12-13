import kotlin.math.ceil
import kotlin.math.sqrt

fun main() {
    // Input:
    // Seed: abcde
    // Password start: 60
    // Password length: 8
    val seed = readln().split(": ").last()
    val start = readln().split(": ").last().toInt()
    val length = readln().split(": ").last().toInt()

    fun getCharAt(n: Long): Char = if (n <= seed.length) {
        seed[n.toInt() - 1]
    } else {
        val k = ceil(sqrt(((n - seed.length) * 8 - 1).toDouble())).toLong() / 2
        val t = seed.length + k * (k + 1) / 2
        getCharAt(k + t - n)
    }

    val part1 = (0..<length).map { getCharAt((it + start).toLong()) }.joinToString("")
    val part2 = (0..<length).map { getCharAt(100000000000000L + it + start) }.joinToString("")

    println(part1)
    println(part2)
}