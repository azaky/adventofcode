val colorMap = "roygbv".mapIndexed { index, c -> c to index }.toMap()

fun travel(program: List<Int>): Int =
        program.fold(
                0,
                fun(pos: Int, next: Int): Int {
                    val color = pos % 6
                    val move =
                            if (color == next) {
                                6
                            } else {
                                (next - color + 6) % 6
                            }
                    return pos + move
                }
        )

fun main() {
    val program = readln().map { colorMap.getOrDefault(it, -1) }

    val ansPart1 = travel(program)
    val ansPart2 = travel(program.sortedByDescending { ((it + 5) % 6) })

    println(ansPart1)
    println(ansPart2)
}
