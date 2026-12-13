// too tired to implement it on my own la
// https://rosettacode.org/wiki/Reduced_row_echelon_form#Kotlin
typealias Matrix = Array<DoubleArray>

/* changes the matrix to RREF 'in place' */
fun Matrix.toReducedRowEchelonForm() {
    var lead = 0
    val rowCount = this.size
    val colCount = this[0].size
    for (r in 0 until rowCount) {
        if (colCount <= lead) return
        var i = r

        while (this[i][lead] == 0.0) {
            i++
            if (rowCount == i) {
                i = r
                lead++
                if (colCount == lead) return
            }
        }

        val temp = this[i]
        this[i] = this[r]
        this[r] = temp

        if (this[r][lead] != 0.0) {
            val div = this[r][lead]
            for (j in 0 until colCount) this[r][j] /= div
        }

        for (k in 0 until rowCount) {
            if (k != r) {
                val mult = this[k][lead]
                for (j in 0 until colCount) this[k][j] -= this[r][j] * mult
            }
        }

        lead++
    }
}

fun Matrix.printf(title: String) {
    println(title)
    val rowCount = this.size
    val colCount = this[0].size

    for (r in 0 until rowCount) {
        for (c in 0 until colCount) {
            if (this[r][c] == -0.0) this[r][c] = 0.0  // get rid of negative zeros
            print("${"% 6.2f".format(this[r][c])}  ")
        }
        println()
    }

    println()
}

private typealias Coord = Pair<Int, Int>

private fun Coord.format(): String = "${this.first},${this.second}"

private fun parseCoord(s: String): Coord = s.split(',').map(Integer::parseInt).let { (u, v) -> u to v }

private data class Instruction(
    val label: String,
    val instruction: String,
    val deps: List<String> = listOf(),
)

fun main() {
    val instructions = generateSequence(::readlnOrNull).map {
        val (label, instruction) = it.split(" is ")
        val deps = when {
            instruction.startsWith("between ") -> instruction.substring(8).split(" and ")
            " from " in instruction -> instruction.split(" from ").drop(1)
            else -> listOf<String>()
        }

        Instruction(label, instruction, deps)
    }.toList()

    // collect all labels
    val labels = instructions
        .flatMap { (label, _, deps) -> deps + label }
        .toSet()
        .withIndex()
        .associate { (index, label) -> label to index }

    // Build matrix            P  Q  R
    // P is at (x,y)        -> 1       | x,y
    // P is between Q and R -> 2 -1 -1 | 0
    // P is (x,y) from Q    -> 1 -1    | x,y

    val n = instructions.size
    val m = labels.size
    var mx: Matrix = Array(n) { DoubleArray(m + 1) { 0.0 } }
    var my: Matrix = Array(n) { DoubleArray(m + 1) { 0.0 } }

    instructions.withIndex().forEach { (i, ins) ->
        val (label, instruction, deps) = ins
        val p = labels.getValue(label)
        when {
            instruction.startsWith("at ") -> {
                val (x, y) = instruction.substring(3).let(::parseCoord)
                mx[i][p] = 1.0
                mx[i][m] = x.toDouble()
                my[i][p] = 1.0
                my[i][m] = y.toDouble()
            }

            instruction.startsWith("between ") -> {
                val (q, r) = instruction.substring(8).split(" and ").map { labels.getValue(it) }
                mx[i][p] = 2.0
                mx[i][q] = -1.0
                mx[i][r] = -1.0
                my[i][p] = 2.0
                my[i][q] = -1.0
                my[i][r] = -1.0
            }

            " from " in instruction -> instruction.split(" from ").let {
                val (x, y) = parseCoord(it[0])
                val q = labels.getValue(it[1])
                mx[i][p] = 1.0
                mx[i][q] = -1.0
                mx[i][m] = x.toDouble()
                my[i][p] = 1.0
                my[i][q] = -1.0
                my[i][m] = y.toDouble()
            }

            else -> throw Exception("unknown instruction $instruction")
        }
    }

    // mx.printf("mx (before RREF)")
    // my.printf("my (before RREF)")

    mx.toReducedRowEchelonForm()
    my.toReducedRowEchelonForm()

    // mx.printf("mx (after RREF)")
    // my.printf("my (after RREF)")

    fun getLocation(label: String): Coord {
        val j = labels.getValue(label)
        val x = mx.indices.first {
            mx[it][j] != 0.0 && mx[it].withIndex().all { (k, value) -> k == j || k == m || value == 0.0 }
        }.let { mx[it][m] / mx[it][j] }.toInt()
        val y = my.indices.first {
            my[it][j] != 0.0 && my[it].withIndex().all { (k, value) -> k == j || k == m || value == 0.0 }
        }.let { my[it][m] / my[it][j] }.toInt()
        return x to y
    }

    println(getLocation("SHOVEL").format())
    println(getLocation("X").format())
}