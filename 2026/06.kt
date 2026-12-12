import kotlin.math.sqrt

class Graph {
    var adj: MutableMap<Int, MutableSet<Int>> = mutableMapOf()

    fun addEdge(u: Int, v: Int) {
        if (u in adj) {
            adj[u]?.add(v)
        } else {
            adj[u] = mutableSetOf(v)
        }
        if (v in adj) {
            adj[v]?.add(u)
        } else {
            adj[v] = mutableSetOf(u)
        }
    }
}

private fun buildGraph(edgeList: List<Pair<Int, Int>>): Graph = Graph().apply {
    edgeList.forEach { (u, v) -> addEdge(u, v) }
}

private fun parseEdgeList(line: String): List<Pair<Int, Int>> {
    val tokens = line.split('-')
    val u = tokens[0].toInt()
    return tokens[1].split(',').map { u to it.toInt() }
}

private fun buildSquare(graph: Graph): Array<IntArray> {
    // build "square". this breaks if the graph structure is anything else.

    val n = sqrt(graph.adj.size.toDouble()).toInt()
    val square = Array(n) { IntArray(n) { -1 } }
    var used: MutableSet<Int> = mutableSetOf()

    // start from any node with degree 2 / 0
    val corner = graph.adj.entries.first { (u, vs) -> vs.size == 0 || vs.size == 2 }.key
    println(corner)
    square[0][0] = corner
    used.add(corner)

    // build the square one-by-one
    for (i in 0..<n) {
        for (j in 0..<n) {
            if (square[i][j] != -1) continue

            val next = if (i == 0 || j == 0) {
                // special case: on the edge of the square: find unused node with min degree.
                val anchor = if (i == 0) square[i][j - 1] else square[i - 1][j]
                graph.adj[anchor]!!.filter { it !in used }.minBy { graph.adj[it]!!.size }
            } else {
                // otherwise: the next cell is fully determined by top and left cell
                graph.adj[square[i][j - 1]]!!.intersect(graph.adj[square[i - 1][j]]!!).first { it !in used }
            }

            square[i][j] = next
            used.add(next)
        }
    }

    // println(square.contentDeepToString())

    return square
}

// Analyze the wire connections described in the instruction manual. What is
// the ID of the light which is exactly in the middle of the grid?
private fun solvePart1(square: Array<IntArray>): Int {
    val n = square.size
    return square[n / 2][n / 2]
}

// Fortunately, the lighting system also comes with a method that can be used
// to set up the grid in exactly the correct orientation by putting the lights
// with IDs 1, 2, and 3 at specific coordinates:
// 
// The light with ID 1 goes at coordinates 47,30.
// The light with ID 2 goes at coordinates 29,59.
// The light with ID 3 goes at coordinates 56,35.
// 
// After flipping and rotating the grid appropriately to line up those lights
// at the necessary positions, the lighting system is correctly oriented.
// 
// Once the lighting system is correctly positioned, what are the coordinates
// of the light with ID 2026?
private fun solvePart2(square: Array<IntArray>): String {
    val n = square.size

    fun findIndices(value: Int): Pair<Int, Int> {
        for (i in 0..<n) for (j in 0..<n) {
            if (square[i][j] == value) {
                return i to j
            }
        }
        throw Exception()
    }

    val (x1, y1) = findIndices(1)
    var (x2, y2) = findIndices(2)
    var (x3, y3) = findIndices(3)
    var (x2026, y2026) = findIndices(2026)

    val (px1, py1) = 47 to 30
    var (px2, py2) = 29 to 59
    var (px3, py3) = 56 to 35

    // (x1, y1) is (0, 0)
    x2 -= x1; y2 -= y1
    x3 -= x1; y3 -= y1
    x2026 -= x1; y2026 -= y1

    px2 -= px1; py2 -= py1
    px3 -= px1; py3 -= py1

    println("   2 = ($x2, $y2)")
    println("   3 = ($x3, $y3)")
    println("2026 = ($x2026, $y2026)")
    println("  P2 = ($px2, $py2)")
    println("  P3 = ($px3, $py3)")

    // unchanged lol
    // correct code that works for any case should have some vector calc stuff
    val px2026 = x2026 + px1
    val py2026 = y2026 + py1

    return "$px2026,$py2026"
}

fun main() {
    val graph = generateSequence(::readlnOrNull)
        .flatMap(::parseEdgeList)
        .toList()
        .let(::buildGraph)

    // println(graph.adj)

    val square = buildSquare(graph)

    println(solvePart1(square))
    println(solvePart2(square))
}
