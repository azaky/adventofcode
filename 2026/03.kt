import kotlin.math.min

fun main() {
    val grid = generateSequence(::readlnOrNull).toList()
    val n = grid.size

    val ansPart1 = grid.foldIndexed(0) { i, ans, row ->
        ans + row.foldIndexed(0) { j, ans, cell ->
            val maxSize = min(n - i, n - j)
            ans + when {
                cell == '#' -> (1..<maxSize).count { k ->
                    grid[i][j + k] == '#' && grid[i + k][j] == '#' && grid[i + k][j + k] == '#'
                }

                else -> 0
            }
        }
    }

    //                 (x, y)
    // (i, j) 
    //
    //                     (x + y - j, y + i - x)
    //        (i + y - j, j + i - x)

    val ansPart2 = grid.foldIndexed(0) { i, ans, row ->
        ans + row.foldIndexed(0) { j, ans, cell ->
            ans + when {
                cell == '#' ->
                    (0..i).sumOf { x ->
                        (j + 1..<n).count { y ->
                            val x1 = x + y - j
                            val y1 = y + i - x
                            val x2 = i + y - j
                            val y2 = j + i - x
                            grid[x][y] == '#'
                                    && x1 < n && y1 < n && grid[x1][y1] == '#'
                                    && x2 < n && y2 < n && grid[x2][y2] == '#'
                        }
                    }

                else -> 0
            }
        }
    }

    println(ansPart1)
    println(ansPart2)
}
