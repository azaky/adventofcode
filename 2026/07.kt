private typealias Coord = Pair<Int, Int>

private fun Coord.format(): String = "${this.first},${this.second}"

private fun parseCoord(s: String): Coord = s.split(',').map(Integer::parseInt).let { (u, v) -> u to v }

private fun between(a: Coord, b: Coord): Coord {
    val (ax, ay) = a
    val (bx, by) = b
    return (ax + bx) / 2 to (ay + by) / 2
}

private fun multiply(a: Coord, scalar: Int): Coord {
    val (ax, ay) = a
    return ax * scalar to ay * scalar
}

private fun add(a: Coord, b: Coord): Coord {
    val (ax, ay) = a
    val (bx, by) = b
    return (ax + bx) to (ay + by)
}

private fun subtract(a: Coord, b: Coord): Coord {
    val (ax, ay) = a
    val (bx, by) = b
    return (ax - bx) to (ay - by)
}

private data class Instruction(
    val label: String,
    val instruction: String,
    val deps: List<String> = listOf(),
)

fun main() {
    val instructions = generateSequence(::readlnOrNull).associate {
        val (label, instruction) = it.split(" is ")
        label to instruction
    }

    var locations = mutableMapOf<String, Coord>()

    fun resolveLocation(label: String): Coord {
        if (label in locations) return locations.getValue(label)

        val instruction = instructions.getValue(label)
        val location = when {
            instruction.startsWith("at ") -> instruction.substring(3).let(::parseCoord)

            instruction.startsWith("between ") -> instruction.substring(8).split(" and ").let {
                val (u, v) = it
                between(resolveLocation(u), resolveLocation(v))
            }

            " from " in instruction -> instruction.split(" from ").let {
                val (dist, anchor) = it
                add(parseCoord(dist), resolveLocation(anchor))
            }

            else -> throw Exception("unknown instruction $instruction")
        }
        locations[label] = location
        return location
    }

    println(resolveLocation("SHOVEL").format())

    // additional instructions
    // - X is () from Y -> Y is -() from X
    // - X is between Y and Z -> Y is mirror of Z from X
    //                        -> Z is mirror of Y from X

    val enhancedInstructions = buildList<Instruction> {
        instructions.forEach { (key, instruction) ->
            val deps = when {
                instruction.startsWith("between ") -> instruction.substring(8).split(" and ")
                " from " in instruction -> instruction.split(" from ").drop(1)
                else -> listOf<String>()
            }
            add(Instruction(key, instruction, deps))
        }

        println("inside buildList")

        instructions.entries.forEach { (x, instruction) ->
            when {
                instruction.startsWith("between ") -> instruction.substring(8).split(" and ").let {
                    val (y, z) = it
                    add(Instruction(y, "mirror of $z from $x", listOf(z, x)))
                    add(Instruction(z, "mirror of $y from $x", listOf(y, x)))
                    println("add $instruction, size = $size")
                }

                " from " in instruction -> instruction.split(" from ").let {
                    val (dist, y) = it
                    add(Instruction(y, "is ${multiply(parseCoord(dist), -1)}} from $x", listOf(x)))
                    println("add $instruction, size = $size")
                }
            }
        }

        println("after entries.forEach")
    }

    // now do it backwards. start from all known locations, and resolve from there.
    // fill exact locations first.
    enhancedInstructions.forEach { (label, instruction) ->
        if (instruction.startsWith("at ")) {
            locations[label] = instruction.substring(3).let(::parseCoord)
        }
    }

    println(locations)

    var iteration = 0
    while ("X" !in locations && iteration < 1000) {
        iteration++

        // select one resolve-able instructions
        val (x, instruction, deps) = enhancedInstructions.first { (label, instruction, deps) ->
            label !in locations && deps.all { locations.containsKey(it) }
        }

        println("$x is $instruction: $deps")

        val loc = when {
            instruction.startsWith("at ") -> instruction.substring(3).let(::parseCoord)

            instruction.startsWith("between ") -> instruction.substring(8).split(" and ").let {
                val (u, v) = it
                between(locations.getValue(u), locations.getValue(v))
            }

            instruction.startsWith("mirror of ") -> instruction.substring(10).split(" from ").let {
                val (u, v) = it
                subtract(multiply(locations.getValue(u), 2), locations.getValue(v))
            }

            " from " in instruction -> instruction.split(" from ").let {
                val (dist, y) = it
                add(parseCoord(dist), locations.getValue(y))
            }

            else -> throw Exception("unknown instruction $instruction")
        }

        locations[x] = loc
    }

    println(locations.getValue("X").format())
}