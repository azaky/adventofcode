fun main() {
    val buttons = readln().split(" ").map {
        it.trim('[', ']')
    }

    fun getNextValues(value: Int) = buttons.map { button ->
        val strValue = value.toString()
        when {
            button == "bksp" -> value / 10
            button == "oct" -> value.toString(8).toInt()
            button.startsWith('/') -> value / button.trimStart('/').toInt()
            button.startsWith('*') -> value * button.trimStart('*').toInt()
            button.contains("->") -> {
                val tokens = button.split("->")
                strValue.replace(tokens[0], tokens[1]).toInt()
            }

            else -> value * 10 + button.toInt()
        }
    }

    fun solvePart1(): Int {
        var results: MutableSet<Int> = mutableSetOf(0)

        fun press(n: Int, value: Int) {
            results.add(value)

            if (n <= 0) return

            getNextValues(value).forEach { press(n - 1, it) }
        }

        press(3, 0)

        return results.sum()
    }

    fun solvePart2(): Int {
        var results: MutableSet<Int> = mutableSetOf()

        fun press(value: Int) {
            if (results.contains(value) || value > 9999) return

            results.add(value)

            getNextValues(value).forEach { press(it) }
        }

        press(0)

        return results.sum()
    }

    println(solvePart1())
    println(solvePart2())
}