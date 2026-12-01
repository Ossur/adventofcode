import java.io.File

var letterCount = 0
var lineCount = 0

fun eucledian_modulus(a: Int, m: Int): Int = ((a % m) + m) % m


fun readInputAndCount(inputname: String): Int {
	var clicks = 50
	var onZero = 0
	File(inputname).forEachLine { line ->
		val num = line.substring(1).toInt()
		clicks = when(line[0]) {
			'L' -> clicks - num
			'R' -> clicks + num
			else -> clicks
		}
		clicks = eucledian_modulus(clicks, 100)
		if (clicks == 0){
			onZero++
		}
	}
	return onZero
}


println(readInputAndCount("./Day1_testinput.txt"))
println(readInputAndCount("./Day1_input.txt"))



fun readInputAndCountZeroHits(inputname: String): Int {
	var clicks = 50
	var onZero = 0
	File(inputname).forEachLine { line ->
		val num = line.substring(1).toInt()
		val wasZero = clicks == 0
		clicks = when(line[0]) {
			'L' -> clicks - num
			'R' -> clicks + num
			else -> clicks
		}
		clicks = when {
			clicks < 0 -> {
				if (!wasZero) {
					onZero++ //otherwise, this Zero get's double counted
				}
				onZero += (clicks.div(-100))
				eucledian_modulus(clicks, 100)
			}
			clicks >= 100 -> {
				onZero += (clicks.div(100))
				eucledian_modulus(clicks, 100)
			}
			clicks == 0 -> {
				onZero++
				clicks
			}
			else -> {
				clicks
			}
		}

	}
	return onZero
}


println(readInputAndCountZeroHits("./Day1_testinput.txt"))
println(readInputAndCountZeroHits("./Day1_input.txt"))
