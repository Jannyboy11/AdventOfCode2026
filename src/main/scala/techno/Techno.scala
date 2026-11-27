package techno

@main def main(): Unit = {
    println(calculateUsingDiameter(10))
    println(calculateUsingDiameter(42))
}

def calculateUsingDiameter(diameter: Int): Double = {
    assert(diameter % 2 == 0)
    calculateUsingRadius(diameter / 2)
}

def calculateUsingRadius(radius: Int): Double = {
    val circleArea = Math.PI * radius * radius
    val borderCellsOutsideArea = 4 * quadrantRequestedArea(radius)
    Math.ceil(circleArea / borderCellsOutsideArea)
}

def quadrantSquareArea(radius: Int): Int = radius * radius
def quadrantCircleArea(radius: Int): Double = Math.PI * radius * radius / 4

def quadrantRequestedArea(radius: Int): Double = {
    var area = quadrantSquareArea(radius).toDouble
    area -= quadrantCircleArea(radius)
    area -= lowerRiemannSum(radius)
    area
}

def yCoord(r: Int, x: Int): Int =
    (r - Math.sqrt(r * r - x * x)).toInt // to .toInt instead of floor.

def lowerRiemannSum(radius: Int): Int = {
    var sum = 0
    for x <- 1 until radius do
        sum += yCoord(radius, x)
    sum
}

