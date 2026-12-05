package techno

import scala.io.Source

val source = Source.fromResource("techno2.in")

type Stroopwafel = IndexedSeq[IndexedSeq[Char]]

val input: Seq[Stroopwafel] = {
    val linesIterator = source.getLines()
    val res = Seq.newBuilder[Stroopwafel]

    var currentStroopwafel = IndexedSeq.newBuilder[IndexedSeq[Char]]
    while linesIterator.hasNext do {
        val nextLine = linesIterator.next()
        if nextLine.isEmpty then {
            res.addOne(currentStroopwafel.result())
            currentStroopwafel = IndexedSeq.newBuilder[IndexedSeq[Char]]
        } else {
            currentStroopwafel.addOne(nextLine.toIndexedSeq)
        }
    }

    res.result()
}

type Point = (x: Int, y: Int)

def collectPoints(stroopwafel: Stroopwafel): IndexedSeq[Point] = {
    val res = IndexedSeq.newBuilder[(x: Int, y: Int)]

    for (x <- 0 until stroopwafel.head.size) {
        for (y <- 0 until stroopwafel.size) {
            if (stroopwafel(y)(x) == '*') {
                res.addOne((x, y))
            }
        }
    }

    res.result()
}

def distance(point1: Point, point2: Point): Int =
    Math.abs(point1.x - point2.x) + Math.abs(point1.y - point2.y)

type DistanceTable = Array[Array[Int]]

def buildDistanceTable(points: IndexedSeq[Point]): DistanceTable = {
    val table = Array.fill(points.size, points.size)(0)

    for (i <- 0 until points.size) {
        for (j <- 0 until points.size) {
            table(i)(j) = distance(points(i), points(j))
        }
    }

    table
}




object OpenTSP:

    def solve(distances: DistanceTable): (Long, List[Int]) = {

        val n = distances.length

        val states = 1 << n
        val fullMask = states - 1
        val size = states * n

        // Flat arrays:
        // Index = mask * n + vertex
        val dp = Array.fill[Long](size)(Long.MaxValue)

        val parent = Array.fill[Byte](size)((-1).toByte)

        // Every vertex can be the starting vertex.
        for i <- 0 until n do
            dp((1 << i) * n + i) = 0L

        // Held-Karp dynamic programming.
        for mask <- 1 until states do
            // mask: contains locations already visited.
            val maskOffset = mask * n
            for j <- 0 until n do {
                // j: index of location to visit next
                if (mask & (1 << j)) != 0 then
                    // location j is not already visited
                    val previousMask = mask ^ (1 << j)
                    if previousMask != 0 then
                        val previousOffset = previousMask * n
                        val currentIndex = maskOffset + j
                        for k <- 0 until n do
                            if (previousMask & (1 << k)) != 0 then
                                val previousCost = dp(previousOffset + k)
                                if previousCost != Long.MaxValue then
                                    val candidate = previousCost + distances(k)(j).toLong
                                    if candidate < dp(currentIndex) then
                                        dp(currentIndex) = candidate
                                        parent(currentIndex) = k.toByte
            }

        // Find optimal ending vertex.
        val fullOffset = fullMask * n

        var bestCost = Long.MaxValue
        var bestEnd = -1

        for j <- 0 until n do
            if dp(fullOffset + j) < bestCost then
                bestCost = dp(fullOffset + j)
                bestEnd = j

        // Reconstruct optimal route.
        var mask = fullMask
        var current = bestEnd

        var path = List.empty[Int]

        while current != -1 do
            path = current :: path
            val index = mask * n + current
            val previous = parent(index).toInt

            mask ^= (1 << current)
            current = previous

        (bestCost, path)
    }

def wireLength(stroopwafel: Stroopwafel): Long = {
    val points = collectPoints(stroopwafel)
    val distanceTable = buildDistanceTable(points)
    val (pathLength, path) = OpenTSP.solve(distanceTable)
    println("Wire length for single stroopwafel: " + pathLength)
    pathLength
}

@main def main2(): Unit = {
    println("Total: " + input.map(wireLength).sum)
}


//@main def testCollectPoints(): Unit = {
//    println(collectPoints(input.head))
//    println(collectPoints(input.head).size)
//}
//
//@main def testParsing(): Unit = {
//    for (stroopwafel <- input) {
//        stroopwafel.foreach(println)
//        println()
//    }
//}
//
//@main def testBuildDistanceTable(): Unit = {
//    val stroopwafel = input.head
//    println(java.util.Arrays.deepToString(buildDistanceTable(collectPoints(stroopwafel)).asInstanceOf[Array[Object]]))
//}
//
//@main def testSolveStroopwafel(): Unit = {
//    println(wireLength(input.head))
//}