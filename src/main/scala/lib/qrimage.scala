package lib.qrimage {
    
    import lib.qrimage.QRModule.{Black, White}
    import scala.annotation.tailrec
    
    enum QRModule {
        case White
        case Black
        case TBlack
        case TWhite
        case Info
    }
    
    object QRArray {
        
        import QRModule._
        
        val version = 4
        val width = ((version - 1) * 4) + 21
        
        val qrArr = Array.ofDim[QRModule](width, width)
        
        type QRArrType = Array[Array[QRModule]]
        
        val finderPattern = List(
            (1 to 7).map(_ => Black).toList,
            List(Black) ++ (1 to 5).map(_ => White) ++ List(Black),
            List(Black, White) ++ (1 to 3).map(_ => Black) ++ List(White, Black),
            List(Black, White) ++ (1 to 3).map(_ => Black) ++ List(White, Black),
            List(Black, White) ++ (1 to 3).map(_ => Black) ++ List(White, Black),
            List(Black) ++ (1 to 5).map(_ => White) ++ List(Black),
            (1 to 7).map(_ => Black).toList
        )
        
        val topLeftSeparatorCoords = (0 to 7).map(i => (i, 7)).toList ++ (0 to 6).map(i => (7, i)).toList
        
        def placeFinderPattern(startRow: Int, startCol: Int, qrArr: QRArrType): QRArrType = {
            for row <- (0 to 6)
                col <- (0 to 6)
            yield qrArr(startRow + row)(startCol + col) = finderPattern(row)(col)
            
            qrArr
        }
        
        def placeAllFinderPatterns(qrArr: QRArrType): QRArrType = {
            placeFinderPattern(width - 7, 0, placeFinderPattern(0, 0, placeFinderPattern(0, width - 7, qrArr)))
        }
        
        def placeSeparatorPatterns(qrArr: QRArrType): QRArrType = {
            // place top left
            for (row, col) <- topLeftSeparatorCoords yield qrArr(row)(col) = White
            
            // place top right
            val topRightSeparatorCoords = topLeftSeparatorCoords.map((i, j) => (i, width - j - 1))
            for (row, col) <- topRightSeparatorCoords yield qrArr(row)(col) = White
            
            // place bottom left
            val bottomLeftSeparatorCoords = topLeftSeparatorCoords.map((i, j) => (width - i - 1, j))
            for (row, col) <- bottomLeftSeparatorCoords yield qrArr(row)(col) = White
            
            qrArr
        }
        
        val alignmentPattern = List(
            (1 to 5).map(_ => Black).toList,
            List(Black) ++ (1 to 3).map(_ => White) ++ List(Black),
            List(Black, White, Black, White, Black),
            List(Black) ++ (1 to 3).map(_ => White) ++ List(Black),
            (1 to 5).map(_ => Black).toList
        )
        
        def placeAlignmentPattern(qrArr: QRArrType): QRArrType = {
            // for version 4 there is only 1 alignment pattern with its center at (26, 26)
            // this means that the top left corner of the alignment pattern is at (24, 24)
            
            for row <- (0 to 4)
                col <- (0 to 4)
            yield qrArr(24 + row)(24 + col) =alignmentPattern(row)(col)
            
            qrArr
        }
        
        def placeTimingPatterns(qrArr: QRArrType): QRArrType = {
            for col <- (8 to (width - 8 - 1)) yield qrArr(6)(col) = if ((col - 8) % 2) == 0 then TBlack else TWhite
            
            for row <- (8 to (width - 8 - 1)) yield qrArr(row)(6) = if ((row - 8) % 2) == 0 then TBlack else TWhite
            
            qrArr
        }
        
        def placeDarkModule(qrArr: QRArrType): QRArrType = {
            qrArr((4 * version) + 9)(8) = Black
            
            qrArr
        }
        
        def placeInfoPatterns(qrArr: QRArrType): QRArrType = {
            
            for row <- (0 to 8) yield if (qrArr(row)(8) == null) then qrArr(row)(8) = Info
            
            for col <- (0 to 8) yield if (qrArr(8)(col) == null) then qrArr(8)(col) = Info
            
            for col <- ((width - 8) to (width - 1)) yield if (qrArr(8)(col) == null) then qrArr(8)(col) = Info
            
            for row <- ((width - 8) to (width - 1)) yield if (qrArr(row)(8) == null) then qrArr(row)(8) = Info
            
            qrArr
        }
        
        enum PlacementDirection {
            case Up
            case Down
        }
        
        enum PlacementLane {
            case Right
            case Left
        }
        
        case class Position(curRow: Int, curCol: Int, direction: PlacementDirection, lane: PlacementLane) {
            def next: Either[String, Position] = {
                direction match {
                    case PlacementDirection.Up => {
                        lane match {
                            case PlacementLane.Right => {
                                val nextRow = curRow
                                val nextCol = curCol - 1
                                
                                if nextCol < 0 then {
                                    //Left(s"Out of bounds! Current cell is on a row index < 0! CurRow: $curRow, CurCol: $curCol, Dir: ${this.direction}, Lane: ${this.lane}")
                                    val nextRow = curRow - 1
                                    val nextCol = curCol
                                    
                                    Right(Position(nextRow, nextCol, this.direction, PlacementLane.Right))
                                }
                                else Right(Position(nextRow, nextCol, this.direction, PlacementLane.Left))
                            }
                            case PlacementLane.Left => {
                                val nextRow = curRow - 1
                                val nextCol = curCol + 1
                                
                                if nextRow < 0 then {
                                    val nextRow = curRow
                                    val nextCol = curCol - 1
                                    
                                    Right(Position(nextRow, nextCol, PlacementDirection.Down, PlacementLane.Right))
                                } else {
                                    Right(Position(nextRow, nextCol, this.direction, PlacementLane.Right))
                                }
                                
                            }
                        }
                    }
                    case PlacementDirection.Down => {
                        lane match {
                            case PlacementLane.Right => {
                                val nextRow = curRow
                                val nextCol = curCol - 1
                                
                                if nextCol < 0 then Left(s"Out of bounds! Current cell is on a row index < 0! CurRow: $curRow, CurCol: $curCol, Dir: ${this.direction}, Lane: ${this.lane}")
                                else Right(Position(nextRow, nextCol, this.direction, PlacementLane.Left))
                            }
                            
                            case PlacementLane.Left => {
                                val nextRow = curRow + 1
                                val nextCol = curCol + 1
                                
                                if nextRow >= width then {
                                    
                                    val nextRow = curRow
                                    val nextCol = curCol - 1
                                    
                                    if nextCol < 0 then Left("Out of bounds! Current cell is on a row index < 0!")
                                    else {
                                        Right(Position(nextRow, nextCol, PlacementDirection.Up, PlacementLane.Right))
                                    }
                                } else {
                                    Right(Position(nextRow, nextCol, this.direction, PlacementLane.Right))
                                }
                            }
                        }
                    }
                }
            }
            
            def nextValid(qrArr: QRArrType): Either[String, Position] = {
                
                val nextPos = this.next
                
                nextPos match {
                    case Left(s) => nextPos
                    case Right(p) => if (qrArr(p.curRow)(p.curCol) == null) then {
                        nextPos
                    } else {
                        p.nextValid(qrArr)
                    }
                }
            }
        }
        
        def placeDataBits(qrArr: QRArrType, message: String): QRArrType = {
            
            var pos = Position(width - 1, width - 1, PlacementDirection.Up, PlacementLane.Right)
            val qrMsg = message.map({
                case '1' => QRModule.Black
                case '0' => QRModule.White
            }).toList
            
            def go(l: List[QRModule]): QRArrType = {
                
                l match {
                    
                    case h :: t => {
                        
                        qrArr(pos.curRow)(pos.curCol) = h
                        
                        if t.nonEmpty then
                            
                            pos.nextValid(qrArr) match {
                                case Right(p) => pos = p
                                case Left(s) => {
                                    println(s)
                                    print(t)
                                    qrArr
                                }
                            }
                        
                            go(t)
                        
                        else
                            qrArr
                        
                    }
                    
                    case _ => ???
                    
                    }
                }
            
            go(qrMsg)
            
        }

    }
    
    object QRMask {
        
        import QRArray.*
        
        def apply
        
    }
    
}