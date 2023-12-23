import lib.qrdata.{ErrorCorrectionLevel, QR}
import lib.qrdata.QRBitStringFuncs.*
import lib.errorCorrection.*
import lib.qrimage.*

object main extends App {
    
    val s = "https://blog.thoughtsrecurring.com"
    val dat = QR(s)
    
    println(dat)
    println(dat.data)
    println(getQRCharCountBitString(dat))
    
    val dataBitString = getDataBitString(dat)
    val l = getErrorCorrectionLevel(dat).get
    val allCodeWords = getFullDataCodeWords(dat)
    println(l)

    
    val bitStringWithEC = generateBinaryStringWithErrorCorrection(allCodeWords,
        l.generatorPolyExponents,
        l.nCodeWords / l.nBlocks,
        l.nBlocks)
    
    println(bitStringWithEC)
    
    val x = QRArray.placeInfoPatterns(
        QRArray.placeDarkModule(
            QRArray.placeTimingPatterns(
                QRArray.placeAlignmentPattern(
                    QRArray.placeSeparatorPatterns(
                        QRArray.placeAllFinderPatterns(QRArray.qrArr)
                    )
                )
            )
        )
    )
    
    val xWithData = QRArray.placeDataBits(x, bitStringWithEC)
    
    print(xWithData.map(_.mkString(",")).mkString("\n"))
}
