object Image {
    def pngToDataUri(pngBytes: Array[Byte]): String = {
      val base64 = java.util.Base64.getEncoder.encodeToString(pngBytes)
      s"data:image/png;base64,$base64"
    }
}
