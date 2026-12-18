package io.github.nafg.dialoguestate.probes

import java.nio.{ByteBuffer, ByteOrder}

object Wav {

  /** A WAV file of a tone of `hz` for `seconds`, as 8 kHz 16-bit mono PCM */
  def tone(hz: Int, seconds: Int): Array[Byte] = {
    val samples = 8000 * seconds
    val buffer  = ByteBuffer.allocate(44 + samples * 2).order(ByteOrder.LITTLE_ENDIAN)
    buffer.put("RIFF".getBytes).putInt(36 + samples * 2).put("WAVE".getBytes)
    buffer.put("fmt ".getBytes).putInt(16).putShort(1).putShort(1).putInt(8000).putInt(16000).putShort(2).putShort(16)
    buffer.put("data".getBytes).putInt(samples * 2)
    for (i <- 0 until samples) buffer.putShort((math.sin(2 * math.Pi * hz * i / 8000) * 8000).toShort)
    buffer.array
  }
}
