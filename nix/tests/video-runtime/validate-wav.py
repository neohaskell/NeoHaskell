from pathlib import Path
import struct
import sys
import wave


path = Path(sys.argv[1])
content = path.read_bytes()
assert content[:4] == b"RIFF" and content[8:12] == b"WAVE", "expected a RIFF/WAVE file"
assert struct.unpack_from("<I", content, 4)[0] + 8 == len(content), "WAV size disagrees with header"
with wave.open(str(path), "rb") as audio:
    assert audio.getnchannels() == 1, "expected mono"
    assert audio.getsampwidth() == 2, "expected PCM16"
    assert audio.getframerate() == 16000, "expected 16 kHz"
    frames = audio.getnframes()
    assert 15000 <= frames <= 17000, "expected one second of audio"
    samples = audio.readframes(frames)
    assert len(samples) == frames * 2, "truncated PCM16 data"
    assert any(samples), "the tone was lost"
print(f"Validated {frames} mono PCM16 frames at 16 kHz")
