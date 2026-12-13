"""Decode a local recording with Cohere Nano and whisper.cpp's default Silero VAD."""

import argparse
import array
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import wave

RATE = 16000
WIDTH = 2
PAUSE_SAMPLES = RATE // 10


def filter_speech(wav_path, pcm, detector, model, threads):
    """Build the same speech-only waveform as whisper.cpp's default VAD."""
    report = subprocess.run(
        [
            detector, "--no-prints", "--threads", str(threads),
            "--vad-model", model, "--file", wav_path,
        ],
        check=True, stdout=subprocess.PIPE, text=True,
    ).stdout
    count = re.search(r"Detected (\d+) speech segments:", report)
    spans = re.findall(r"start = (\d+\.\d+), end = (\d+\.\d+)", report)
    if count is None or int(count[1]) != len(spans):
        raise ValueError("Unexpected output from the Silero speech detector")

    chunks = []
    last_sample = len(pcm) // WIDTH - 1
    for index, (start, end) in enumerate(spans):
        first = min(round(float(start) * RATE / 100), last_sample)
        last = round(float(end) * RATE / 100)
        if index < len(spans) - 1:
            last += PAUSE_SAMPLES
        last = min(last, last_sample)
        if first < last:
            chunks.append(pcm[first * WIDTH:last * WIDTH])
    return bytes(PAUSE_SAMPLES * WIDTH).join(chunks)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runtime", required=True, type=Path)
    parser.add_argument("--model", required=True, type=Path)
    parser.add_argument("--vad", required=True)
    parser.add_argument("--vad-model", required=True, type=Path)
    parser.add_argument("--language", required=True)
    parser.add_argument("--threads", required=True, type=int)
    parser.add_argument("--backend", required=True, choices=("cpu", "vulkan"))
    parser.add_argument("input", type=Path)
    args = parser.parse_args()

    with tempfile.TemporaryDirectory(prefix="cohere-dictation-") as directory:
        wav_path = Path(directory) / "audio.wav"
        subprocess.run(
            [
                "ffmpeg", "-nostdin", "-v", "error", "-i", args.input,
                "-map", "0:a:0", "-ac", "1", "-ar", str(RATE),
                "-c:a", "pcm_s16le", wav_path,
            ],
            check=True,
        )
        with wave.open(str(wav_path), "rb") as wav:
            pcm = wav.readframes(wav.getnframes())
        if not pcm:
            return
        pcm = filter_speech(wav_path, pcm, args.vad, args.vad_model, args.threads)
    if not pcm:
        return

    samples = array.array("h", pcm)
    if sys.byteorder == "big":
        samples.byteswap()
    pcm = array.array("f", (sample / 32768 for sample in samples)).tobytes()
    sys.path.insert(0, str(args.runtime / "python"))
    os.environ["TRANSCRIBE_LIBRARY"] = str(args.runtime / "native" / "libtranscribe.so")
    import transcribe_cpp

    with transcribe_cpp.Model(args.model, backend=args.backend) as model:
        with model.session(n_threads=args.threads) as session:
            result = session.run(
                pcm, language=None if args.language == "auto" else args.language,
                timestamps="none", transcript_style="verbatim",
            )
    print(result.text.strip())


if __name__ == "__main__":
    main()
