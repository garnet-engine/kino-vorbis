# kino-vorbis

Pure-Crystal Vorbis I (Ogg Vorbis) streaming audio encoder and decoder operating on any Crystal `IO`, with zero C or FFmpeg runtime dependencies.

- **Decode (`Kino::Vorbis::Decoder`):** Full Vorbis I specification decoder supporting Floor 0 and Floor 1, Residue 0/1/2, polar stereo channel coupling, short/long block switching, fast FFT-based IMDCT, gapless EOS trimming, and sample-accurate seeking on seekable `IO`s (while also streaming cleanly from non-seekable `IO`s).
- **Encode (`Kino::Vorbis::Encoder`):** Pure-Crystal Vorbis I encoder writing spec-compliant Ogg Vorbis streams with Floor 1, Residue 1, canonical Huffman codebooks, and gapless Ogg framing decodable by both `Kino::Vorbis::Decoder` and `ffmpeg`/`libvorbis`.

## Usage

```crystal
require "kino-vorbis"

# Encode interleaved Float32 PCM to an IO
io = IO::Memory.new
Kino::Vorbis.encode(io, samples, sample_rate: 48_000, channels: 2)

# Decode from any IO
io.rewind
decoded = Kino::Vorbis.decode(io)
puts "#{decoded.frames} frames @ #{decoded.sample_rate}Hz (#{decoded.channels}ch)"

# Streaming decode & seeking
io.rewind
decoder = Kino::Vorbis::Decoder.new(io)
decoder.seek(24_000_i64)
buf = Slice(Float32).new(1024 * decoder.channels)
frames_read = decoder.read(buf)
```
