require "spec"
require "json"
require "../src/kino-vorbis"

private class NonSeekableIO < IO
  def initialize(@inner : IO)
  end

  def read(slice : Bytes) : Int32
    @inner.read(slice)
  end

  def write(slice : Bytes) : Nil
    @inner.write(slice)
  end
end

private def pearson_correlation(a : Slice(Float32), b : Slice(Float32)) : Float64
  n = Math.min(a.size, b.size)
  return 0.0 if n == 0

  sum_a = 0.0
  sum_b = 0.0
  n.times do |i|
    sum_a += a[i].to_f64
    sum_b += b[i].to_f64
  end
  mean_a = sum_a / n.to_f64
  mean_b = sum_b / n.to_f64

  num = 0.0
  den_a = 0.0
  den_b = 0.0
  n.times do |i|
    da = a[i].to_f64 - mean_a
    db = b[i].to_f64 - mean_b
    num += da * db
    den_a += da * da
    den_b += db * db
  end
  return 0.0 if den_a == 0.0 || den_b == 0.0
  num / Math.sqrt(den_a * den_b)
end

private def rms_amplitude(samples : Slice(Float32)) : Float64
  return 0.0 if samples.empty?
  sum_sq = 0.0
  samples.each { |sample| sum_sq += sample.to_f64 * sample.to_f64 }
  Math.sqrt(sum_sq / samples.size.to_f64)
end

private def generate_test_signal(frames : Int32, sample_rate : Int32, channels : Int32) : Slice(Float32)
  Slice(Float32).new(frames * channels) do |i|
    frame = i // channels
    ch = i % channels
    t = frame.to_f64 / sample_rate.to_f64

    env = 1.0
    if frame < 256
      env = frame.to_f64 / 256.0
    elsif frame > frames - 256
      env = (frames - frame).to_f64 / 256.0
    end

    base_freq = ch == 0 ? 440.0 : 554.37
    val = 0.42 * Math.sin(2.0 * Math::PI * base_freq * t) +
          0.22 * Math.sin(2.0 * Math::PI * (base_freq * 2.5) * t) +
          0.12 * Math.sin(2.0 * Math::PI * (1800.0 + 300.0 * ch) * t)

    t1 = frame - (frames // 3)
    if t1 >= 0 && t1 < 96
      val += 0.35 * Math.exp(-t1.to_f64 / 16.0) * Math.sin(2.0 * Math::PI * (3200.0 + 500.0 * ch) * t)
    end
    t2 = frame - (frames * 2 // 3)
    if t2 >= 0 && t2 < 96
      val += (ch == 0 ? 0.30 : -0.28) * Math.exp(-t2.to_f64 / 12.0) * Math.cos(2.0 * Math::PI * 4500.0 * t)
    end

    (val * env).clamp(-0.95, 0.95).to_f32
  end
end

private def decode_f32le_bytes(bytes : Bytes) : Slice(Float32)
  count = bytes.size // 4
  Slice(Float32).new(count) do |i|
    IO::ByteFormat::LittleEndian.decode(Float32, bytes[i * 4, 4])
  end
end

private def encode_f32le_bytes(samples : Slice(Float32)) : Bytes
  bytes = Bytes.new(samples.size * 4)
  samples.each_with_index do |sample, i|
    IO::ByteFormat::LittleEndian.encode(sample, bytes[i * 4, 4])
  end
  bytes
end

# Helper to build a minimal valid Ogg Vorbis stream exercising short/long block switching (256 <-> 2048),
# Floor 0 (Bark LSP), Residue 0 (strided VQ), ordered & sparse codebooks, lookup_type 2, and >10-bit codewords.
private def build_advanced_vorbis_test_stream(use_floor0 : Bool) : Bytes
  io = IO::Memory.new
  ogg = Kino::Ogg::Writer.new(io, serial_number: 42_u32)

  # Identification header: 1 channel, 48000 Hz, blocksize_0 = 256 (exp 8), blocksize_1 = 2048 (exp 11)
  id_io = IO::Memory.new
  id_io.write_byte(0x01_u8)
  id_io.write(Kino::Vorbis::VORBIS_MAGIC)
  IO::ByteFormat::LittleEndian.encode(0_u32, id_io)
  id_io.write_byte(1_u8)
  IO::ByteFormat::LittleEndian.encode(48_000_u32, id_io)
  IO::ByteFormat::LittleEndian.encode(0_i32, id_io)
  IO::ByteFormat::LittleEndian.encode(0_i32, id_io)
  IO::ByteFormat::LittleEndian.encode(0_i32, id_io)
  id_io.write_byte(0xB8_u8) # bs0 = 256 (8), bs1 = 2048 (11)
  id_io.write_byte(0x01_u8)
  ogg.write_packet(id_io.to_slice, 0_i64, bos: true, flush: true)

  # Comment header
  cm_io = IO::Memory.new
  cm_io.write_byte(0x03_u8)
  cm_io.write(Kino::Vorbis::VORBIS_MAGIC)
  IO::ByteFormat::LittleEndian.encode(4_u32, cm_io)
  cm_io.write("test".to_slice)
  IO::ByteFormat::LittleEndian.encode(0_u32, cm_io)
  cm_io.write_byte(0x01_u8)
  ogg.write_packet(cm_io.to_slice, 0_i64, flush: false)

  # Setup header with:
  # Book 0: ordered codebook (dim=2, entries=4, lengths=[2,2,2,2], lookup_type=2, sequence_p=true) -> for Floor 0 LSP
  # Book 1: single-entry codebook (dim=1, entries=1, len=1, lookup_type=0) -> Residue 0 classbook (1 class)
  # Book 2: sparse codebook with a 12-bit codeword (> FAST_BITS=10!) (dim=2, entries=16, 13 active entries, lookup_type=1)
  # Book 3: simple 2-entry book (dim=1, entries=2, lengths=[1,1], lookup_type=0)
  sw = Kino::Vorbis::BitWriter.new
  sw.write_bits(0x05, 8)
  sw.write_bytes(Kino::Vorbis::VORBIS_MAGIC)
  sw.write_bits(2, 8) # 3 codebooks (0, 1, 2)

  # Book 0: ordered, dim=2, entries=4, lengths=[2,2,2,2], lookup_type=1, sequence_p=true
  sw.write_bits(Kino::Vorbis::Codebook::SYNC_PATTERN, 24)
  sw.write_bits(2, 16) # dim
  sw.write_bits(4, 24) # entries
  sw.write_bits(1, 1)  # ordered
  sw.write_bits(1, 5)  # start length = 2 (stored as 1)
  sw.write_bits(4, 3)  # count = 4 (ilog(4) = 3 bits)
  sw.write_bits(1, 4)  # lookup_type = 1 (lattice; FFmpeg rejects type 2)
  sw.write_bits(Kino::Vorbis::BitMath.float32_pack(0.25), 32)
  sw.write_bits(Kino::Vorbis::BitMath.float32_pack(0.20), 32)
  sw.write_bits(1, 4) # value_bits = 2
  sw.write_bits(1, 1) # sequence_p = true
  # lookup1_values(4, 2) = 2 multiplicands (each 2 bits)
  [1, 2].each { |mult| sw.write_bits(mult, 2) }

  # Book 1: single-entry classbook (dim=1, entries=1, len=1, lookup_type=0)
  sw.write_bits(Kino::Vorbis::Codebook::SYNC_PATTERN, 24)
  sw.write_bits(1, 16)
  sw.write_bits(1, 24)
  sw.write_bits(0, 1) # unordered
  sw.write_bits(0, 1) # not sparse
  sw.write_bits(0, 5) # length = 1
  sw.write_bits(0, 4) # lookup_type = 0

  # Book 2: sparse codebook with lengths up to 12 bits (> FAST_BITS=10)
  # Active lengths: [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 12] -> Kraft sum = 1!
  # Spread across 16 entries (3 sparse unused entries at indices 1, 5, 10)
  b2_lengths = [1_u8, 0_u8, 2_u8, 3_u8, 4_u8, 0_u8, 5_u8, 6_u8, 7_u8, 8_u8, 0_u8, 9_u8, 10_u8, 11_u8, 12_u8, 12_u8]
  b2_codes = Kino::Vorbis::Codebook.build_canonical_codewords(b2_lengths)
  sw.write_bits(Kino::Vorbis::Codebook::SYNC_PATTERN, 24)
  sw.write_bits(2, 16)  # dim = 2
  sw.write_bits(16, 24) # entries = 16
  sw.write_bits(0, 1)   # unordered
  sw.write_bits(1, 1)   # sparse = true
  b2_lengths.each do |len|
    if len == 0_u8
      sw.write_bits(0, 1)
    else
      sw.write_bits(1, 1)
      sw.write_bits(len.to_i32 - 1, 5)
    end
  end
  sw.write_bits(1, 4) # lookup_type = 1
  sw.write_bits(Kino::Vorbis::BitMath.float32_pack(-1.5), 32)
  sw.write_bits(Kino::Vorbis::BitMath.float32_pack(1.0), 32)
  sw.write_bits(1, 4) # value_bits = 2
  sw.write_bits(0, 1) # sequence_p = false
  # lookup1_values(16, 2) = 4 multiplicands -> values: -1.5, -0.5, +0.5, +1.5
  [0, 1, 2, 3].each { |mult| sw.write_bits(mult, 2) }

  # Time domain transforms (1 zero)
  sw.write_bits(0, 6)
  sw.write_bits(0, 16)

  # Floors (1 floor: either Floor 0 or Floor 1)
  sw.write_bits(0, 6)
  if use_floor0
    sw.write_bits(0, 16)      # Floor type 0
    sw.write_bits(4, 8)       # order = 4 (even)
    sw.write_bits(48_000, 16) # rate
    sw.write_bits(128, 16)    # bark_map_size
    sw.write_bits(6, 6)       # amplitude_bits = 6
    sw.write_bits(40, 8)      # amplitude_offset = 40 dB
    sw.write_bits(0, 4)       # 1 book
    sw.write_bits(0, 8)       # book 0
  else
    sw.write_bits(1, 16) # Floor type 1
    sw.write_bits(0, 5)  # 0 partitions (flat/linear line from x=0 to x=1024)
    sw.write_bits(0, 2)  # multiplier = 1 (range = 256)
    sw.write_bits(10, 4) # rangebits = 10
  end

  # Residues (1 Residue Type 0, strided VQ!)
  sw.write_bits(0, 6)
  sw.write_bits(0, 16)  # Residue type 0
  sw.write_bits(0, 24)  # begin = 0
  sw.write_bits(64, 24) # end = 64
  sw.write_bits(15, 24) # partition_size = 16 (4 partitions)
  sw.write_bits(0, 6)   # classifications = 1
  sw.write_bits(1, 8)   # classbook = Book 1
  sw.write_bits(1, 3)   # cascade[0] low = 0b001 (pass 0 active)
  sw.write_bits(0, 1)   # no high bits
  sw.write_bits(2, 8)   # books[0][0] = Book 2

  # Mappings (1 Mapping 0, 1 submap, no coupling)
  sw.write_bits(0, 6)
  sw.write_bits(0, 16)
  sw.write_bits(0, 1)
  sw.write_bits(0, 1)
  sw.write_bits(0, 2)
  sw.write_bits(0, 8)
  sw.write_bits(0, 8)
  sw.write_bits(0, 8)

  # Modes: Mode 0 = short (256), Mode 1 = long (2048)
  sw.write_bits(1, 6) # 2 modes
  # Mode 0 (short)
  sw.write_bits(0, 1)
  sw.write_bits(0, 16)
  sw.write_bits(0, 16)
  sw.write_bits(0, 8)
  # Mode 1 (long)
  sw.write_bits(1, 1)
  sw.write_bits(0, 16)
  sw.write_bits(0, 16)
  sw.write_bits(0, 8)

  sw.write_bits(1, 1) # framing flag
  ogg.write_packet(sw.to_slice, 0_i64, flush: true)

  # Sequence of modes exercising ALL 4 window transitions:
  # long -> long -> short -> short -> long -> long
  # Tuple: {mode_idx, prev_flag, next_flag}
  packet_plan = [
    {1, true, true},
    {1, true, false},
    {0, false, false},
    {0, false, false},
    {1, false, true},
    {1, true, true},
  ]

  granule = 0_i64
  prev_n = 0
  b0_codes = Kino::Vorbis::Codebook.build_canonical_codewords([2_u8, 2_u8, 2_u8, 2_u8])

  packet_plan.each_with_index do |(mode_idx, prev_flag, next_flag), pkt_i|
    pw = Kino::Vorbis::BitWriter.new
    pw.write_bits(0, 1)        # audio packet
    pw.write_bits(mode_idx, 1) # 2 modes -> 1 bit
    if mode_idx == 1
      pw.write_bits(prev_flag ? 1 : 0, 1)
      pw.write_bits(next_flag ? 1 : 0, 1)
    end

    # Floor packet
    if use_floor0
      pw.write_bits(20, 6) # amplitude > 0
      # booknumber: ilog(1) = 1 bit -> value 0
      pw.write_bits(0, 1)
      # 2 VQ vectors from Book 0 (dim=2 -> order=4)
      2.times do |k|
        sym = (pkt_i + k) % 4
        pw.write_bits(Kino::Vorbis::BitMath.bit_reverse(b0_codes[sym], 2), 2)
      end
    else
      pw.write_bits(1, 1)   # nonzero
      pw.write_bits(220, 8) # y[0]
      pw.write_bits(180, 8) # y[1]
    end

    # Residue 0 packet: 4 partitions, partition_size=16, dim=2 -> step=8 codewords per partition
    # Exercise 12-bit codewords (indices 14 and 15 in Book 2!) as well as short codewords!
    active_syms = [0, 2, 3, 4, 6, 7, 8, 9, 11, 12, 13, 14, 15]
    4.times do |part|
      pw.write_bits(0, 1) # Book 1 classbook single-entry codeword (len 1)
      8.times do |k|
        sym = active_syms[(pkt_i * 5 + part * 3 + k) % active_syms.size]
        len = b2_lengths[sym].to_i32
        pw.write_bits(Kino::Vorbis::BitMath.bit_reverse(b2_codes[sym], len), len)
      end
    end

    curr_n = mode_idx == 1 ? 2048 : 256
    if pkt_i > 0
      granule += ((prev_n + curr_n) >> 2).to_i64
    end
    prev_n = curr_n

    is_eos = pkt_i == packet_plan.size - 1
    ogg.write_packet(pw.to_slice, granule, eos: is_eos, flush: true)
  end

  io.to_slice
end

describe Kino::Vorbis do
  it "matches direct O(N^2) IMDCT and forward MDCT definitions" do
    n = 128
    half = n // 2
    mdct = Kino::Vorbis::MDCT.new(n)
    spec = Slice(Float64).new(half) { |k| Math.sin(k.to_f64 * 0.7 + 0.3) }
    fast_out = Slice(Float64).new(n, 0.0)
    mdct.inverse(spec, fast_out, scale: 1.0)

    n.times do |i|
      direct = 0.0
      half.times do |k|
        angle = (2.0 * Math::PI / n.to_f64) * (i.to_f64 + 0.5 + n.to_f64 * 0.25) * (k.to_f64 + 0.5)
        direct += spec[k] * Math.cos(angle)
      end
      (fast_out[i] - direct).abs.should be < 1e-10
    end

    time_in = Slice(Float64).new(n) { |i| Math.cos(i.to_f64 * 0.31) }
    fast_spec = Slice(Float64).new(half, 0.0)
    mdct.forward(time_in, fast_spec, imdct_scale: 1.0)

    scale = 4.0 / n.to_f64
    half.times do |k|
      direct = 0.0
      n.times do |i|
        angle = (2.0 * Math::PI / n.to_f64) * (i.to_f64 + 0.5 + n.to_f64 * 0.25) * (k.to_f64 + 0.5)
        direct += time_in[i] * Math.cos(angle)
      end
      (fast_spec[k] - direct * scale).abs.should be < 1e-10
    end
  end

  it "round-trips mono and stereo PCM over seekable and non-seekable IOs" do
    [{44_100, 1, 18_500}, {48_000, 2, 21_333}].each do |sample_rate, channels, frames|
      samples = generate_test_signal(frames, sample_rate, channels)
      encoded = Kino::Vorbis.encode(samples, sample_rate: sample_rate, channels: channels)

      decoded = Kino::Vorbis.decode(encoded)
      decoded.sample_rate.should eq(sample_rate)
      decoded.channels.should eq(channels)
      decoded.frames.should eq(frames)

      corr = pearson_correlation(samples, decoded.samples)
      corr.should be > 0.99
      (rms_amplitude(decoded.samples) / rms_amplitude(samples)).should be_close(1.0, 0.03)

      # Streaming decode on NonSeekableIO
      non_seek = NonSeekableIO.new(IO::Memory.new(encoded))
      dec = Kino::Vorbis::Decoder.new(non_seek)
      dec.total_frames.should be_nil
      dec.sample_rate.should eq(sample_rate)
      dec.channels.should eq(channels)

      streamed = Array(Float32).new
      buf = Slice(Float32).new(333 * channels)
      loop do
        got = dec.read(buf)
        break if got == 0
        (got * channels).times { |i| streamed << buf[i] }
      end
      dec.current_frame.should eq(frames.to_i64)
      streamed.size.should eq(decoded.samples.size)
      streamed.each_with_index do |v, i|
        (v - decoded.samples[i]).abs.should be < 1e-6_f32
      end
    end
  end

  it "handles short, empty, and silent streams cleanly" do
    empty_ogg = Kino::Vorbis.encode(Slice(Float32).empty, sample_rate: 48_000, channels: 2)
    empty_dec = Kino::Vorbis.decode(empty_ogg)
    empty_dec.frames.should eq(0)

    short_pcm = generate_test_signal(333, 44_100, 1)
    short_ogg = Kino::Vorbis.encode(short_pcm, sample_rate: 44_100, channels: 1)
    short_dec = Kino::Vorbis.decode(short_ogg)
    short_dec.frames.should eq(333)
    pearson_correlation(short_pcm, short_dec.samples).should be > 0.98

    silent_pcm = Slice(Float32).new(4096 * 2, 0.0_f32)
    silent_ogg = Kino::Vorbis.encode(silent_pcm, sample_rate: 48_000, channels: 2)
    silent_dec = Kino::Vorbis.decode(silent_ogg)
    silent_dec.frames.should eq(4096)
    rms_amplitude(silent_dec.samples).should be < 1e-6
  end

  it "produces Ogg Vorbis streams that ffmpeg and ffprobe decode with zero errors and >0.98 correlation" do
    ffmpeg = Process.find_executable("ffmpeg")
    ffprobe = Process.find_executable("ffprobe")
    next unless ffmpeg && ffprobe

    [{44_100, 1, 22_050}, {48_000, 2, 24_000}].each do |sample_rate, channels, frames|
      samples = generate_test_signal(frames, sample_rate, channels)
      ogg_file = File.tempfile("kino-vorbis-enc", ".ogg")
      begin
        File.open(ogg_file.path, "wb") do |io|
          Kino::Vorbis.encode(io, samples, sample_rate: sample_rate, channels: channels)
        end

        probe_out = IO::Memory.new
        probe_err = IO::Memory.new
        st_probe = Process.run(
          ffprobe,
          ["-v", "error", "-show_streams", "-of", "json", ogg_file.path],
          output: probe_out,
          error: probe_err,
        )
        st_probe.success?.should be_true
        probe_err.to_s.strip.should eq("")

        parsed = JSON.parse(probe_out.to_s)
        stream = parsed["streams"][0]
        stream["codec_name"].as_s.should eq("vorbis")
        stream["sample_rate"].as_s.to_i.should eq(sample_rate)
        stream["channels"].as_i.should eq(channels)

        dec_out = IO::Memory.new
        dec_err = IO::Memory.new
        st_dec = Process.run(
          ffmpeg,
          ["-v", "error", "-i", ogg_file.path, "-f", "f32le", "-acodec", "pcm_f32le", "pipe:1"],
          output: dec_out,
          error: dec_err,
        )
        st_dec.success?.should be_true
        dec_err.to_s.strip.should eq("")

        ff_samples = decode_f32le_bytes(dec_out.to_slice)
        (ff_samples.size // channels).should eq(frames)
        corr = pearson_correlation(samples, ff_samples)
        corr.should be > 0.99
        (rms_amplitude(ff_samples) / rms_amplitude(samples)).should be_close(1.0, 0.03)
      ensure
        ogg_file.delete
      end
    end
  end

  it "decodes real ffmpeg Vorbis streams (coupling, Residue 2, seeking, NonSeekableIO) matching ffmpeg reference" do
    ffmpeg = Process.find_executable("ffmpeg")
    next unless ffmpeg

    enc_list = IO::Memory.new
    Process.run(ffmpeg, ["-hide_banner", "-encoders"], output: enc_list, error: Process::Redirect::Close)
    has_libvorbis = enc_list.to_s.includes?("libvorbis")

    configs =
      if has_libvorbis
        [{44_100, 1, 44_100, "5"}, {48_000, 2, 48_000, "6"}]
      else
        [{44_100, 2, 44_100, "192k"}, {48_000, 2, 48_000, "192k"}]
      end

    configs.each do |sample_rate, channels, frames, quality|
      pcm_in = generate_test_signal(frames, sample_rate, channels)
      raw_file = File.tempfile("kino-vorbis-src", ".f32")
      ogg_file = File.tempfile("kino-vorbis-ff", ".ogg")
      begin
        File.write(raw_file.path, encode_f32le_bytes(pcm_in))

        codec_args =
          if has_libvorbis
            ["-c:a", "libvorbis", "-q:a", quality]
          else
            ["-c:a", "vorbis", "-strict", "-2", "-b:a", quality]
          end

        err = IO::Memory.new
        st_enc = Process.run(
          ffmpeg,
          [
            "-y", "-v", "error",
            "-f", "f32le", "-ar", sample_rate.to_s, "-ac", channels.to_s, "-i", raw_file.path,
            *codec_args,
            "-metadata", "TITLE=GarnetVorbisTest",
            "-metadata", "ARTIST=Kino",
            ogg_file.path,
          ],
          output: Process::Redirect::Close,
          error: err,
        )
        st_enc.success?.should be_true
        err.to_s.strip.should eq("")

        # Reference C decode from ffmpeg (-cpuflags 0 avoids upstream FFmpeg 8.1 ARM64 NEON coupling bug)
        ref_out = IO::Memory.new
        st_ref = Process.run(
          ffmpeg,
          ["-v", "error", "-cpuflags", "0", "-i", ogg_file.path, "-f", "f32le", "-acodec", "pcm_f32le", "pipe:1"],
          output: ref_out,
          error: err,
        )
        st_ref.success?.should be_true
        ref_pcm = decode_f32le_bytes(ref_out.to_slice)

        # Decode using Kino::Vorbis::Decoder on seekable File
        expected_total : Int64? = nil
        decoded = File.open(ogg_file.path, "rb") do |io|
          dec = Kino::Vorbis::Decoder.new(io)
          dec.sample_rate.should eq(sample_rate)
          dec.channels.should eq(channels)
          dec.comments["TITLE"].should eq("GarnetVorbisTest")
          dec.comments["ARTIST"].should eq("Kino")
          expected_total = dec.total_frames
          dec.decode_all
        end

        expected_total.should eq(decoded.frames.to_i64)
        (decoded.frames - frames).abs.should be <= 256
        # Compare against ffmpeg's reference decode (ffmpeg's oggparsevorbis may trim
        # up to blocksize_0/2 = 128 frames differently on libvorbis)
        ref_frames = ref_pcm.size // channels
        (decoded.frames - ref_frames).abs.should be <= 256
        min_samples = Math.min(ref_pcm.size, decoded.samples.size)
        best_ref_corr = [0, (decoded.frames - ref_frames).abs].uniq.max_of do |frame_shift|
          shift = frame_shift * channels
          if decoded.samples.size >= ref_pcm.size + shift
            pearson_correlation(ref_pcm, decoded.samples[shift, ref_pcm.size])
          elsif ref_pcm.size >= decoded.samples.size + shift
            pearson_correlation(ref_pcm[shift, decoded.samples.size], decoded.samples)
          else
            pearson_correlation(ref_pcm[0, min_samples], decoded.samples[0, min_samples])
          end
        end
        best_ref_corr.should be > 0.999
        (rms_amplitude(decoded.samples) / rms_amplitude(ref_pcm)).should be_close(1.0, 0.01)

        # Decode using NonSeekableIO and verify bit-exact match with seekable decode
        ogg_bytes = File.read(ogg_file.path).to_slice
        non_seek_decoded = Kino::Vorbis.decode(NonSeekableIO.new(IO::Memory.new(ogg_bytes)))
        non_seek_decoded.frames.should eq(decoded.frames)
        non_seek_decoded.samples.size.times do |i|
          (non_seek_decoded.samples[i] - decoded.samples[i]).abs.should be < 1e-6_f32
        end

        # Verify sample-accurate seeking (0, forward, near-end, backward)
        File.open(ogg_file.path, "rb") do |io|
          dec = Kino::Vorbis::Decoder.new(io)
          [0_i64, 1500_i64, 18_500_i64, (decoded.frames - 2000).to_i64, 9000_i64].each do |target|
            dec.seek(target)
            dec.current_frame.should eq(target)
            probe_frames = 512
            buf = Slice(Float32).new(probe_frames * channels)
            got = dec.read(buf)
            got.should eq(probe_frames)

            expected = decoded.samples[(target.to_i32 * channels), probe_frames * channels]
            seek_corr = pearson_correlation(expected, buf)
            seek_corr.should be > 0.999
            buf.size.times do |k|
              (buf[k] - expected[k]).abs.should be < 1e-4_f32
            end
          end
        end
      ensure
        raw_file.delete
        ogg_file.delete
      end
    end
  end

  it "decodes Floor 0, Residue 0, short/long block switching, ordered/sparse/12-bit codebooks matching ffmpeg" do
    ffmpeg = Process.find_executable("ffmpeg")
    next unless ffmpeg

    [false, true].each do |use_floor0|
      ogg_bytes = build_advanced_vorbis_test_stream(use_floor0)
      ogg_file = File.tempfile("kino-vorbis-adv", ".ogg")
      begin
        File.write(ogg_file.path, ogg_bytes)

        ref_out = IO::Memory.new
        ref_err = IO::Memory.new
        st = Process.run(
          ffmpeg,
          ["-v", "error", "-cpuflags", "0", "-i", ogg_file.path, "-f", "f32le", "-acodec", "pcm_f32le", "pipe:1"],
          output: ref_out,
          error: ref_err,
        )
        ref_err.to_s.strip.should eq("")
        st.success?.should be_true

        ref_pcm = decode_f32le_bytes(ref_out.to_slice)
        decoded = Kino::Vorbis.decode(ogg_bytes)

        decoded.frames.should eq(ref_pcm.size)
        decoded.frames.should eq(3328) # 1024 + 576 + 128 + 576 + 1024
        corr = pearson_correlation(ref_pcm, decoded.samples)
        corr.should be > 0.9999
        (rms_amplitude(decoded.samples) / rms_amplitude(ref_pcm)).should be_close(1.0, 0.005)
      ensure
        ogg_file.delete
      end
    end
  end

  it "parses and decodes explicit VQ lookup_type 2 codebooks with sequence_p" do
    bw = Kino::Vorbis::BitWriter.new
    bw.write_bits(Kino::Vorbis::Codebook::SYNC_PATTERN, 24)
    bw.write_bits(3, 16) # dim = 3
    bw.write_bits(2, 24) # entries = 2
    bw.write_bits(0, 1)  # unordered
    bw.write_bits(0, 1)  # not sparse
    bw.write_bits(0, 5)  # entry 0 len = 1
    bw.write_bits(0, 5)  # entry 1 len = 1
    bw.write_bits(2, 4)  # lookup_type = 2 (explicit)
    bw.write_bits(Kino::Vorbis::BitMath.float32_pack(1.0), 32)
    bw.write_bits(Kino::Vorbis::BitMath.float32_pack(0.5), 32)
    bw.write_bits(1, 4) # value_bits = 2
    bw.write_bits(1, 1) # sequence_p = true
    # Entry 0 mults: [0, 1, 2] -> vals: [1.0, 1.0 + 1.5 = 2.5, 2.5 + 2.0 = 4.5]
    # Entry 1 mults: [2, 0, 1] -> vals: [2.0, 2.0 + 1.0 = 3.0, 3.0 + 1.5 = 4.5]
    [0, 1, 2, 2, 0, 1].each { |mult| bw.write_bits(mult, 2) }

    book = Kino::Vorbis::Codebook.parse(Kino::Vorbis::BitReader.new(bw.to_slice))
    book.lookup_type.should eq(2)

    pkt = Kino::Vorbis::BitWriter.new
    pkt.write_bits(0, 1) # entry 0
    pkt.write_bits(1, 1) # entry 1
    pr = Kino::Vorbis::BitReader.new(pkt.to_slice)

    vec = Slice(Float64).new(3, 0.0)
    book.decode_vq_vector(pr, vec).should be_true
    vec[0].should be_close(1.0, 1e-6)
    vec[1].should be_close(2.5, 1e-6)
    vec[2].should be_close(4.5, 1e-6)

    book.decode_vq_vector(pr, vec).should be_true
    vec[0].should be_close(2.0, 1e-6)
    vec[1].should be_close(3.0, 1e-6)
    vec[2].should be_close(4.5, 1e-6)
  end
end
