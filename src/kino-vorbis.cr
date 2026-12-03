require "kino-ogg"

module Kino::Vorbis
  class Error < Exception
  end

  record Decoded, samples : Slice(Float32), sample_rate : Int32, channels : Int32 do
    def frames : Int32
      @channels > 0 ? @samples.size // @channels : 0
    end
  end

  def self.decode(io : IO) : Decoded
    decoder = Decoder.new(io)
    decoder.decode_all
  end

  def self.decode(bytes : Bytes) : Decoded
    decode(IO::Memory.new(bytes))
  end

  def self.encode(
    io : IO,
    samples : Slice(Float32),
    *,
    sample_rate : Int32 = 48_000,
    channels : Int32 = 2,
    serial_number : UInt32 = 1_u32,
  ) : Nil
    encoder = Encoder.new(io, sample_rate: sample_rate, channels: channels, serial_number: serial_number)
    encoder.write_interleaved(samples)
    encoder.finish
  end

  def self.encode(
    samples : Slice(Float32),
    *,
    sample_rate : Int32 = 48_000,
    channels : Int32 = 2,
    serial_number : UInt32 = 1_u32,
  ) : Bytes
    io = IO::Memory.new
    encode(io, samples, sample_rate: sample_rate, channels: channels, serial_number: serial_number)
    io.to_slice
  end
end

require "./kino-vorbis/bitstream"
require "./kino-vorbis/mdct"
require "./kino-vorbis/codebook"
require "./kino-vorbis/floor"
require "./kino-vorbis/residue"
require "./kino-vorbis/headers"
require "./kino-vorbis/decoder"
require "./kino-vorbis/encoder"
