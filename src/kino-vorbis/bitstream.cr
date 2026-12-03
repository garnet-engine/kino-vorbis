module Kino::Vorbis
  module BitMath
    def self.ilog(value : Int32) : Int32
      return 0 if value <= 0
      bits = 0
      v = value
      while v > 0
        bits += 1
        v >>= 1
      end
      bits
    end

    def self.float32_unpack(packed : UInt32) : Float64
      mantissa = (packed & 0x001F_FFFF_u32).to_i64
      exponent = ((packed & 0x7FE0_0000_u32) >> 21).to_i32
      mantissa = -mantissa if (packed & 0x8000_0000_u32) != 0
      Math.ldexp(mantissa.to_f64, exponent - 788)
    end

    def self.float32_pack(value : Float64) : UInt32
      return 0_u32 if value == 0.0

      sign = value < 0.0 ? 0x8000_0000_u32 : 0_u32
      frac, exp = Math.frexp(value.abs)
      mantissa = (frac * 2_097_152.0).round.to_i64
      if mantissa >= 2_097_152_i64
        mantissa >>= 1
        exp += 1
      end

      biased_exp = (exp + 767).clamp(0, 1023)
      sign | (biased_exp.to_u32 << 21) | (mantissa.to_u32 & 0x001F_FFFF_u32)
    end

    def self.lookup1_values(entries : Int32, dimensions : Int32) : Int32
      return 0 if entries <= 0 || dimensions <= 0

      root = (entries.to_f64 ** (1.0 / dimensions.to_f64)).floor.to_i32
      root = 0 if root < 0
      while int_pow_le?(root + 1, dimensions, entries)
        root += 1
      end
      while root > 0 && !int_pow_le?(root, dimensions, entries)
        root -= 1
      end
      root
    end

    def self.int_pow_le?(base : Int32, exp : Int32, limit : Int32) : Bool
      acc = 1_i64
      b = base.to_i64
      lim = limit.to_i64
      exp.times do
        acc *= b
        return false if acc > lim
      end
      acc <= lim
    end

    def self.bit_reverse(code : UInt32, length : Int32) : UInt32
      result = 0_u32
      c = code
      length.times do
        result = (result << 1) | (c & 1_u32)
        c >>= 1
      end
      result
    end

    def self.vorbis_slope(x : Float64, n : Float64) : Float64
      s = Math.sin((x + 0.5) / n * (Math::PI * 0.5))
      Math.sin(Math::PI * 0.5 * s * s)
    end
  end

  class BitReader
    getter? overread : Bool = false

    @data : Bytes
    @byte_pos : Int32 = 0
    @bit_buf : UInt64 = 0_u64
    @bit_count : Int32 = 0

    def initialize(@data : Bytes)
    end

    def remaining_bits : Int32
      return 0 if @overread
      (@data.size - @byte_pos) * 8 + @bit_count
    end

    def eof? : Bool
      @overread || (@byte_pos >= @data.size && @bit_count == 0)
    end

    def read_bits(count : Int32) : UInt32
      return 0_u32 if count <= 0
      return 0_u32 if @overread

      refill if @bit_count < count
      if @bit_count < count
        @overread = true
        @bit_buf = 0_u64
        @bit_count = 0
        return 0_u32
      end

      mask = count == 32 ? 0xFFFF_FFFF_u64 : ((1_u64 << count) - 1_u64)
      value = (@bit_buf & mask).to_u32
      @bit_buf >>= count
      @bit_count -= count
      value
    end

    def read_bits_i32(count : Int32) : Int32
      read_bits(count).to_i32
    end

    def read_bit : Int32
      return -1 if @overread

      refill if @bit_count == 0
      if @bit_count == 0
        @overread = true
        return -1
      end

      bit = (@bit_buf & 1_u64).to_i32
      @bit_buf >>= 1
      @bit_count -= 1
      bit
    end

    def peek_bits(count : Int32) : UInt32
      return 0_u32 if count <= 0 || @overread
      refill if @bit_count < count
      mask = count == 32 ? 0xFFFF_FFFF_u64 : ((1_u64 << count) - 1_u64)
      (@bit_buf & mask).to_u32
    end

    def consume_bits(count : Int32) : Bool
      return true if count <= 0
      return false if @overread

      refill if @bit_count < count
      if @bit_count < count
        @overread = true
        @bit_buf = 0_u64
        @bit_count = 0
        return false
      end

      @bit_buf >>= count
      @bit_count -= count
      true
    end

    def read_bytes(count : Int32) : Bytes
      result = Bytes.new(count)
      count.times do |i|
        val = read_bits(8)
        break if @overread
        result[i] = val.to_u8
      end
      result
    end

    def mark_overread : Nil
      @overread = true
      @bit_buf = 0_u64
      @bit_count = 0
    end

    @[AlwaysInline]
    private def refill : Nil
      ptr = @data.to_unsafe
      size = @data.size
      while @bit_count <= 56 && @byte_pos < size
        @bit_buf |= ptr[@byte_pos].to_u64 << @bit_count
        @byte_pos += 1
        @bit_count += 8
      end
    end
  end

  class BitWriter
    @io : IO::Memory
    @bit_buf : UInt64 = 0_u64
    @bit_count : Int32 = 0

    def initialize(initial_capacity : Int32 = 256)
      @io = IO::Memory.new(initial_capacity)
    end

    def write_bits(value : UInt32 | Int32, count : Int32) : Nil
      return if count <= 0

      mask = count == 32 ? 0xFFFF_FFFF_u64 : ((1_u64 << count) - 1_u64)
      @bit_buf |= (value.to_u64 & mask) << @bit_count
      @bit_count += count

      while @bit_count >= 8
        @io.write_byte((@bit_buf & 0xFF_u64).to_u8)
        @bit_buf >>= 8
        @bit_count -= 8
      end
    end

    def write_bytes(bytes : Bytes) : Nil
      if @bit_count == 0
        @io.write(bytes)
      else
        bytes.each { |byte| write_bits(byte.to_u32, 8) }
      end
    end

    def to_slice : Bytes
      if @bit_count > 0
        @io.write_byte((@bit_buf & 0xFF_u64).to_u8)
        @bit_buf = 0_u64
        @bit_count = 0
      end
      @io.to_slice
    end
  end
end
