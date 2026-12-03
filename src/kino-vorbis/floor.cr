module Kino::Vorbis
  FLOOR1_FROM_DB_LOOKUP = StaticArray(Float64, 256).new do |i|
    Math.exp((i - 255).to_f64 * 0.546875 * 0.11512925).to_f32.to_f64
  end

  FLOOR1_RANGES = StaticArray[256, 128, 86, 64]

  abstract class FloorPacket
  end

  class Floor0Packet < FloorPacket
    getter amplitude : Int32
    getter coefficients : Array(Float64)

    def initialize(@amplitude : Int32, @coefficients : Array(Float64))
    end
  end

  class Floor1Packet < FloorPacket
    getter y_values : Array(Int32)

    def initialize(@y_values : Array(Int32))
    end
  end

  abstract class Floor
    abstract def decode_packet(reader : BitReader, codebooks : Array(Codebook)) : FloorPacket?
    abstract def synthesize(packet : FloorPacket, output : Slice(Float64), n : Int32) : Nil
  end

  class Floor0 < Floor
    getter order : Int32
    getter rate : Int32
    getter bark_map_size : Int32
    getter amplitude_bits : Int32
    getter amplitude_offset : Int32
    getter book_list : Array(Int32)

    @map_cache : Hash(Int32, Array(Int32))

    def self.parse(reader : BitReader, codebook_count : Int32) : Floor0
      order = reader.read_bits_i32(8)
      rate = reader.read_bits_i32(16)
      bark_map_size = reader.read_bits_i32(16)
      amplitude_bits = reader.read_bits_i32(6)
      amplitude_offset = reader.read_bits_i32(8)
      number_of_books = reader.read_bits_i32(4) + 1
      book_list = Array(Int32).new(number_of_books) do
        book = reader.read_bits_i32(8)
        raise Error.new("Floor 0 codebook index out of range: #{book}") if book >= codebook_count
        book
      end
      raise Error.new("Unexpected EOF in Floor 0 header") if reader.overread?
      raise Error.new("Invalid Floor 0 parameters") if bark_map_size <= 0 || rate <= 0

      new(order, rate, bark_map_size, amplitude_bits, amplitude_offset, book_list)
    end

    def initialize(
      @order : Int32,
      @rate : Int32,
      @bark_map_size : Int32,
      @amplitude_bits : Int32,
      @amplitude_offset : Int32,
      @book_list : Array(Int32),
    )
      @map_cache = Hash(Int32, Array(Int32)).new
    end

    def decode_packet(reader : BitReader, codebooks : Array(Codebook)) : FloorPacket?
      amplitude = reader.read_bits_i32(@amplitude_bits)
      return if reader.overread? || amplitude <= 0

      book_idx = reader.read_bits_i32(BitMath.ilog(@book_list.size))
      return if reader.overread? || book_idx >= @book_list.size

      book = codebooks[@book_list[book_idx]]
      return if book.dimensions <= 0

      coeffs = Array(Float64).new(@order)
      temp = Slice(Float64).new(book.dimensions, 0.0)
      last = 0.0

      while coeffs.size < @order
        return unless book.decode_vq_vector(reader, temp)
        temp.each do |val|
          break if coeffs.size >= @order
          v = val + last
          coeffs << v
        end
        last = coeffs.last unless coeffs.empty?
      end

      return if reader.overread?
      Floor0Packet.new(amplitude, coeffs)
    end

    def synthesize(packet : FloorPacket, output : Slice(Float64), n : Int32) : Nil
      p0 = packet.as(Floor0Packet)
      map = bark_map_for(n)
      coeffs = p0.coefficients
      cos_coeffs = Array(Float64).new(coeffs.size) { |i| Math.cos(coeffs[i]) }
      amp_scale = p0.amplitude.to_f64 * @amplitude_offset.to_f64 / ((1 << @amplitude_bits) - 1).to_f64

      i = 0
      while i < n
        map_val = map[i]
        omega = Math::PI * map_val.to_f64 / @bark_map_size.to_f64
        linear_val = compute_lsp_value(Math.cos(omega), cos_coeffs, amp_scale)

        while i < n && map[i] == map_val
          output[i] = linear_val
          i += 1
        end
      end
    end

    private def compute_lsp_value(
      cos_omega : Float64,
      cos_coeffs : Array(Float64),
      amp_scale : Float64,
    ) : Float64
      p_val = 1.0
      q_val = 1.0

      if @order.odd?
        p_val = 1.0 - cos_omega * cos_omega
        q_val = 0.25
        j = 0
        while j <= (@order - 3) // 2
          d = cos_coeffs[2 * j + 1] - cos_omega
          p_val *= 4.0 * d * d
          j += 1
        end
        j = 0
        while j <= (@order - 1) // 2
          d = cos_coeffs[2 * j] - cos_omega
          q_val *= 4.0 * d * d
          j += 1
        end
      else
        p_val = (1.0 - cos_omega) * 0.5
        q_val = (1.0 + cos_omega) * 0.5
        j = 0
        while j <= (@order - 2) // 2
          dp = cos_coeffs[2 * j + 1] - cos_omega
          dq = cos_coeffs[2 * j] - cos_omega
          p_val *= 4.0 * dp * dp
          q_val *= 4.0 * dq * dq
          j += 1
        end
      end

      denom = Math.sqrt(p_val + q_val)
      return 0.0 if denom <= 0.0
      Math.exp(0.11512925 * (amp_scale / denom - @amplitude_offset.to_f64))
    end

    private def bark_map_for(n : Int32) : Array(Int32)
      @map_cache[n] ||= begin
        scale = @bark_map_size.to_f64 / bark(0.5 * @rate.to_f64)
        max_val = @bark_map_size - 1
        Array(Int32).new(n) do |i|
          val = (bark((@rate.to_f64 * i.to_f64) / (2.0 * n.to_f64)) * scale).floor.to_i32
          val > max_val ? max_val : (val < 0 ? 0 : val)
        end
      end
    end

    private def bark(x : Float64) : Float64
      13.1 * Math.atan(0.00074 * x) + 2.24 * Math.atan(0.0000000185 * x * x) + 0.0001 * x
    end
  end

  class Floor1 < Floor
    getter partitions : Int32
    getter partition_class_list : Array(Int32)
    getter class_dimensions : Array(Int32)
    getter class_subclasses : Array(Int32)
    getter class_masterbooks : Array(Int32)
    getter subclass_books : Array(Array(Int32))
    getter multiplier : Int32
    getter rangebits : Int32
    getter x_list : Array(Int32)
    getter values : Int32
    getter low_neighbor : Array(Int32)
    getter high_neighbor : Array(Int32)
    getter sorted_indices : Array(Int32)

    def self.parse(reader : BitReader, codebook_count : Int32) : Floor1
      partitions = reader.read_bits_i32(5)
      partition_class_list = Array(Int32).new(partitions) { reader.read_bits_i32(4) }
      max_class = partition_class_list.max? || -1

      class_dimensions = Array(Int32).new(max_class + 1, 0)
      class_subclasses = Array(Int32).new(max_class + 1, 0)
      class_masterbooks = Array(Int32).new(max_class + 1, -1)
      subclass_books = Array(Array(Int32)).new(max_class + 1) { Array(Int32).new }

      (0..max_class).each do |cls|
        class_dimensions[cls] = reader.read_bits_i32(3) + 1
        subclasses = reader.read_bits_i32(2)
        class_subclasses[cls] = subclasses
        if subclasses > 0
          mb = reader.read_bits_i32(8)
          raise Error.new("Floor 1 masterbook out of range: #{mb}") if mb >= codebook_count
          class_masterbooks[cls] = mb
        end
        subclass_books[cls] = Array(Int32).new(1 << subclasses) do
          book = reader.read_bits_i32(8) - 1
          raise Error.new("Floor 1 subclass book out of range: #{book}") if book >= codebook_count
          book
        end
      end

      multiplier = reader.read_bits_i32(2) + 1
      rangebits = reader.read_bits_i32(4)
      x_list = parse_x_list(reader, partition_class_list, class_dimensions, rangebits)
      raise Error.new("Unexpected EOF in Floor 1 header") if reader.overread?

      new(
        partitions,
        partition_class_list,
        class_dimensions,
        class_subclasses,
        class_masterbooks,
        subclass_books,
        multiplier,
        rangebits,
        x_list,
      )
    end

    private def self.parse_x_list(
      reader : BitReader,
      partition_class_list : Array(Int32),
      class_dimensions : Array(Int32),
      rangebits : Int32,
    ) : Array(Int32)
      x_list = [0, 1 << rangebits]
      partition_class_list.each do |cls|
        class_dimensions[cls].times do
          x_list << reader.read_bits_i32(rangebits)
        end
      end
      raise Error.new("Floor 1 x_list exceeds maximum 65 values") if x_list.size > 65
      x_list
    end

    def initialize(
      @partitions : Int32,
      @partition_class_list : Array(Int32),
      @class_dimensions : Array(Int32),
      @class_subclasses : Array(Int32),
      @class_masterbooks : Array(Int32),
      @subclass_books : Array(Array(Int32)),
      @multiplier : Int32,
      @rangebits : Int32,
      @x_list : Array(Int32),
    )
      @values = @x_list.size
      @low_neighbor = Array(Int32).new(@values, 0)
      @high_neighbor = Array(Int32).new(@values, 0)
      compute_neighbors
      @sorted_indices = (0...@values).to_a.sort_by { |idx| @x_list[idx] }
      validate_unique_x
    end

    def decode_packet(reader : BitReader, codebooks : Array(Codebook)) : FloorPacket?
      nonzero = reader.read_bits(1)
      return if reader.overread? || nonzero == 0_u32

      range = FLOOR1_RANGES[@multiplier - 1]
      range_bits = BitMath.ilog(range - 1)
      y = Array(Int32).new(@values, 0)
      y[0] = reader.read_bits_i32(range_bits)
      y[1] = reader.read_bits_i32(range_bits)
      return if reader.overread?

      return unless decode_partition_y(reader, codebooks, y)
      Floor1Packet.new(y)
    end

    def synthesize(packet : FloorPacket, output : Slice(Float64), n : Int32) : Nil
      p1 = packet.as(Floor1Packet)
      step2_flag, final_y = compute_amplitudes(p1.y_values)
      render_curve(step2_flag, final_y, output, n)
    end

    def synthesize_from_final_y(final_y : Array(Int32), step2_flag : Array(Bool), output : Slice(Float64), n : Int32) : Nil
      render_curve(step2_flag, final_y, output, n)
    end

    def self.render_point(x0 : Int32, y0 : Int32, x1 : Int32, y1 : Int32, x : Int32) : Int32
      dy = y1 - y0
      adx = x1 - x0
      ady = dy.abs
      err = ady * (x - x0)
      off = err // adx
      dy < 0 ? (y0 - off) : (y0 + off)
    end

    def self.render_line(
      x0 : Int32,
      y0 : Int32,
      x1 : Int32,
      y1 : Int32,
      output : Slice(Float64),
      n : Int32,
    ) : Nil
      return if x0 >= n || x0 >= x1

      dy = y1 - y0
      adx = x1 - x0
      ady = dy.abs
      base = dy.tdiv(adx)
      sy = dy < 0 ? base - 1 : base + 1
      ady -= base.abs * adx

      x = x0
      y = y0
      err = 0
      output[x] = FLOOR1_FROM_DB_LOOKUP[y.clamp(0, 255)]
      x += 1

      limit = x1 < n ? x1 : n
      while x < limit
        err += ady
        if err >= adx
          err -= adx
          y += sy
        else
          y += base
        end
        output[x] = FLOOR1_FROM_DB_LOOKUP[y.clamp(0, 255)]
        x += 1
      end
    end

    private def decode_partition_y(
      reader : BitReader,
      codebooks : Array(Codebook),
      y : Array(Int32),
    ) : Bool
      offset = 2
      @partitions.times do |part|
        cls = @partition_class_list[part]
        cdim = @class_dimensions[cls]
        cbits = @class_subclasses[cls]
        csub = (1 << cbits) - 1
        cval = 0

        if cbits > 0
          cval = codebooks[@class_masterbooks[cls]].decode_scalar(reader)
          return false if cval < 0 || reader.overread?
        end

        cdim.times do
          book = @subclass_books[cls][cval & csub]
          cval >>= cbits
          if book >= 0
            val = codebooks[book].decode_scalar(reader)
            return false if val < 0 || reader.overread?
            y[offset] = val
          else
            y[offset] = 0
          end
          offset += 1
        end
      end
      !reader.overread?
    end

    private def compute_amplitudes(y : Array(Int32)) : {Array(Bool), Array(Int32)}
      range = FLOOR1_RANGES[@multiplier - 1]
      step2_flag = Array(Bool).new(@values, false)
      final_y = Array(Int32).new(@values, 0)
      step2_flag[0] = true
      step2_flag[1] = true
      final_y[0] = y[0]
      final_y[1] = y[1]

      (2...@values).each do |i|
        lo = @low_neighbor[i]
        hi = @high_neighbor[i]
        predicted = Floor1.render_point(@x_list[lo], final_y[lo], @x_list[hi], final_y[hi], @x_list[i])
        val = y[i]
        if val != 0
          step2_flag[lo] = true
          step2_flag[hi] = true
          step2_flag[i] = true
          final_y[i] = decode_floor_delta(predicted, val, range)
        else
          step2_flag[i] = false
          final_y[i] = predicted
        end
      end

      {step2_flag, final_y}
    end

    private def decode_floor_delta(predicted : Int32, val : Int32, range : Int32) : Int32
      highroom = range - predicted
      lowroom = predicted
      room = (highroom < lowroom ? highroom : lowroom) * 2
      if val >= room
        highroom > lowroom ? (val - lowroom + predicted) : (predicted - val + highroom - 1)
      elsif (val & 1) != 0
        predicted - ((val + 1) >> 1)
      else
        predicted + (val >> 1)
      end
    end

    private def render_curve(
      step2_flag : Array(Bool),
      final_y : Array(Int32),
      output : Slice(Float64),
      n : Int32,
    ) : Nil
      hx = 0
      lx = 0
      ly = final_y[@sorted_indices[0]] * @multiplier
      hy = ly

      (1...@values).each do |k|
        idx = @sorted_indices[k]
        next unless step2_flag[idx]
        hy = final_y[idx] * @multiplier
        hx = @x_list[idx]
        Floor1.render_line(lx, ly, hx, hy, output, n)
        lx = hx
        ly = hy
      end

      if hx < n
        Floor1.render_line(hx, hy, n, hy, output, n)
      end
    end

    private def compute_neighbors : Nil
      (2...@values).each do |i|
        xi = @x_list[i]
        lo_idx = 0
        lo_val = -1
        hi_idx = 1
        hi_val = Int32::MAX

        i.times do |j|
          xj = @x_list[j]
          if xj < xi && xj > lo_val
            lo_val = xj
            lo_idx = j
          end
          if xj > xi && xj < hi_val
            hi_val = xj
            hi_idx = j
          end
        end

        @low_neighbor[i] = lo_idx
        @high_neighbor[i] = hi_idx
      end
    end

    private def validate_unique_x : Nil
      (1...@values).each do |k|
        if @x_list[@sorted_indices[k]] == @x_list[@sorted_indices[k - 1]]
          raise Error.new("Duplicate Floor 1 X coordinate: #{@x_list[@sorted_indices[k]]}")
        end
      end
    end
  end
end
