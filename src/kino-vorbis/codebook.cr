module Kino::Vorbis
  class Codebook
    SYNC_PATTERN = 0x564342_u32
    FAST_BITS    =           10
    FAST_SIZE    = 1 << FAST_BITS
    FAST_MASK    = FAST_SIZE - 1

    getter dimensions : Int32
    getter entries : Int32
    getter lookup_type : Int32
    getter lengths : Array(UInt8)

    # Fast lookup table: entries >= 0 store (symbol << 5) | bit_length; -1 means walk tree
    @fast_table : Array(Int32)
    # Binary tree for codewords longer than FAST_BITS (or fallback):
    # positive/zero value = child node index; negative value = -(symbol + 1)
    @tree_left : Array(Int32)
    @tree_right : Array(Int32)
    @used_entries : Int32 = 0
    @single_entry : Int32 = -1

    # VQ lookup parameters
    @minimum_value : Float64 = 0.0
    @delta_value : Float64 = 0.0
    @sequence_p : Bool = false
    @lookup_values : Int32 = 0
    @multiplicands : Array(UInt32) = Array(UInt32).new
    @vq_table : Slice(Float64) = Slice(Float64).empty

    def self.parse(reader : BitReader) : Codebook
      sync = reader.read_bits(24)
      raise Error.new("Invalid codebook sync pattern: 0x#{sync.to_s(16)}") unless sync == SYNC_PATTERN

      dimensions = reader.read_bits_i32(16)
      entries = reader.read_bits_i32(24)
      raise Error.new("Unexpected EOF in codebook header") if reader.overread?

      lengths = parse_lengths(reader, entries)
      lookup_type = reader.read_bits_i32(4)
      raise Error.new("Invalid codebook lookup type: #{lookup_type}") if lookup_type > 2

      book = new(dimensions, entries, lengths, lookup_type)
      book.parse_vq(reader) if lookup_type > 0
      raise Error.new("Unexpected EOF in codebook header") if reader.overread?

      book
    end

    def initialize(
      @dimensions : Int32,
      @entries : Int32,
      @lengths : Array(UInt8),
      @lookup_type : Int32,
    )
      @fast_table = Array(Int32).new(FAST_SIZE, -1)
      @tree_left = Array(Int32).new
      @tree_right = Array(Int32).new
      build_huffman_tree
    end

    def parse_vq(reader : BitReader) : Nil
      @minimum_value = BitMath.float32_unpack(reader.read_bits(32))
      @delta_value = BitMath.float32_unpack(reader.read_bits(32))
      value_bits = reader.read_bits_i32(4) + 1
      @sequence_p = reader.read_bits(1) != 0

      @lookup_values =
        if @lookup_type == 1
          BitMath.lookup1_values(@entries, @dimensions)
        else
          @entries * @dimensions
        end

      @multiplicands = Array(UInt32).new(@lookup_values) do
        reader.read_bits(value_bits)
      end

      return if reader.overread?
      precompute_vq_table
    end

    def decode_scalar(reader : BitReader) : Int32
      return -1 if reader.overread? || @used_entries == 0

      if @single_entry >= 0
        bit = reader.read_bit
        return -1 if bit < 0
        return @single_entry
      end

      peek = reader.peek_bits(FAST_BITS).to_i32
      entry = @fast_table[peek & FAST_MASK]
      if entry >= 0
        length = entry & 0x1F
        return -1 unless reader.consume_bits(length)
        return entry >> 5
      end

      decode_scalar_tree(reader)
    end

    def decode_vq_add_interleaved(
      reader : BitReader,
      output : Slice(Float64),
      offset : Int32,
      count : Int32,
    ) : Bool
      dims = @dimensions
      return true if dims <= 0

      pos = offset
      limit = offset + count
      while pos < limit
        sym = decode_scalar(reader)
        return false if sym < 0
        add_vq_vector(sym, output, pos, 1, limit - pos)
        pos += dims
      end
      true
    end

    def decode_vq_add_strided(
      reader : BitReader,
      output : Slice(Float64),
      offset : Int32,
      step : Int32,
    ) : Bool
      dims = @dimensions
      return true if dims <= 0

      step.times do |k|
        sym = decode_scalar(reader)
        return false if sym < 0
        add_vq_vector(sym, output, offset + k, step, dims)
      end
      true
    end

    def decode_vq_vector(reader : BitReader, out_vec : Slice(Float64)) : Bool
      sym = decode_scalar(reader)
      return false if sym < 0
      write_vq_vector(sym, out_vec)
      true
    end

    private def decode_scalar_tree(reader : BitReader) : Int32
      return -1 if @tree_left.empty?

      node = 0
      loop do
        bit = reader.read_bit
        return -1 if bit < 0

        nxt = bit == 0 ? @tree_left[node] : @tree_right[node]
        if nxt < 0
          return -nxt - 1
        end
        return -1 if nxt == 0
        node = nxt
      end
    end

    private def add_vq_vector(
      sym : Int32,
      output : Slice(Float64),
      offset : Int32,
      stride : Int32,
      max_count : Int32,
    ) : Nil
      dims = @dimensions
      n = max_count < dims ? max_count : dims

      if !@vq_table.empty?
        base = sym * dims
        n.times do |dim|
          output[offset + dim * stride] += @vq_table[base + dim]
        end
        return
      end

      add_vq_vector_dynamic(sym, output, offset, stride, n)
    end

    private def add_vq_vector_dynamic(
      sym : Int32,
      output : Slice(Float64),
      offset : Int32,
      stride : Int32,
      n : Int32,
    ) : Nil
      last = 0.0
      if @lookup_type == 1
        divisor = 1_i64
        lv = @lookup_values.to_i64
        n.times do |dim|
          idx = ((sym.to_i64 // divisor) % lv).to_i32
          val = @multiplicands[idx].to_f64 * @delta_value + @minimum_value + last
          output[offset + dim * stride] += val
          last = val if @sequence_p
          divisor *= lv
        end
      else
        base = sym * @dimensions
        n.times do |dim|
          val = @multiplicands[base + dim].to_f64 * @delta_value + @minimum_value + last
          output[offset + dim * stride] += val
          last = val if @sequence_p
        end
      end
    end

    private def write_vq_vector(sym : Int32, out_vec : Slice(Float64)) : Nil
      dims = @dimensions
      if !@vq_table.empty?
        base = sym * dims
        dims.times { |dim| out_vec[dim] = @vq_table[base + dim] }
        return
      end

      dims.times { |dim| out_vec[dim] = 0.0 }
      add_vq_vector_dynamic(sym, out_vec, 0, 1, dims)
    end

    private def precompute_vq_table : Nil
      total = @entries.to_i64 * @dimensions.to_i64
      return if total <= 0 || total > 131_072_i64 || @lookup_values == 0

      @vq_table = Slice(Float64).new(total.to_i32, 0.0)
      @entries.times do |entry|
        next if @lengths[entry] == 0_u8
        fill_vq_entry(entry)
      end
    end

    private def fill_vq_entry(entry : Int32) : Nil
      dims = @dimensions
      base = entry * dims
      last = 0.0

      if @lookup_type == 1
        divisor = 1_i64
        lv = @lookup_values.to_i64
        dims.times do |dim|
          idx = ((entry.to_i64 // divisor) % lv).to_i32
          val = @multiplicands[idx].to_f64 * @delta_value + @minimum_value + last
          @vq_table[base + dim] = val
          last = val if @sequence_p
          divisor *= lv
        end
      else
        dims.times do |dim|
          val = @multiplicands[base + dim].to_f64 * @delta_value + @minimum_value + last
          @vq_table[base + dim] = val
          last = val if @sequence_p
        end
      end
    end

    private def build_huffman_tree : Nil
      used = 0
      last_used = -1
      @lengths.each_with_index do |len, idx|
        if len > 0_u8
          used += 1
          last_used = idx
        end
      end
      @used_entries = used
      return if used == 0

      if used == 1
        if @lengths[last_used] != 1_u8
          raise Error.new("Single-entry codebook must have codeword length 1")
        end
        @single_entry = last_used
        return
      end

      codewords = compute_canonical_codewords(@lengths)
      @tree_left << 0
      @tree_right << 0

      @entries.times do |sym|
        len = @lengths[sym].to_i32
        next if len == 0
        insert_codeword(sym, codewords[sym], len)
      end
    end

    private def insert_codeword(sym : Int32, code : UInt32, length : Int32) : Nil
      if length <= FAST_BITS
        rev = BitMath.bit_reverse(code, length).to_i32
        step = 1 << length
        packed = (sym << 5) | length
        idx = rev
        while idx < FAST_SIZE
          @fast_table[idx] = packed
          idx += step
        end
      else
        insert_tree_node(sym, code, length)
      end
    end

    private def insert_tree_node(sym : Int32, code : UInt32, length : Int32) : Nil
      node = 0
      bit_pos = length - 1
      while bit_pos > 0
        bit = (code >> bit_pos) & 1_u32
        nxt = bit == 0_u32 ? @tree_left[node] : @tree_right[node]
        if nxt == 0
          nxt = @tree_left.size
          @tree_left << 0
          @tree_right << 0
          if bit == 0_u32
            @tree_left[node] = nxt
          else
            @tree_right[node] = nxt
          end
        end
        node = nxt
        bit_pos -= 1
      end

      last_bit = code & 1_u32
      leaf = -(sym + 1)
      if last_bit == 0_u32
        @tree_left[node] = leaf
      else
        @tree_right[node] = leaf
      end
    end

    private def compute_canonical_codewords(lengths : Array(UInt8)) : Array(UInt32)
      marker = StaticArray(UInt32, 33).new(0_u32)
      codewords = Array(UInt32).new(lengths.size, 0_u32)

      lengths.each_with_index do |raw_len, idx|
        len = raw_len.to_i32
        next if len == 0
        raise Error.new("Invalid codebook codeword length: #{len}") if len > 32

        entry = marker[len]
        if len < 32 && (entry >> len) != 0_u32
          raise Error.new("Overpopulated Vorbis Huffman tree")
        end

        codewords[idx] = entry
        advance_markers(marker.to_slice, len, entry)
      end

      validate_huffman_markers(marker.to_slice)
      codewords
    end

    private def advance_markers(marker : Slice(UInt32), len : Int32, entry : UInt32) : Nil
      j = len
      while j > 0
        if (marker[j] & 1_u32) != 0_u32
          if j == 1
            marker[1] &+= 1_u32
          else
            marker[j] = marker[j - 1] << 1
          end
          break
        end
        marker[j] &+= 1_u32
        j -= 1
      end

      curr = entry
      k = len + 1
      while k <= 32
        if (marker[k] >> 1) == curr
          curr = marker[k]
          marker[k] = marker[k - 1] << 1
        else
          break
        end
        k += 1
      end
    end

    private def validate_huffman_markers(marker : Slice(UInt32)) : Nil
      (1..32).each do |i|
        mask = i == 32 ? 0xFFFF_FFFF_u32 : ((1_u32 << i) - 1_u32)
        if (marker[i] & mask) != 0_u32
          raise Error.new("Underpopulated Vorbis Huffman tree")
        end
      end
    end

    def self.build_canonical_codewords(lengths : Array(UInt8)) : Array(UInt32)
      marker = StaticArray(UInt32, 33).new(0_u32)
      codewords = Array(UInt32).new(lengths.size, 0_u32)

      lengths.each_with_index do |raw_len, idx|
        len = raw_len.to_i32
        next if len == 0

        entry = marker[len]
        codewords[idx] = entry

        j = len
        while j > 0
          if (marker[j] & 1_u32) != 0_u32
            marker[j] = j == 1 ? (marker[1] &+ 1_u32) : (marker[j - 1] << 1)
            break
          end
          marker[j] &+= 1_u32
          j -= 1
        end

        curr = entry
        k = len + 1
        while k <= 32
          if (marker[k] >> 1) == curr
            curr = marker[k]
            marker[k] = marker[k - 1] << 1
          else
            break
          end
          k += 1
        end
      end

      codewords
    end

    private def self.parse_lengths(reader : BitReader, entries : Int32) : Array(UInt8)
      ordered = reader.read_bits(1) != 0
      lengths = Array(UInt8).new(entries, 0_u8)

      if ordered
        parse_ordered_lengths(reader, entries, lengths)
      else
        parse_unordered_lengths(reader, entries, lengths)
      end

      lengths
    end

    private def self.parse_ordered_lengths(
      reader : BitReader,
      entries : Int32,
      lengths : Array(UInt8),
    ) : Nil
      current_length = reader.read_bits_i32(5) + 1
      current_entry = 0
      while current_entry < entries
        bits = BitMath.ilog(entries - current_entry)
        number = reader.read_bits_i32(bits)
        raise Error.new("Unexpected EOF in ordered codebook lengths") if reader.overread?
        raise Error.new("Ordered codebook length overflow") if current_entry + number > entries
        raise Error.new("Invalid ordered codebook length: #{current_length}") if current_length > 32

        number.times do
          lengths[current_entry] = current_length.to_u8
          current_entry += 1
        end
        current_length += 1
      end
    end

    private def self.parse_unordered_lengths(
      reader : BitReader,
      entries : Int32,
      lengths : Array(UInt8),
    ) : Nil
      sparse = reader.read_bits(1) != 0
      entries.times do |i|
        if sparse
          flag = reader.read_bits(1)
          lengths[i] = flag != 0 ? (reader.read_bits_i32(5) + 1).to_u8 : 0_u8
        else
          lengths[i] = (reader.read_bits_i32(5) + 1).to_u8
        end
        raise Error.new("Unexpected EOF in unordered codebook lengths") if reader.overread?
      end
    end
  end
end
