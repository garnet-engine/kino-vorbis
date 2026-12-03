module Kino::Vorbis
  class Residue
    getter residue_type : Int32
    getter res_begin : Int32
    getter res_end : Int32
    getter partition_size : Int32
    getter classifications : Int32
    getter classbook : Int32
    getter cascade : Array(Int32)
    getter books : Array(StaticArray(Int32, 8))

    def self.parse(reader : BitReader, residue_type : Int32, codebook_count : Int32) : Residue
      raise Error.new("Unsupported residue type: #{residue_type}") if residue_type < 0 || residue_type > 2

      res_begin = reader.read_bits_i32(24)
      res_end = reader.read_bits_i32(24)
      partition_size = reader.read_bits_i32(24) + 1
      classifications = reader.read_bits_i32(6) + 1
      classbook = reader.read_bits_i32(8)
      raise Error.new("Residue classbook out of range: #{classbook}") if classbook >= codebook_count

      cascade = Array(Int32).new(classifications) do
        low_bits = reader.read_bits_i32(3)
        high_bits = reader.read_bits(1) != 0 ? reader.read_bits_i32(5) : 0
        (high_bits << 3) | low_bits
      end

      books = Array(StaticArray(Int32, 8)).new(classifications) do |i|
        row = StaticArray(Int32, 8).new(-1)
        8.times do |pass|
          if (cascade[i] & (1 << pass)) != 0
            book = reader.read_bits_i32(8)
            raise Error.new("Residue VQ book out of range: #{book}") if book >= codebook_count
            row[pass] = book
          end
        end
        row
      end

      raise Error.new("Unexpected EOF in Residue header") if reader.overread?
      new(residue_type, res_begin, res_end, partition_size, classifications, classbook, cascade, books)
    end

    def initialize(
      @residue_type : Int32,
      @res_begin : Int32,
      @res_end : Int32,
      @partition_size : Int32,
      @classifications : Int32,
      @classbook : Int32,
      @cascade : Array(Int32),
      @books : Array(StaticArray(Int32, 8)),
    )
    end

    def decode(
      reader : BitReader,
      codebooks : Array(Codebook),
      vectors : Array(Slice(Float64)),
      do_not_decode : Array(Bool),
      n : Int32,
    ) : Nil
      return if vectors.empty?

      if @residue_type == 2
        decode_type2(reader, codebooks, vectors, do_not_decode, n)
      else
        decode_type01(reader, codebooks, vectors, do_not_decode, n, @residue_type)
      end
    end

    private def decode_type2(
      reader : BitReader,
      codebooks : Array(Codebook),
      vectors : Array(Slice(Float64)),
      do_not_decode : Array(Bool),
      n : Int32,
    ) : Nil
      return if do_not_decode.all?

      ch = vectors.size
      total = n * ch
      interleaved = Slice(Float64).new(total, 0.0)
      decode_type01(reader, codebooks, [interleaved], [false], total, 1)

      n.times do |i|
        base = i * ch
        ch.times do |chan|
          vectors[chan][i] = interleaved[base + chan]
        end
      end
    end

    private def decode_type01(
      reader : BitReader,
      codebooks : Array(Codebook),
      vectors : Array(Slice(Float64)),
      do_not_decode : Array(Bool),
      vec_len : Int32,
      mode : Int32,
    ) : Nil
      class_book = codebooks[@classbook]
      classwords_per_codeword = class_book.dimensions
      return if classwords_per_codeword <= 0

      limit_begin = @res_begin < vec_len ? @res_begin : vec_len
      limit_end = @res_end < vec_len ? @res_end : vec_len
      n_to_read = limit_end - limit_begin
      return if n_to_read <= 0

      partitions_to_read = n_to_read // @partition_size
      return if partitions_to_read <= 0

      ch = vectors.size
      class_buf = Array(Array(Int32)).new(ch) do
        Array(Int32).new(partitions_to_read + classwords_per_codeword, 0)
      end

      8.times do |pass|
        partition_count = 0
        while partition_count < partitions_to_read
          if pass == 0
            return unless read_classifications(
                            reader,
                            class_book,
                            class_buf,
                            do_not_decode,
                            partition_count,
                            classwords_per_codeword,
                          )
          end

          i = 0
          while i < classwords_per_codeword && partition_count < partitions_to_read
            return unless decode_partition_channels(
                            reader,
                            codebooks,
                            vectors,
                            do_not_decode,
                            class_buf,
                            pass,
                            partition_count,
                            limit_begin,
                            mode,
                          )
            partition_count += 1
            i += 1
          end
        end
      end
    end

    private def read_classifications(
      reader : BitReader,
      class_book : Codebook,
      class_buf : Array(Array(Int32)),
      do_not_decode : Array(Bool),
      partition_count : Int32,
      classwords_per_codeword : Int32,
    ) : Bool
      class_buf.size.times do |j|
        next if do_not_decode[j]

        temp = class_book.decode_scalar(reader)
        return false if temp < 0 || reader.overread?

        k = classwords_per_codeword - 1
        while k >= 0
          class_buf[j][partition_count + k] = temp % @classifications
          temp //= @classifications
          k -= 1
        end
      end
      true
    end

    private def decode_partition_channels(
      reader : BitReader,
      codebooks : Array(Codebook),
      vectors : Array(Slice(Float64)),
      do_not_decode : Array(Bool),
      class_buf : Array(Array(Int32)),
      pass : Int32,
      partition_count : Int32,
      limit_begin : Int32,
      mode : Int32,
    ) : Bool
      offset = limit_begin + partition_count * @partition_size
      vectors.size.times do |j|
        next if do_not_decode[j]

        vqclass = class_buf[j][partition_count]
        next if vqclass < 0 || vqclass >= @classifications

        vqbook = @books[vqclass][pass]
        next if vqbook < 0

        book = codebooks[vqbook]
        ok =
          if mode == 0
            step = book.dimensions > 0 ? @partition_size // book.dimensions : 0
            book.decode_vq_add_strided(reader, vectors[j], offset, step)
          else
            book.decode_vq_add_interleaved(reader, vectors[j], offset, @partition_size)
          end
        return false unless ok
      end
      true
    end
  end
end
