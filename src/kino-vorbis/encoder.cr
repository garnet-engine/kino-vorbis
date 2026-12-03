module Kino::Vorbis
  class Encoder
    BLOCKSIZE      = 2048
    HALF_BLOCK     = 1024
    PARTITION_SIZE =   16
    PARTITIONS     = HALF_BLOCK // PARTITION_SIZE # 64
    FLOOR_X_LIST   = [0, 1024, 128, 32, 512, 8, 64, 256, 768, 2, 16, 48, 96, 192, 384, 640, 896]
    FLOOR_PART_CLS = [0, 1, 2, 3]
    FLOOR_CLS_DIMS = [1, 2, 4, 8]
    VENDOR_STRING  = "kino-vorbis 0.1.0"

    private struct EncBook
      getter dimensions : Int32
      getter entries : Int32
      getter lookup_type : Int32
      getter min_val : Float64
      getter delta_val : Float64
      getter value_bits : Int32
      getter multiplicands : Array(UInt32)
      getter lengths : Array(UInt8)
      getter rev_codes : Array(UInt32)

      def initialize(
        @dimensions : Int32,
        @entries : Int32,
        @lookup_type : Int32,
        @min_val : Float64,
        @delta_val : Float64,
        @value_bits : Int32,
        @multiplicands : Array(UInt32),
        @lengths : Array(UInt8),
      )
        codewords = Codebook.build_canonical_codewords(@lengths)
        @rev_codes = Array(UInt32).new(@entries) do |i|
          len = @lengths[i].to_i32
          len > 0 ? BitMath.bit_reverse(codewords[i], len) : 0_u32
        end
      end

      def write_symbol(writer : BitWriter, sym : Int32) : Nil
        writer.write_bits(@rev_codes[sym], @lengths[sym].to_i32)
      end

      def write_header(writer : BitWriter) : Nil
        writer.write_bits(Codebook::SYNC_PATTERN, 24)
        writer.write_bits(@dimensions, 16)
        writer.write_bits(@entries, 24)
        writer.write_bits(0, 1) # unordered
        writer.write_bits(0, 1) # not sparse
        @lengths.each { |len| writer.write_bits(len.to_i32 - 1, 5) }
        writer.write_bits(@lookup_type, 4)
        return if @lookup_type == 0

        writer.write_bits(BitMath.float32_pack(@min_val), 32)
        writer.write_bits(BitMath.float32_pack(@delta_val), 32)
        writer.write_bits(@value_bits - 1, 4)
        writer.write_bits(0, 1) # sequence_p = false
        @multiplicands.each { |mult| writer.write_bits(mult, @value_bits) }
      end
    end

    getter sample_rate : Int32
    getter channels : Int32

    @ogg : Kino::Ogg::Writer
    @mdct : MDCT
    @window : Array(Float64)
    @books : Array(EncBook)
    @floor1 : Floor1
    @channel_windows : Array(Slice(Float64))
    @windowed_buf : Slice(Float64)
    @spectrum_bufs : Array(Slice(Float64))
    @floor_buf : Slice(Float64)
    @residue_bufs : Array(Slice(Float64))
    @pending_frames : Int32 = 0
    @total_input_frames : Int64 = 0_i64
    @packets_emitted : Int64 = 0_i64
    @finished : Bool = false

    def initialize(
      io : IO,
      @sample_rate : Int32 = 48_000,
      @channels : Int32 = 2,
      *,
      serial_number : UInt32 = 1_u32,
    )
      raise Error.new("Invalid sample rate: #{@sample_rate}") if @sample_rate <= 0
      raise Error.new("Invalid channel count: #{@channels}") if @channels <= 0 || @channels > 255

      @ogg = Kino::Ogg::Writer.new(io, serial_number: serial_number)
      @mdct = MDCT.new(BLOCKSIZE)
      @window = build_full_window
      @books = build_encoder_codebooks
      @floor1 = Floor1.new(
        partitions: FLOOR_PART_CLS.size,
        partition_class_list: FLOOR_PART_CLS.dup,
        class_dimensions: FLOOR_CLS_DIMS.dup,
        class_subclasses: [0, 0, 0, 0],
        class_masterbooks: [-1, -1, -1, -1],
        subclass_books: [[0], [0], [0], [0]],
        multiplier: 2,
        rangebits: 10,
        x_list: FLOOR_X_LIST.dup,
      )

      @channel_windows = Array(Slice(Float64)).new(@channels) { Slice(Float64).new(BLOCKSIZE, 0.0) }
      @windowed_buf = Slice(Float64).new(BLOCKSIZE, 0.0)
      @spectrum_bufs = Array(Slice(Float64)).new(@channels) { Slice(Float64).new(HALF_BLOCK, 0.0) }
      @floor_buf = Slice(Float64).new(HALF_BLOCK, 0.0)
      @residue_bufs = Array(Slice(Float64)).new(@channels) { Slice(Float64).new(HALF_BLOCK, 0.0) }

      write_headers
    end

    def write_interleaved(samples : Slice(Float32)) : Nil
      raise Error.new("Encoder already finished") if @finished
      raise Error.new("Interleaved sample slice must be a multiple of channels") unless samples.size % @channels == 0

      total_frames = samples.size // @channels
      frame_idx = 0

      while frame_idx < total_frames
        space = HALF_BLOCK - @pending_frames
        take = Math.min(space, total_frames - frame_idx)

        take.times do |k|
          src_base = (frame_idx + k) * @channels
          dst_pos = HALF_BLOCK + @pending_frames + k
          @channels.times do |chan|
            @channel_windows[chan][dst_pos] = samples[src_base + chan].to_f64
          end
        end

        @pending_frames += take
        @total_input_frames += take
        frame_idx += take

        if @pending_frames == HALF_BLOCK
          emit_current_block(granule_for_block, eos: false)
          shift_windows
          @pending_frames = 0
        end
      end
    end

    def finish : Nil
      return if @finished
      @finished = true

      if @total_input_frames == 0_i64
        empty_pkt = encode_silent_packet
        @ogg.write_packet(empty_pkt, 0_i64, eos: true, flush: true)
        return
      end

      if @pending_frames > 0
        @channels.times do |chan|
          @channel_windows[chan][HALF_BLOCK + @pending_frames, HALF_BLOCK - @pending_frames].fill(0.0)
        end
        emit_current_block(granule_for_block, eos: false)
        shift_windows
        @pending_frames = 0
      end

      # Emit final trailing overlap block with exact total frame count as EOS granule
      @channels.times do |chan|
        @channel_windows[chan][HALF_BLOCK, HALF_BLOCK].fill(0.0)
      end
      emit_current_block(@total_input_frames, eos: true)
    end

    private def granule_for_block : Int64
      @packets_emitted == 0_i64 ? 0_i64 : @packets_emitted * HALF_BLOCK.to_i64
    end

    private def shift_windows : Nil
      @channels.times do |chan|
        win = @channel_windows[chan]
        win[0, HALF_BLOCK].copy_from(win[HALF_BLOCK, HALF_BLOCK])
      end
    end

    private def emit_current_block(granule : Int64, eos : Bool) : Nil
      packet = encode_audio_packet
      @packets_emitted += 1_i64
      flush = eos || (@packets_emitted % 8_i64 == 0_i64)
      @ogg.write_packet(packet, granule, eos: eos, flush: flush)
    end

    private def encode_silent_packet : Bytes
      writer = BitWriter.new(8)
      writer.write_bits(0, 1)                     # audio packet
      @channels.times { writer.write_bits(0, 1) } # floor nonzero = 0
      writer.to_slice
    end

    private def encode_audio_packet : Bytes
      writer = BitWriter.new(1024)
      writer.write_bits(0, 1) # packet_type = 0 (audio), mode_bits = 0 (1 mode)

      active_channels = Array(Int32).new(@channels)
      @channels.times do |chan|
        compute_channel_mdct(chan)
        if encode_channel_floor_and_residue_prep(writer, chan)
          active_channels << chan
        end
      end

      encode_residue_channels(writer, active_channels) unless active_channels.empty?
      writer.to_slice
    end

    private def compute_channel_mdct(ch : Int32) : Nil
      win = @channel_windows[ch]
      BLOCKSIZE.times do |i|
        @windowed_buf[i] = win[i] * @window[i]
      end
      @mdct.forward(@windowed_buf, @spectrum_bufs[ch], imdct_scale: Decoder::IMDCT_SCALE)
    end

    private def encode_channel_floor_and_residue_prep(writer : BitWriter, ch : Int32) : Bool
      spec = @spectrum_bufs[ch]
      max_abs = 0.0
      HALF_BLOCK.times do |k|
        a = spec[k].abs
        max_abs = a if a > max_abs
      end

      if max_abs < 1e-7
        writer.write_bits(0, 1) # floor unused
        return false
      end

      writer.write_bits(1, 1) # floor nonzero
      y_encoded = fit_and_encode_floor1(spec, writer)
      @floor1.synthesize(Floor1Packet.new(y_encoded), @floor_buf, HALF_BLOCK)

      res = @residue_bufs[ch]
      HALF_BLOCK.times do |k|
        fl = @floor_buf[k]
        res[k] = fl > 0.0 ? (spec[k] / fl) : 0.0
      end
      true
    end

    private def fit_and_encode_floor1(spec : Slice(Float64), writer : BitWriter) : Array(Int32)
      target_y = estimate_floor_targets(spec)
      refine_floor_targets(spec, target_y)

      y = encode_floor_y_values(target_y)
      writer.write_bits(y[0], 7) # ilog(128 - 1) = 7
      writer.write_bits(y[1], 7)
      (2...y.size).each do |i|
        @books[0].write_symbol(writer, y[i])
      end
      y
    end

    private def estimate_floor_targets(spec : Slice(Float64)) : Array(Int32)
      sorted = @floor1.sorted_indices
      n_pts = FLOOR_X_LIST.size
      target_y = Array(Int32).new(n_pts, 0)

      n_pts.times do |rank|
        idx = sorted[rank]
        x = FLOOR_X_LIST[idx]
        lo_bin = rank == 0 ? 0 : (FLOOR_X_LIST[sorted[rank - 1]] + x) // 2
        hi_bin = rank == n_pts - 1 ? HALF_BLOCK : (x + FLOOR_X_LIST[sorted[rank + 1]]) // 2
        hi_bin = HALF_BLOCK if hi_bin > HALF_BLOCK
        hi_bin = lo_bin + 1 if hi_bin <= lo_bin

        peak = 0.0
        (lo_bin...hi_bin).each do |k|
          a = spec[k].abs
          peak = a if a > peak
        end

        desired_floor = peak / 10.0
        target_y[idx] = amplitude_to_floor_idx(desired_floor)
      end

      target_y
    end

    private def refine_floor_targets(spec : Slice(Float64), target_y : Array(Int32)) : Nil
      sorted = @floor1.sorted_indices
      n_pts = FLOOR_X_LIST.size
      all_true = Array(Bool).new(n_pts, true)

      3.times do
        @floor1.synthesize_from_final_y(target_y, all_true, @floor_buf, HALF_BLOCK)
        changed = false

        (n_pts - 1).times do |rank|
          idx0 = sorted[rank]
          idx1 = sorted[rank + 1]
          x0 = FLOOR_X_LIST[idx0]
          x1 = FLOOR_X_LIST[idx1]
          limit = x1 < HALF_BLOCK ? x1 : HALF_BLOCK

          max_ratio = 0.0
          (x0...limit).each do |k|
            fl = @floor_buf[k]
            ratio = fl > 0.0 ? (spec[k].abs / fl) : 0.0
            max_ratio = ratio if ratio > max_ratio
          end

          if max_ratio > 60.0
            boost = (Math.log(max_ratio / 32.0) / (2.0 * 0.546875 * 0.11512925)).ceil.to_i32
            boost = 1 if boost < 1
            if target_y[idx0] < 127
              target_y[idx0] = Math.min(127, target_y[idx0] + boost)
              changed = true
            end
            if target_y[idx1] < 127
              target_y[idx1] = Math.min(127, target_y[idx1] + boost)
              changed = true
            end
          end
        end

        break unless changed
      end
    end

    private def amplitude_to_floor_idx(amp : Float64) : Int32
      return 0 if amp <= FLOOR1_FROM_DB_LOOKUP[0]
      return 127 if amp >= FLOOR1_FROM_DB_LOOKUP[254]

      raw = (Math.log(amp) / (0.546875 * 0.11512925) + 255.0).round.to_i32
      (raw // 2).clamp(0, 127)
    end

    private def encode_floor_y_values(target_y : Array(Int32)) : Array(Int32)
      n_pts = FLOOR_X_LIST.size
      y = Array(Int32).new(n_pts, 0)
      final_y = Array(Int32).new(n_pts, 0)
      y[0] = target_y[0].clamp(0, 127)
      y[1] = target_y[1].clamp(0, 127)
      final_y[0] = y[0]
      final_y[1] = y[1]

      (2...n_pts).each do |i|
        lo = @floor1.low_neighbor[i]
        hi = @floor1.high_neighbor[i]
        predicted = Floor1.render_point(FLOOR_X_LIST[lo], final_y[lo], FLOOR_X_LIST[hi], final_y[hi], FLOOR_X_LIST[i])
        desired = target_y[i].clamp(0, 127)
        y[i] = encode_floor_delta(predicted, desired, 128)
        final_y[i] = desired
      end

      y
    end

    private def encode_floor_delta(predicted : Int32, desired : Int32, range : Int32) : Int32
      delta = desired - predicted
      return 0 if delta == 0

      highroom = range - predicted
      lowroom = predicted
      minroom = highroom < lowroom ? highroom : lowroom

      if delta > 0
        delta < minroom ? (delta * 2) : desired
      else
        (-delta) <= minroom ? (-delta * 2 - 1) : (range - 1 - desired)
      end
    end

    private def encode_residue_channels(writer : BitWriter, active_channels : Array(Int32)) : Nil
      ch_count = active_channels.size
      classes = Array(Array(Int32)).new(ch_count) do |chan|
        classify_partitions(@residue_bufs[active_channels[chan]])
      end

      # Progressive quantization remainders per active channel
      rem = Array(Slice(Float64)).new(ch_count) do |chan|
        @residue_bufs[active_channels[chan]].dup
      end

      4.times do |pass|
        part = 0
        while part < PARTITIONS
          if pass == 0
            ch_count.times do |chan|
              c0 = classes[chan][part]
              c1 = classes[chan][part + 1]
              c2 = classes[chan][part + 2]
              c3 = classes[chan][part + 3]
              class_sym = ((c0 * 4 + c1) * 4 + c2) * 4 + c3
              @books[1].write_symbol(writer, class_sym)
            end
          end

          4.times do
            offset = part * PARTITION_SIZE
            ch_count.times do |chan|
              encode_partition_pass(writer, rem[chan], offset, classes[chan][part], pass)
            end
            part += 1
          end
        end
      end
    end

    private def classify_partitions(res : Slice(Float64)) : Array(Int32)
      Array(Int32).new(PARTITIONS) do |part|
        offset = part * PARTITION_SIZE
        peak = 0.0
        PARTITION_SIZE.times do |k|
          a = res[offset + k].abs
          peak = a if a > peak
        end

        if peak < 0.125
          0
        elsif peak <= 4.375
          1
        elsif peak <= 18.375
          2
        else
          3
        end
      end
    end

    private def encode_partition_pass(
      writer : BitWriter,
      rem : Slice(Float64),
      offset : Int32,
      cls : Int32,
      pass : Int32,
    ) : Nil
      return if cls == 0 || pass > cls

      if pass == cls
        encode_dim4_fine(writer, rem, offset)
        return
      end

      book_idx, step, half_range = lattice_params_for(cls, pass)
      encode_dim2_lattice(writer, rem, offset, book_idx, step, half_range)
    end

    private def lattice_params_for(cls : Int32, pass : Int32) : {Int32, Float64, Int32}
      case {cls, pass}
      when {1, 0} then {5, 1.0, 4}
      when {2, 0} then {3, 4.0, 4}
      when {2, 1} then {6, 1.0, 2}
      when {3, 0} then {2, 16.0, 4}
      when {3, 1} then {4, 4.0, 2}
      else             {6, 1.0, 2}
      end
    end

    private def encode_dim2_lattice(
      writer : BitWriter,
      rem : Slice(Float64),
      offset : Int32,
      book_idx : Int32,
      step : Float64,
      half_range : Int32,
    ) : Nil
      radix = half_range * 2 + 1
      book = @books[book_idx]
      inv_step = 1.0 / step

      k = 0
      while k < PARTITION_SIZE
        q0 = (rem[offset + k] * inv_step).round.to_i32.clamp(-half_range, half_range)
        q1 = (rem[offset + k + 1] * inv_step).round.to_i32.clamp(-half_range, half_range)
        rem[offset + k] -= q0.to_f64 * step
        rem[offset + k + 1] -= q1.to_f64 * step
        sym = (q0 + half_range) + (q1 + half_range) * radix
        book.write_symbol(writer, sym)
        k += 2
      end
    end

    private def encode_dim4_fine(
      writer : BitWriter,
      rem : Slice(Float64),
      offset : Int32,
    ) : Nil
      book = @books[7]
      k = 0
      while k < PARTITION_SIZE
        sym = 0
        mult = 1
        4.times do |dim|
          q = (rem[offset + k + dim] * 4.0).round.to_i32.clamp(-1, 1)
          rem[offset + k + dim] -= q.to_f64 * 0.25
          sym += (q + 1) * mult
          mult *= 3
        end
        book.write_symbol(writer, sym)
        k += 4
      end
    end

    private def write_headers : Nil
      # Packet 0: Identification header on its own BOS Ogg page
      @ogg.write_packet(build_identification_packet, 0_i64, bos: true, flush: true)
      # Packet 1: Comment header (can share page with setup header)
      @ogg.write_packet(build_comment_packet, 0_i64, flush: false)
      # Packet 2: Setup header (must flush page before audio packets begin)
      @ogg.write_packet(build_setup_packet, 0_i64, flush: true)
    end

    private def build_identification_packet : Bytes
      io = IO::Memory.new(30)
      io.write_byte(0x01_u8)
      io.write(VORBIS_MAGIC)
      IO::ByteFormat::LittleEndian.encode(0_u32, io) # version
      io.write_byte(@channels.to_u8)
      IO::ByteFormat::LittleEndian.encode(@sample_rate.to_u32, io)
      IO::ByteFormat::LittleEndian.encode(0_i32, io) # bitrate max
      IO::ByteFormat::LittleEndian.encode(0_i32, io) # bitrate nominal
      IO::ByteFormat::LittleEndian.encode(0_i32, io) # bitrate min
      # blocksize_0 = 2048 (exp 11), blocksize_1 = 2048 (exp 11) -> 0xBB
      io.write_byte(0xBB_u8)
      io.write_byte(0x01_u8) # framing flag
      io.to_slice
    end

    private def build_comment_packet : Bytes
      vendor_bytes = VENDOR_STRING.to_slice
      io = IO::Memory.new(16 + vendor_bytes.size)
      io.write_byte(0x03_u8)
      io.write(VORBIS_MAGIC)
      IO::ByteFormat::LittleEndian.encode(vendor_bytes.size.to_u32, io)
      io.write(vendor_bytes)
      IO::ByteFormat::LittleEndian.encode(0_u32, io) # 0 user comments
      io.write_byte(0x01_u8)                         # framing bit
      io.to_slice
    end

    private def build_setup_packet : Bytes
      writer = BitWriter.new(512)
      writer.write_bits(0x05, 8)
      writer.write_bytes(VORBIS_MAGIC)

      # Codebooks (8)
      writer.write_bits(@books.size - 1, 8)
      @books.each(&.write_header(writer))

      # Time domain transforms (1 zero placeholder)
      writer.write_bits(0, 6)
      writer.write_bits(0, 16)

      # Floors (1 Floor 1)
      write_floor1_header(writer)

      # Residues (1 Residue 1)
      write_residue1_header(writer)

      # Mappings (1 Mapping 0, 1 submap, no coupling)
      writer.write_bits(0, 6)  # count - 1
      writer.write_bits(0, 16) # mapping type 0
      writer.write_bits(0, 1)  # 1 submap
      writer.write_bits(0, 1)  # 0 coupling steps
      writer.write_bits(0, 2)  # reserved
      writer.write_bits(0, 8)  # time placeholder
      writer.write_bits(0, 8)  # submap_floor = 0
      writer.write_bits(0, 8)  # submap_residue = 0

      # Modes (1 mode, blockflag = 0)
      writer.write_bits(0, 6)  # count - 1
      writer.write_bits(0, 1)  # blockflag = 0 (blocksize_0 = 2048)
      writer.write_bits(0, 16) # windowtype = 0
      writer.write_bits(0, 16) # transformtype = 0
      writer.write_bits(0, 8)  # mapping = 0

      # Framing flag
      writer.write_bits(1, 1)
      writer.to_slice
    end

    private def write_floor1_header(writer : BitWriter) : Nil
      writer.write_bits(0, 6)  # floor count - 1
      writer.write_bits(1, 16) # Floor type 1
      writer.write_bits(FLOOR_PART_CLS.size, 5)
      FLOOR_PART_CLS.each { |cls| writer.write_bits(cls, 4) }

      FLOOR_CLS_DIMS.each do |dim|
        writer.write_bits(dim - 1, 3)
        writer.write_bits(0, 2) # 0 subclasses
        writer.write_bits(1, 8) # subclass book = book 0 (stored as book + 1)
      end

      writer.write_bits(1, 2)  # multiplier = 2 (stored as mult - 1)
      writer.write_bits(10, 4) # rangebits = 10
      (2...FLOOR_X_LIST.size).each do |i|
        writer.write_bits(FLOOR_X_LIST[i], 10)
      end
    end

    private def write_residue1_header(writer : BitWriter) : Nil
      writer.write_bits(0, 6)           # residue count - 1
      writer.write_bits(1, 16)          # Residue type 1
      writer.write_bits(0, 24)          # begin = 0
      writer.write_bits(HALF_BLOCK, 24) # end = 1024
      writer.write_bits(PARTITION_SIZE - 1, 24)
      writer.write_bits(3, 6) # classifications = 4 (stored as -1)
      writer.write_bits(1, 8) # classbook = Book 1

      cascades = [0b0000, 0b0011, 0b0111, 0b1111]
      cascades.each do |mask|
        low = mask & 0x07
        high = mask >> 3
        writer.write_bits(low, 3)
        if high > 0
          writer.write_bits(1, 1)
          writer.write_bits(high, 5)
        else
          writer.write_bits(0, 1)
        end
      end

      # Books matching set cascade bits:
      # Class 0: none
      # Class 1: pass 0 -> 5, pass 1 -> 7
      # Class 2: pass 0 -> 3, pass 1 -> 6, pass 2 -> 7
      # Class 3: pass 0 -> 2, pass 1 -> 4, pass 2 -> 6, pass 3 -> 7
      [5, 7, 3, 6, 7, 2, 4, 6, 7].each do |book_idx|
        writer.write_bits(book_idx, 8)
      end
    end

    private def build_full_window : Array(Float64)
      half = HALF_BLOCK.to_f64
      Array(Float64).new(BLOCKSIZE) do |i|
        if i < HALF_BLOCK
          BitMath.vorbis_slope(i.to_f64, half)
        else
          BitMath.vorbis_slope((BLOCKSIZE - 1 - i).to_f64, half)
        end
      end
    end

    private def build_encoder_codebooks : Array(EncBook)
      [
        build_floor_book,
        build_class_book,
        build_dim2_book(-64.0, 16.0, 9),
        build_dim2_book(-16.0, 4.0, 9),
        build_dim2_book(-8.0, 4.0, 5),
        build_dim2_book(-4.0, 1.0, 9),
        build_dim2_book(-2.0, 1.0, 5),
        build_dim4_fine_book,
      ]
    end

    private def build_floor_book : EncBook
      weights = Array(Int64).new(128) do |i|
        i == 0 ? 4000_i64 : Math.max(1_i64, (2000.0 / (1.0 + i.to_f64 * 0.7)).to_i64)
      end
      lengths = compute_huffman_lengths(weights, 15)
      EncBook.new(1, 128, 0, 0.0, 0.0, 1, Array(UInt32).new, lengths)
    end

    private def build_class_book : EncBook
      cls_w = [6_i64, 5_i64, 3_i64, 1_i64]
      weights = Array(Int64).new(256) do |idx|
        c0 = (idx >> 6) & 3
        c1 = (idx >> 4) & 3
        c2 = (idx >> 2) & 3
        c3 = idx & 3
        cls_w[c0] * cls_w[c1] * cls_w[c2] * cls_w[c3]
      end
      lengths = compute_huffman_lengths(weights, 15)
      EncBook.new(4, 256, 0, 0.0, 0.0, 1, Array(UInt32).new, lengths)
    end

    private def build_dim2_book(min_val : Float64, delta_val : Float64, radix : Int32) : EncBook
      half = radix // 2
      entries = radix * radix
      weights = Array(Int64).new(entries) do |idx|
        d0 = (idx % radix - half).abs
        d1 = (idx // radix - half).abs
        Math.max(1_i64, (4000.0 * Math.exp(-0.9 * (d0 + d1))).to_i64)
      end
      lengths = compute_huffman_lengths(weights, 15)
      mults = Array(UInt32).new(radix, &.to_u32)
      vbits = BitMath.ilog(radix - 1)
      EncBook.new(2, entries, 1, min_val, delta_val, vbits, mults, lengths)
    end

    private def build_dim4_fine_book : EncBook
      weights = Array(Int64).new(81) do |idx|
        n0 = (idx % 3 - 1).abs
        n1 = ((idx // 3) % 3 - 1).abs
        n2 = ((idx // 9) % 3 - 1).abs
        n3 = ((idx // 27) % 3 - 1).abs
        Math.max(1_i64, (2000.0 * Math.exp(-0.7 * (n0 + n1 + n2 + n3))).to_i64)
      end
      lengths = compute_huffman_lengths(weights, 15)
      EncBook.new(4, 81, 1, -0.25, 0.25, 2, [0_u32, 1_u32, 2_u32], lengths)
    end

    private def compute_huffman_lengths(weights : Array(Int64), max_len : Int32) : Array(UInt8)
      n = weights.size
      nodes = Array(Tuple(Int64, Int32)).new(n) { |i| {weights[i], i} }
      parent = Array(Int32).new(2 * n, -1)
      next_node = n

      while nodes.size > 1
        nodes.sort_by! { |entry| entry[0] }
        a = nodes.shift
        b = nodes.shift
        parent[a[1]] = next_node
        parent[b[1]] = next_node
        nodes << {a[0] + b[0], next_node}
        next_node += 1
      end

      depths = Array(Int32).new(n) do |i|
        d = 0
        curr = i
        while parent[curr] >= 0
          d += 1
          curr = parent[curr]
        end
        d == 0 ? 1 : (d > max_len ? max_len : d)
      end

      rebalance_kraft(depths, max_len)
      depths.map(&.to_u8)
    end

    private def rebalance_kraft(depths : Array(Int32), max_len : Int32) : Nil
      target = 1_i64 << max_len
      kraft = 0_i64
      depths.each { |depth| kraft += 1_i64 << (max_len - depth) }

      while kraft > target
        idx = depths.rindex { |depth| depth < max_len }
        break unless idx
        kraft -= 1_i64 << (max_len - depths[idx] - 1)
        depths[idx] += 1
      end

      while kraft < target
        diff = target - kraft
        idx = depths.index { |depth| depth > 1 && (1_i64 << (max_len - depth)) <= diff }
        break unless idx
        kraft += 1_i64 << (max_len - depths[idx])
        depths[idx] -= 1
      end
    end
  end
end
