module Kino::Vorbis
  class Decoder
    # Vorbis I IMDCT scale factor (unscaled sum per Vorbis I spec §4.3.7, verified against ffmpeg)
    IMDCT_SCALE = 1.0

    getter sample_rate : Int32
    getter channels : Int32
    getter vendor : String
    getter comments : Hash(String, String)
    getter raw_comments : Array(String)
    getter total_frames : Int64?
    getter current_frame : Int64 = 0_i64

    @io : IO
    @ogg : Kino::Ogg::Reader
    @serial_number : UInt32
    @ident : IdentificationHeader
    @setup : SetupHeader
    @data_start_pos : Int64?

    @mdct_short : MDCT
    @mdct_long : MDCT
    @slope_short : Array(Float64)
    @slope_long : Array(Float64)

    # Reusable per-channel work buffers
    @residue_bufs : Array(Slice(Float64))
    @floor_buf : Slice(Float64)
    @spectrum_buf : Slice(Float64)
    @time_bufs : Array(Slice(Float64))
    @prev_time : Array(Slice(Float64))
    @prev_blocksize : Int32 = 0
    @has_prev : Bool = false

    # Streaming output state
    @pcm_buffer : Array(Float32)
    @pcm_offset : Int32 = 0
    @stream_frames_decoded : Int64 = 0_i64
    @first_audio_page : Bool = true
    @eos_reached : Bool = false

    def initialize(@io : IO)
      @ogg = Kino::Ogg::Reader.new(@io)

      id_pkt = read_required_packet("identification header")
      @serial_number = id_pkt.serial_number
      @ident = IdentificationHeader.parse(id_pkt.data)

      comment_pkt = read_stream_packet("comment header")
      comment_hdr = CommentHeader.parse(comment_pkt.data)
      @vendor = comment_hdr.vendor
      @comments = comment_hdr.comments
      @raw_comments = comment_hdr.raw_comments

      setup_pkt = read_stream_packet("setup header")
      @setup = SetupHeader.parse(setup_pkt.data, @ident.channels)

      @sample_rate = @ident.sample_rate
      @channels = @ident.channels

      @data_start_pos = capture_stream_pos
      @total_frames = @ogg.last_granule_position(@serial_number)

      @mdct_short = MDCT.new(@ident.blocksize_0)
      @mdct_long = @ident.blocksize_1 == @ident.blocksize_0 ? @mdct_short : MDCT.new(@ident.blocksize_1)
      @slope_short = build_slope_window(@ident.blocksize_0 >> 1)
      @slope_long = @ident.blocksize_1 == @ident.blocksize_0 ? @slope_short : build_slope_window(@ident.blocksize_1 >> 1)

      max_half = @ident.blocksize_1 >> 1
      @residue_bufs = Array(Slice(Float64)).new(@channels) { Slice(Float64).new(max_half, 0.0) }
      @floor_buf = Slice(Float64).new(max_half, 0.0)
      @spectrum_buf = Slice(Float64).new(max_half, 0.0)
      @time_bufs = Array(Slice(Float64)).new(@channels) { Slice(Float64).new(@ident.blocksize_1, 0.0) }
      @prev_time = Array(Slice(Float64)).new(@channels) { Slice(Float64).new(@ident.blocksize_1, 0.0) }
      @pcm_buffer = Array(Float32).new
    end

    def read(buffer : Slice(Float32)) : Int32
      max_frames = buffer.size // @channels
      return 0 if max_frames <= 0

      frames_written = 0
      while frames_written < max_frames
        while available_frames == 0 && !@eos_reached
          fill_next_page
        end
        break if available_frames == 0

        to_copy = Math.min(max_frames - frames_written, available_frames)
        sample_count = to_copy * @channels
        dst = buffer[frames_written * @channels, sample_count]
        src = @pcm_buffer.to_unsafe + @pcm_offset
        dst.copy_from(src, sample_count)

        @pcm_offset += sample_count
        frames_written += to_copy
        @current_frame += to_copy

        if @pcm_offset >= @pcm_buffer.size
          @pcm_buffer.clear
          @pcm_offset = 0
        end
      end

      frames_written
    end

    def decode_all : Decoded
      result = Array(Float32).new
      chunk = Slice(Float32).new(4096 * @channels)
      loop do
        frames = read(chunk)
        break if frames == 0
        count = frames * @channels
        count.times { |i| result << chunk[i] }
      end
      Decoded.new(result.to_unsafe.to_slice(result.size), @sample_rate, @channels)
    end

    def seek(frame : Int64) : Nil
      start_pos = @data_start_pos
      raise Error.new("Cannot seek on non-seekable IO") unless start_pos

      target = frame < 0_i64 ? 0_i64 : frame
      if total = @total_frames
        target = total if target > total
      end

      if target <= @ident.blocksize_1.to_i64 * 2_i64
        seek_from_start(start_pos, target)
        return
      end

      seek_with_bisection(start_pos, target)
    end

    private def seek_from_start(start_pos : Int64, target : Int64) : Nil
      @io.seek(start_pos)
      @ogg = Kino::Ogg::Reader.new(@io, serial_number: @serial_number)
      reset_decode_state
      skip_decoded_frames(target)
    end

    private def seek_with_bisection(start_pos : Int64, target : Int64) : Nil
      backoff = @ident.blocksize_1.to_i64
      loop do
        seek_gp = target - backoff
        if seek_gp <= 0_i64
          seek_from_start(start_pos, target)
          return
        end

        unless @ogg.seek_to_granule(seek_gp, @serial_number)
          seek_from_start(start_pos, target)
          return
        end

        reset_decode_state
        @first_audio_page = false
        page_gp, saw_eos = decode_seek_landing_page
        if page_gp.nil?
          seek_from_start(start_pos, target)
          return
        end

        # An EOS page may have trailing gapless-trimmed samples after page_gp,
        # so its start granule cannot be inferred from (page_gp - page_frames).
        # Back off to a preceding non-EOS page and advance forward cleanly.
        if saw_eos
          backoff *= 2_i64
          next
        end

        page_frames = (@pcm_buffer.size // @channels).to_i64
        page_start = page_gp - page_frames
        if page_start < 0_i64
          seek_from_start(start_pos, target)
          return
        elsif target >= page_start && target <= page_gp
          discard = (target - page_start).to_i32
          @pcm_offset = discard * @channels
          @current_frame = target
          @stream_frames_decoded = page_gp
          return
        elsif target > page_gp
          @pcm_buffer.clear
          @pcm_offset = 0
          @current_frame = page_gp
          @stream_frames_decoded = page_gp
          skip_decoded_frames(target - page_gp)
          return
        end

        backoff *= 2_i64
      end
    end

    private def decode_seek_landing_page : {Int64?, Bool}
      while pkt = read_next_stream_packet
        next if pkt.data.empty? || (pkt.data[0] & 0x01_u8) != 0_u8

        decode_audio_packet(pkt.data)
        if pkt.eos?
          @eos_reached = true
          return {pkt.granule_position >= 0 ? pkt.granule_position : nil, true}
        end
        return {pkt.granule_position, false} if pkt.granule_position >= 0
      end
      {nil, false}
    end

    private def skip_decoded_frames(frames_to_skip : Int64) : Nil
      remaining = frames_to_skip
      scratch = Slice(Float32).new(1024 * @channels)
      while remaining > 0
        want = remaining > 1024_i64 ? 1024 : remaining.to_i32
        got = read(scratch[0, want * @channels])
        break if got == 0
        remaining -= got
      end
    end

    private def reset_decode_state : Nil
      @has_prev = false
      @prev_blocksize = 0
      @pcm_buffer.clear
      @pcm_offset = 0
      @stream_frames_decoded = 0_i64
      @current_frame = 0_i64
      @first_audio_page = true
      @eos_reached = false
    end

    private def available_frames : Int32
      (@pcm_buffer.size - @pcm_offset) // @channels
    end

    private def fill_next_page : Nil
      @pcm_buffer.clear
      @pcm_offset = 0
      page_start_frames = @stream_frames_decoded
      last_granule, saw_eos = decode_page_packets

      @eos_reached = true if last_granule < 0 && !saw_eos && @pcm_buffer.empty?
      apply_page_granule_trim(page_start_frames, last_granule, saw_eos)
      @first_audio_page = false if !@pcm_buffer.empty? || last_granule > 0 || saw_eos
    end

    private def decode_page_packets : {Int64, Bool}
      last_granule = -1_i64
      saw_eos = false

      while pkt = read_next_stream_packet
        if !pkt.data.empty? && (pkt.data[0] & 0x01_u8) == 0_u8
          @stream_frames_decoded += decode_audio_packet(pkt.data)
        end
        last_granule = pkt.granule_position if pkt.granule_position >= 0
        if pkt.eos?
          saw_eos = true
          @eos_reached = true
          break
        end
        break if last_granule >= 0
      end

      {last_granule, saw_eos}
    end

    private def apply_page_granule_trim(
      page_start_frames : Int64,
      last_granule : Int64,
      saw_eos : Bool,
    ) : Nil
      return if last_granule < 0

      if @first_audio_page && !saw_eos
        page_frames = @stream_frames_decoded - page_start_frames
        if page_frames > last_granule
          trim = (page_frames - last_granule).to_i32
          max_trim = @pcm_buffer.size // @channels
          trim = max_trim if trim > max_trim
          @pcm_offset = trim * @channels
          @stream_frames_decoded = last_granule
        end
      elsif saw_eos && @stream_frames_decoded > last_granule
        excess = (@stream_frames_decoded - last_granule).to_i32
        trim_samples = excess * @channels
        if trim_samples >= @pcm_buffer.size - @pcm_offset
          @pcm_buffer.clear
          @pcm_offset = 0
        else
          @pcm_buffer.truncate(0, @pcm_buffer.size - trim_samples)
        end
        @stream_frames_decoded = last_granule
      end
    end

    private def decode_audio_packet(data : Bytes) : Int32
      reader = BitReader.new(data)
      packet_type = reader.read_bits(1)
      return 0 if reader.overread? || packet_type != 0_u32

      mode_bits = BitMath.ilog(@setup.modes.size - 1)
      mode_idx = reader.read_bits_i32(mode_bits)
      return 0 if reader.overread? || mode_idx >= @setup.modes.size

      mode = @setup.modes[mode_idx]
      mapping = @setup.mappings[mode.mapping]
      blocksize = mode.blockflag? ? @ident.blocksize_1 : @ident.blocksize_0
      half_n = blocksize >> 1

      prev_flag = mode.blockflag? ? (reader.read_bits(1) != 0) : false
      next_flag = mode.blockflag? ? (reader.read_bits(1) != 0) : false
      return 0 if reader.overread?

      floor_packets, no_residue = decode_floors(reader, mapping)
      propagate_coupling_flags(mapping, no_residue)
      decode_submap_residues(reader, mapping, no_residue, half_n)
      apply_inverse_coupling(mapping, half_n)
      synthesize_time_domain(mapping, floor_packets, blocksize, mode.blockflag?, prev_flag, next_flag)

      overlap_and_emit(blocksize)
    end

    private def decode_floors(reader : BitReader, mapping : Mapping) : {Array(FloorPacket?), Array(Bool)}
      floor_packets = Array(FloorPacket?).new(@channels, nil)
      no_residue = Array(Bool).new(@channels, true)

      @channels.times do |chan|
        floor = @setup.floors[mapping.submap_floor[mapping.mux[chan]]]
        pkt = floor.decode_packet(reader, @setup.codebooks)
        floor_packets[chan] = pkt
        no_residue[chan] = pkt.nil?
      end

      {floor_packets, no_residue}
    end

    private def propagate_coupling_flags(mapping : Mapping, no_residue : Array(Bool)) : Nil
      mapping.coupling_magnitude.size.times do |i|
        m = mapping.coupling_magnitude[i]
        a = mapping.coupling_angle[i]
        if !no_residue[m] || !no_residue[a]
          no_residue[m] = false
          no_residue[a] = false
        end
      end
    end

    private def decode_submap_residues(
      reader : BitReader,
      mapping : Mapping,
      no_residue : Array(Bool),
      half_n : Int32,
    ) : Nil
      mapping.submaps.times do |submap|
        sub_vecs = Array(Slice(Float64)).new
        sub_dnd = Array(Bool).new

        @channels.times do |chan|
          next unless mapping.mux[chan] == submap
          vec = @residue_bufs[chan][0, half_n]
          vec.fill(0.0)
          sub_vecs << vec
          sub_dnd << no_residue[chan]
        end

        next if sub_vecs.empty?
        residue = @setup.residues[mapping.submap_residue[submap]]
        residue.decode(reader, @setup.codebooks, sub_vecs, sub_dnd, half_n)
      end
    end

    private def apply_inverse_coupling(mapping : Mapping, half_n : Int32) : Nil
      i = mapping.coupling_magnitude.size - 1
      while i >= 0
        mag = @residue_bufs[mapping.coupling_magnitude[i]]
        ang = @residue_bufs[mapping.coupling_angle[i]]

        half_n.times do |k|
          m = mag[k]
          a = ang[k]
          if m > 0.0
            if a > 0.0
              ang[k] = m - a
            else
              ang[k] = m
              mag[k] = m + a
            end
          else
            if a > 0.0
              ang[k] = m + a
            else
              ang[k] = m
              mag[k] = m - a
            end
          end
        end

        i -= 1
      end
    end

    private def synthesize_time_domain(
      mapping : Mapping,
      floor_packets : Array(FloorPacket?),
      blocksize : Int32,
      long_block : Bool,
      prev_flag : Bool,
      next_flag : Bool,
    ) : Nil
      half_n = blocksize >> 1
      mdct = long_block ? @mdct_long : @mdct_short

      @channels.times do |chan|
        time_out = @time_bufs[chan][0, blocksize]
        fp = floor_packets[chan]
        unless fp
          time_out.fill(0.0)
          next
        end

        floor = @setup.floors[mapping.submap_floor[mapping.mux[chan]]]
        floor.synthesize(fp, @floor_buf, half_n)

        res = @residue_bufs[chan]
        half_n.times do |k|
          @spectrum_buf[k] = res[k] * @floor_buf[k]
        end

        mdct.inverse(@spectrum_buf[0, half_n], time_out, scale: IMDCT_SCALE)
        apply_window(time_out, blocksize, long_block, prev_flag, next_flag)
      end
    end

    private def apply_window(
      samples : Slice(Float64),
      n : Int32,
      long_block : Bool,
      prev_flag : Bool,
      next_flag : Bool,
    ) : Nil
      center = n >> 1
      short_n = @ident.blocksize_0

      if long_block && !prev_flag
        left_start = (n >> 2) - (short_n >> 2)
        left_end = (n >> 2) + (short_n >> 2)
        left_slope = @slope_short
      else
        left_start = 0
        left_end = center
        left_slope = long_block ? @slope_long : @slope_short
      end

      if long_block && !next_flag
        right_start = (n * 3 >> 2) - (short_n >> 2)
        right_end = (n * 3 >> 2) + (short_n >> 2)
        right_slope = @slope_short
      else
        right_start = center
        right_end = n
        right_slope = long_block ? @slope_long : @slope_short
      end

      left_start.times { |i| samples[i] = 0.0 }
      (left_end - left_start).times do |i|
        samples[left_start + i] *= left_slope[i]
      end

      right_len = right_end - right_start
      right_len.times do |i|
        samples[right_start + i] *= right_slope[right_len - 1 - i]
      end
      (right_end...n).each { |i| samples[i] = 0.0 }
    end

    private def overlap_and_emit(curr_n : Int32) : Int32
      unless @has_prev
        swap_prev_buffers(curr_n)
        @has_prev = true
        return 0
      end

      prev_n = @prev_blocksize
      out_frames = (prev_n + curr_n) >> 2

      if prev_n == curr_n
        emit_same_size_overlap(curr_n >> 1)
      elsif prev_n > curr_n
        emit_long_to_short_overlap(prev_n, curr_n)
      else
        emit_short_to_long_overlap(prev_n, curr_n)
      end

      swap_prev_buffers(curr_n)
      out_frames
    end

    private def emit_same_size_overlap(half : Int32) : Nil
      half.times do |i|
        @channels.times do |chan|
          @pcm_buffer << (@prev_time[chan][half + i] + @time_bufs[chan][i]).to_f32
        end
      end
    end

    private def emit_long_to_short_overlap(prev_n : Int32, curr_n : Int32) : Nil
      prev_half = prev_n >> 1
      curr_half = curr_n >> 1
      flat_len = (prev_n - curr_n) >> 2
      overlap_start = prev_half + flat_len

      flat_len.times do |i|
        @channels.times do |chan|
          @pcm_buffer << @prev_time[chan][prev_half + i].to_f32
        end
      end

      curr_half.times do |i|
        @channels.times do |chan|
          @pcm_buffer << (@prev_time[chan][overlap_start + i] + @time_bufs[chan][i]).to_f32
        end
      end
    end

    private def emit_short_to_long_overlap(prev_n : Int32, curr_n : Int32) : Nil
      prev_half = prev_n >> 1
      curr_start = (curr_n - prev_n) >> 2
      flat_len = (curr_n - prev_n) >> 2
      flat_start = curr_start + prev_half

      prev_half.times do |i|
        @channels.times do |chan|
          @pcm_buffer << (@prev_time[chan][prev_half + i] + @time_bufs[chan][curr_start + i]).to_f32
        end
      end

      flat_len.times do |i|
        @channels.times do |chan|
          @pcm_buffer << @time_bufs[chan][flat_start + i].to_f32
        end
      end
    end

    private def swap_prev_buffers(curr_n : Int32) : Nil
      @channels.times do |chan|
        tmp = @prev_time[chan]
        @prev_time[chan] = @time_bufs[chan]
        @time_bufs[chan] = tmp
      end
      @prev_blocksize = curr_n
    end

    private def build_slope_window(half_n : Int32) : Array(Float64)
      nf = half_n.to_f64
      Array(Float64).new(half_n) { |x| BitMath.vorbis_slope(x.to_f64, nf) }
    end

    private def read_required_packet(label : String) : Kino::Ogg::Packet
      pkt = @ogg.read_packet
      raise Error.new("Unexpected EOF while reading Vorbis #{label}") unless pkt
      pkt
    end

    private def read_stream_packet(label : String) : Kino::Ogg::Packet
      while pkt = @ogg.read_packet
        return pkt if pkt.serial_number == @serial_number
      end
      raise Error.new("Unexpected EOF while reading Vorbis #{label}")
    end

    private def read_next_stream_packet : Kino::Ogg::Packet?
      while pkt = @ogg.read_packet
        return pkt if pkt.serial_number == @serial_number
      end
      nil
    end

    private def capture_stream_pos : Int64?
      @io.pos.to_i64
    rescue IO::Error
      nil
    end
  end
end
