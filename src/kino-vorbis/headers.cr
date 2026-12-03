module Kino::Vorbis
  VORBIS_MAGIC = Bytes[0x76_u8, 0x6F_u8, 0x72_u8, 0x62_u8, 0x69_u8, 0x73_u8] # "vorbis"

  struct IdentificationHeader
    getter version : UInt32
    getter channels : Int32
    getter sample_rate : Int32
    getter bitrate_maximum : Int32
    getter bitrate_nominal : Int32
    getter bitrate_minimum : Int32
    getter blocksize_0 : Int32
    getter blocksize_1 : Int32

    def self.parse(packet : Bytes) : IdentificationHeader
      raise Error.new("Identification header too short") if packet.size < 30
      validate_common_header(packet, 0x01_u8)

      version = IO::ByteFormat::LittleEndian.decode(UInt32, packet[7, 4])
      raise Error.new("Unsupported Vorbis version: #{version}") unless version == 0_u32

      channels = packet[11].to_i32
      sample_rate = IO::ByteFormat::LittleEndian.decode(UInt32, packet[12, 4]).to_i32
      raise Error.new("Invalid Vorbis channels: #{channels}") if channels <= 0
      raise Error.new("Invalid Vorbis sample rate: #{sample_rate}") if sample_rate <= 0

      bitrate_max = IO::ByteFormat::LittleEndian.decode(Int32, packet[16, 4])
      bitrate_nom = IO::ByteFormat::LittleEndian.decode(Int32, packet[20, 4])
      bitrate_min = IO::ByteFormat::LittleEndian.decode(Int32, packet[24, 4])

      bs_byte = packet[28]
      exp0 = (bs_byte & 0x0F_u8).to_i32
      exp1 = ((bs_byte >> 4) & 0x0F_u8).to_i32
      validate_blocksize_exponents(exp0, exp1)

      framing = packet[29] & 0x01_u8
      raise Error.new("Invalid identification header framing flag") unless framing == 1_u8

      new(version, channels, sample_rate, bitrate_max, bitrate_nom, bitrate_min, 1 << exp0, 1 << exp1)
    end

    def initialize(
      @version : UInt32,
      @channels : Int32,
      @sample_rate : Int32,
      @bitrate_maximum : Int32,
      @bitrate_nominal : Int32,
      @bitrate_minimum : Int32,
      @blocksize_0 : Int32,
      @blocksize_1 : Int32,
    )
    end

    private def self.validate_blocksize_exponents(exp0 : Int32, exp1 : Int32) : Nil
      if exp0 < 6 || exp0 > 13 || exp1 < 6 || exp1 > 13 || exp0 > exp1
        raise Error.new("Invalid Vorbis blocksize exponents: #{exp0}, #{exp1}")
      end
    end

    def self.validate_common_header(packet : Bytes, expected_type : UInt8) : Nil
      raise Error.new("Vorbis header packet too short") if packet.size < 7
      if packet[0] != expected_type
        raise Error.new("Expected Vorbis packet type 0x#{expected_type.to_s(16)}, got 0x#{packet[0].to_s(16)}")
      end
      if packet[1, 6] != VORBIS_MAGIC
        raise Error.new("Invalid Vorbis header signature")
      end
    end
  end

  struct CommentHeader
    getter vendor : String
    getter comments : Hash(String, String)
    getter raw_comments : Array(String)

    def self.parse(packet : Bytes) : CommentHeader
      IdentificationHeader.validate_common_header(packet, 0x03_u8)
      vendor, pos = read_prefixed_string(packet, 7, "vendor")
      comment_count = read_u32_at(packet, pos, "list length").to_i32
      pos += 4

      comments = Hash(String, String).new
      raw_comments = Array(String).new(Math.max(comment_count, 0))

      comment_count.times do
        entry, pos = read_prefixed_string(packet, pos, "comment entry")
        raw_comments << entry
        if eq_idx = entry.index('=')
          comments[entry[0, eq_idx].upcase] = entry[(eq_idx + 1)..]
        end
      end

      raise Error.new("Missing comment header framing bit") if pos >= packet.size || (packet[pos] & 0x01_u8) != 1_u8
      new(vendor, comments, raw_comments)
    end

    private def self.read_u32_at(packet : Bytes, pos : Int32, label : String) : UInt32
      raise Error.new("Truncated comment header (#{label})") if pos + 4 > packet.size
      IO::ByteFormat::LittleEndian.decode(UInt32, packet[pos, 4])
    end

    private def self.read_prefixed_string(packet : Bytes, pos : Int32, label : String) : {String, Int32}
      len = read_u32_at(packet, pos, "#{label} length").to_i32
      str_start = pos + 4
      raise Error.new("Truncated comment header (#{label})") if len < 0 || str_start + len > packet.size
      {String.new(packet[str_start, len]), str_start + len}
    end

    def initialize(
      @vendor : String,
      @comments : Hash(String, String),
      @raw_comments : Array(String),
    )
    end
  end

  struct Mapping
    getter submaps : Int32
    getter coupling_magnitude : Array(Int32)
    getter coupling_angle : Array(Int32)
    getter mux : Array(Int32)
    getter submap_floor : Array(Int32)
    getter submap_residue : Array(Int32)

    def self.parse(
      reader : BitReader,
      channels : Int32,
      floor_count : Int32,
      residue_count : Int32,
    ) : Mapping
      mapping_type = reader.read_bits_i32(16)
      raise Error.new("Unsupported mapping type: #{mapping_type}") unless mapping_type == 0

      submaps = reader.read_bits(1) != 0 ? (reader.read_bits_i32(4) + 1) : 1
      coupling_mag, coupling_ang = parse_coupling(reader, channels)

      reserved = reader.read_bits(2)
      raise Error.new("Non-zero reserved bits in mapping") unless reserved == 0_u32

      mux = parse_mux(reader, channels, submaps)
      submap_floor, submap_residue = parse_submaps(reader, submaps, floor_count, residue_count)
      raise Error.new("Unexpected EOF in mapping header") if reader.overread?

      new(submaps, coupling_mag, coupling_ang, mux, submap_floor, submap_residue)
    end

    private def self.parse_coupling(reader : BitReader, channels : Int32) : {Array(Int32), Array(Int32)}
      mag = Array(Int32).new
      ang = Array(Int32).new
      return {mag, ang} if reader.read_bits(1) == 0_u32

      steps = reader.read_bits_i32(8) + 1
      bits = BitMath.ilog(channels - 1)
      steps.times do
        m = reader.read_bits_i32(bits)
        a = reader.read_bits_i32(bits)
        if m == a || m >= channels || a >= channels
          raise Error.new("Invalid channel coupling pair: (#{m}, #{a})")
        end
        mag << m
        ang << a
      end
      {mag, ang}
    end

    private def self.parse_mux(reader : BitReader, channels : Int32, submaps : Int32) : Array(Int32)
      return Array(Int32).new(channels, 0) if submaps <= 1

      Array(Int32).new(channels) do
        idx = reader.read_bits_i32(4)
        raise Error.new("Mapping mux out of range: #{idx}") if idx >= submaps
        idx
      end
    end

    private def self.parse_submaps(
      reader : BitReader,
      submaps : Int32,
      floor_count : Int32,
      residue_count : Int32,
    ) : {Array(Int32), Array(Int32)}
      floors = Array(Int32).new(submaps)
      residues = Array(Int32).new(submaps)
      submaps.times do
        reader.read_bits(8) # time placeholder
        fl = reader.read_bits_i32(8)
        rs = reader.read_bits_i32(8)
        raise Error.new("Submap floor out of range: #{fl}") if fl >= floor_count
        raise Error.new("Submap residue out of range: #{rs}") if rs >= residue_count
        floors << fl
        residues << rs
      end
      {floors, residues}
    end

    def initialize(
      @submaps : Int32,
      @coupling_magnitude : Array(Int32),
      @coupling_angle : Array(Int32),
      @mux : Array(Int32),
      @submap_floor : Array(Int32),
      @submap_residue : Array(Int32),
    )
    end
  end

  struct Mode
    getter? blockflag : Bool
    getter mapping : Int32

    def initialize(@blockflag : Bool, @mapping : Int32)
    end
  end

  class SetupHeader
    getter codebooks : Array(Codebook)
    getter floors : Array(Floor)
    getter residues : Array(Residue)
    getter mappings : Array(Mapping)
    getter modes : Array(Mode)

    def self.parse(packet : Bytes, channels : Int32) : SetupHeader
      IdentificationHeader.validate_common_header(packet, 0x05_u8)
      reader = BitReader.new(packet[7..])

      codebooks = parse_codebooks(reader)
      parse_time_domain_transforms(reader)
      floors = parse_floors(reader, codebooks.size)
      residues = parse_residues(reader, codebooks.size)
      mappings = parse_mappings(reader, channels, floors.size, residues.size)
      modes = parse_modes(reader, mappings.size)

      framing = reader.read_bits(1)
      raise Error.new("Invalid setup header framing flag") if reader.overread? || framing != 1_u32

      new(codebooks, floors, residues, mappings, modes)
    end

    def initialize(
      @codebooks : Array(Codebook),
      @floors : Array(Floor),
      @residues : Array(Residue),
      @mappings : Array(Mapping),
      @modes : Array(Mode),
    )
    end

    private def self.parse_codebooks(reader : BitReader) : Array(Codebook)
      count = reader.read_bits_i32(8) + 1
      Array(Codebook).new(count) { Codebook.parse(reader) }
    end

    private def self.parse_time_domain_transforms(reader : BitReader) : Nil
      count = reader.read_bits_i32(6) + 1
      count.times do
        val = reader.read_bits(16)
        raise Error.new("Non-zero time domain transform placeholder") unless val == 0_u32
      end
    end

    private def self.parse_floors(reader : BitReader, codebook_count : Int32) : Array(Floor)
      count = reader.read_bits_i32(6) + 1
      Array(Floor).new(count) do
        floor_type = reader.read_bits_i32(16)
        case floor_type
        when 0 then Floor0.parse(reader, codebook_count).as(Floor)
        when 1 then Floor1.parse(reader, codebook_count).as(Floor)
        else        raise Error.new("Unsupported floor type: #{floor_type}")
        end
      end
    end

    private def self.parse_residues(reader : BitReader, codebook_count : Int32) : Array(Residue)
      count = reader.read_bits_i32(6) + 1
      Array(Residue).new(count) do
        residue_type = reader.read_bits_i32(16)
        Residue.parse(reader, residue_type, codebook_count)
      end
    end

    private def self.parse_mappings(
      reader : BitReader,
      channels : Int32,
      floor_count : Int32,
      residue_count : Int32,
    ) : Array(Mapping)
      count = reader.read_bits_i32(6) + 1
      Array(Mapping).new(count) { Mapping.parse(reader, channels, floor_count, residue_count) }
    end

    private def self.parse_modes(reader : BitReader, mapping_count : Int32) : Array(Mode)
      count = reader.read_bits_i32(6) + 1
      Array(Mode).new(count) do
        blockflag = reader.read_bits(1) != 0
        windowtype = reader.read_bits(16)
        transformtype = reader.read_bits(16)
        mapping = reader.read_bits_i32(8)
        raise Error.new("Unsupported mode window/transform type") if windowtype != 0_u32 || transformtype != 0_u32
        raise Error.new("Mode mapping index out of range: #{mapping}") if mapping >= mapping_count
        Mode.new(blockflag, mapping)
      end
    end
  end
end
