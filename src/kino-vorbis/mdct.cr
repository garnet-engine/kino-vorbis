module Kino::Vorbis
  class MDCT
    getter blocksize : Int32

    @half : Int32
    @quarter : Int32
    @twiddle_cos : Array(Float64)
    @twiddle_sin : Array(Float64)
    @fft_cos : Array(Float64)
    @fft_sin : Array(Float64)
    @bit_rev : Array(Int32)
    @fft_re : Array(Float64)
    @fft_im : Array(Float64)
    @half_buf : Array(Float64)

    def initialize(@blocksize : Int32)
      raise Error.new("Invalid MDCT blocksize: #{@blocksize}") if @blocksize < 64 || (@blocksize & (@blocksize - 1)) != 0

      @half = @blocksize >> 1
      @quarter = @blocksize >> 2

      @twiddle_cos = Array(Float64).new(@quarter) do |i|
        Math.cos(2.0 * Math::PI * (i.to_f64 + 0.125) / @blocksize.to_f64)
      end
      @twiddle_sin = Array(Float64).new(@quarter) do |i|
        Math.sin(2.0 * Math::PI * (i.to_f64 + 0.125) / @blocksize.to_f64)
      end

      @fft_cos = Array(Float64).new(@quarter >> 1) do |i|
        Math.cos(2.0 * Math::PI * i.to_f64 / @quarter.to_f64)
      end
      @fft_sin = Array(Float64).new(@quarter >> 1) do |i|
        Math.sin(2.0 * Math::PI * i.to_f64 / @quarter.to_f64)
      end

      log_q = BitMath.ilog(@quarter - 1)
      @bit_rev = Array(Int32).new(@quarter) do |i|
        BitMath.bit_reverse(i.to_u32, log_q).to_i32
      end

      @fft_re = Array(Float64).new(@quarter, 0.0)
      @fft_im = Array(Float64).new(@quarter, 0.0)
      @half_buf = Array(Float64).new(@half, 0.0)
    end

    # Vorbis I IMDCT:
    #   output[n] = 0.5 * sum_{k=0}^{N/2-1} spectrum[k] * cos(2*pi/N * (n + 0.5 + N/4) * (k + 0.5))
    # Wait: scale factor 0.5 matches libvorbis mdct_backward (where mdct_forward uses 4/N? No:
    # let's parameterize scale cleanly — Vorbis I spec IMDCT uses scale 1.0 or 0.5; we verify against ffmpeg!).
    def inverse(spectrum : Slice(Float64), output : Slice(Float64), scale : Float64 = 1.0) : Nil
      m = @half
      q = @quarter

      q.times do |idx|
        ar = spectrum[m - 1 - 2 * idx]
        ai = spectrum[2 * idx]
        tc = @twiddle_cos[idx]
        ts = @twiddle_sin[idx]
        rev = @bit_rev[idx]
        @fft_re[rev] = ar * tc - ai * ts
        @fft_im[rev] = ar * ts + ai * tc
      end

      fft_positive_exp

      q.times do |idx|
        ur = @fft_re[idx]
        ui = @fft_im[idx]
        tc = @twiddle_cos[idx]
        ts = @twiddle_sin[idx]
        vr = ur * tc - ui * ts
        vi = ur * ts + ui * tc
        @half_buf[2 * idx] = vr * scale
        @half_buf[m - 1 - 2 * idx] = -vi * scale
      end

      q.times do |idx|
        h0 = @half_buf[idx]
        h1 = @half_buf[q + idx]
        output[q - 1 - idx] = -h0
        output[q + idx] = h0
        output[m + idx] = h1
        output[@blocksize - 1 - idx] = h1
      end
    end

    # Forward MDCT (exact inverse of Vorbis IMDCT with Vorbis windowing):
    #   spectrum[k] = (4.0 / N / imdct_scale) * sum_{n=0}^{N-1} input[n] * cos(2*pi/N * (n + 0.5 + N/4) * (k + 0.5))
    def forward(input : Slice(Float64), spectrum : Slice(Float64), imdct_scale : Float64 = 1.0) : Nil
      m = @half
      q = @quarter
      scale = (4.0 / @blocksize.to_f64) / imdct_scale

      q.times do |idx|
        @half_buf[idx] = input[q + idx] - input[q - 1 - idx]
        @half_buf[q + idx] = input[m + idx] + input[@blocksize - 1 - idx]
      end

      q.times do |idx|
        ar = @half_buf[2 * idx]
        ai = @half_buf[m - 1 - 2 * idx]
        tc = @twiddle_cos[idx]
        ts = @twiddle_sin[idx]
        rev = @bit_rev[idx]
        @fft_re[rev] = ar * tc - ai * ts
        @fft_im[rev] = ar * ts + ai * tc
      end

      fft_positive_exp

      q.times do |idx|
        ur = @fft_re[idx]
        ui = @fft_im[idx]
        tc = @twiddle_cos[idx]
        ts = @twiddle_sin[idx]
        vr = ur * tc - ui * ts
        vi = ur * ts + ui * tc
        spectrum[m - 1 - 2 * idx] = vr * scale
        spectrum[2 * idx] = -vi * scale
      end
    end

    private def fft_positive_exp : Nil
      q = @quarter
      re = @fft_re.to_unsafe
      im = @fft_im.to_unsafe
      fcos = @fft_cos.to_unsafe
      fsin = @fft_sin.to_unsafe

      len = 2
      while len <= q
        half_len = len >> 1
        step = q // len
        i = 0
        while i < q
          tw_idx = 0
          j = 0
          while j < half_len
            wr = fcos[tw_idx]
            wi = fsin[tw_idx]
            u_idx = i + j
            v_idx = u_idx + half_len
            vr = re[v_idx]
            vi = im[v_idx]
            tr = vr * wr - vi * wi
            ti = vr * wi + vi * wr
            ur = re[u_idx]
            ui = im[u_idx]
            re[u_idx] = ur + tr
            im[u_idx] = ui + ti
            re[v_idx] = ur - tr
            im[v_idx] = ui - ti
            tw_idx += step
            j += 1
          end
          i += len
        end
        len <<= 1
      end
    end
  end
end
