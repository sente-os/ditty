// Ten bands, each a peak or a dip of its own, after a gain: sums alone.

#pragma once

#include <cmath>
#include <cstddef>

constexpr int kBands = 10;
constexpr float kBandHertz[kBands] = {60,   170,  310,   600,   1000,
                                      3000, 6000, 12000, 14000, 16000};

class Equalizer {
 public:
  // In decibels.
  void Set(bool on, float gain, const float* bands, float rate) {
    on_ = on;
    gain_ = std::pow(10.0f, gain / 20);
    for (int i = 0; i < kBands; i++) {
      Band& b = bands_[i];
      b.used = std::fabs(bands[i]) > 0.05f && kBandHertz[i] < rate * 0.45f;
      if (!b.used) continue;
      // The peaking filter of Bristow-Johnson's cookbook, about an octave.
      double a = std::pow(10.0, bands[i] / 40), w = 2 * M_PI * kBandHertz[i] / rate;
      double alpha = std::sin(w) / (2 * 1.2), a0 = 1 + alpha / a;
      b.b0 = (1 + alpha * a) / a0;
      b.b1 = -2 * std::cos(w) / a0;
      b.b2 = (1 - alpha * a) / a0;
      b.a2 = (1 - alpha / a) / a0;
    }
  }

  // Stereo, in place. A filter's memory stays from call to call.
  void Run(float* samples, size_t frames) {
    if (!on_) return;
    for (size_t i = 0; i < frames * 2; i++) samples[i] *= gain_;
    for (Band& b : bands_) {
      if (!b.used) continue;
      for (int side = 0; side < 2; side++) {
        float z1 = b.z1[side], z2 = b.z2[side];
        for (size_t i = 0; i < frames; i++) {
          float in = samples[i * 2 + side], out = b.b0 * in + z1;
          z1 = b.b1 * in - b.b1 * out + z2;
          z2 = b.b2 * in - b.a2 * out;
          samples[i * 2 + side] = out;
        }
        // Too small to hear, and slow to count.
        b.z1[side] = std::fabs(z1) < 1e-15f ? 0 : z1;
        b.z2[side] = std::fabs(z2) < 1e-15f ? 0 : z2;
      }
    }
  }

 private:
  struct Band {
    bool used = false;
    float b0, b1, b2, a2;  // a1 is b1
    float z1[2] = {}, z2[2] = {};
  };
  bool on_ = false;
  float gain_ = 1;
  Band bands_[kBands];
};
