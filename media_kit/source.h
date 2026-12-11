// What decodes a song, or a part of one, a buffer at a time.

#pragma once

#include <Entry.h>
#include <MediaFile.h>
#include <MediaTrack.h>
#include <Message.h>
#include <string.h>
#include <strings.h>

#include <algorithm>
#include <cmath>
#include <memory>
#include <string>
#include <vector>

#define DR_FLAC_IMPLEMENTATION
#define DR_FLAC_NO_OGG
#include "dr_flac.h"

// What a song is decoded by.
class Source {
 public:
  virtual ~Source() = default;
  // The next frames, into [buffer]: false at the end.
  virtual bool Read(int64* frames) = 0;
  // The first frames that have [target] in them, and the one they start at.
  virtual bool Find(int64 target, int64* start, int64* frames) = 0;
  // Reads no more, so a thread that waits in it waits no longer.
  virtual void Abort() {}
  // What a station says plays, once each time, and the pipe to tell of it.
  virtual bool News(std::string*) { return false; }
  virtual void Tell(int) {}

  bool live = false;  // it comes as it is heard, and has no end or places
  int rate = 0, channels = 0;
  bigtime_t length = 0;
  std::vector<float> buffer;
};

struct Tags {
  std::string title, artist, album;
};

class Media : public Source {
 public:
  explicit Media(const entry_ref* ref) : file_(ref) {}
  explicit Media(BDataIO* io) : file_(io) {}

  // Empty, or why not.
  std::string Open() {
    if (file_.InitCheck() != B_OK) return "It is not a song the system can read.";
    for (int32 i = 0; i < file_.CountTracks() && track_ == nullptr; i++) {
      BMediaTrack* track = file_.TrackAt(i);
      media_format format;
      format.Clear();
      format.type = B_MEDIA_RAW_AUDIO;
      format.u.raw_audio = media_raw_audio_format::wildcard;
      format.u.raw_audio.format = media_raw_audio_format::B_AUDIO_FLOAT;
      const media_raw_audio_format& raw = format.u.raw_audio;
      if (track != nullptr && track->DecodedFormat(&format) == B_OK &&
          format.type == B_MEDIA_RAW_AUDIO &&
          raw.format == media_raw_audio_format::B_AUDIO_FLOAT && raw.channel_count > 0 &&
          raw.frame_rate > 0) {
        track_ = track;
        rate = (int)raw.frame_rate;
        channels = raw.channel_count;
        length = track->Duration();
        buffer.resize(raw.buffer_size / sizeof(float));
      } else if (track != nullptr) {
        file_.ReleaseTrack(track);
      }
    }
    return track_ == nullptr ? "There is no sound in it the system can read." : "";
  }

  void Read(Tags* tags) {
    BMessage found;
    if (file_.GetMetaData(&found) != B_OK) return;
    tags->title = found.GetString("title", "");
    tags->artist = found.GetString("artist", "");
    tags->album = found.GetString("album", "");
  }

  bool Read(int64* frames) override {
    return track_->ReadFrames(buffer.data(), frames) == B_OK && *frames > 0;
  }

  // A decoder may report a place it did not go to after a seek, Ogg's does,
  // but each buffer's own start is right: where that is late it looks
  // earlier.
  bool Find(int64 target, int64* start, int64* frames) override {
    bigtime_t wanted = target * 1000000 / rate;
    if (!begun_ && !Begin(frames)) return false;
    for (bigtime_t back = 0;; back = back == 0 ? 1000000 : back * 2) {
      bigtime_t place = std::max((bigtime_t)0, wanted - back);
      if (place == 0) {
        *start = 0;
        if (!Begin(frames)) return false;
        break;
      }
      if (track_->SeekToTime(&place, B_MEDIA_SEEK_CLOSEST_BACKWARD) != B_OK) return false;
      media_header header;
      if (track_->ReadFrames(buffer.data(), frames, &header) != B_OK || *frames <= 0) {
        if (back >= wanted) return false;
        continue;
      }
      *start = (int64)((header.start_time - origin_) / 1000000.0 * rate + 0.5);
      if (*start <= target || back >= wanted) break;
    }
    while (*start + *frames <= target) {
      *start += *frames;
      if (!Read(frames)) return false;
    }
    return true;
  }

 private:
  // Its first frames, whose time may be a little after 0.
  bool Begin(int64* frames) {
    bigtime_t place = 0;
    media_header header;
    if (track_->SeekToTime(&place, B_MEDIA_SEEK_CLOSEST_BACKWARD) != B_OK ||
        track_->ReadFrames(buffer.data(), frames, &header) != B_OK || *frames <= 0)
      return false;
    origin_ = header.start_time;
    begun_ = true;
    return true;
  }

  BMediaFile file_;
  bool begun_ = false;
  bigtime_t origin_ = 0;
  BMediaTrack* track_ = nullptr;  // the file's, and goes with it
};

// The Media Kit's FLAC decoder loses a song's last half second.
class Flac : public Source {
 public:
  explicit Flac(const char* path) : flac_(drflac_open_file(path, nullptr)) {
    if (flac_ == nullptr) return;
    rate = flac_->sampleRate;
    channels = flac_->channels;
    if (rate > 0) length = flac_->totalPCMFrameCount * 1000000 / rate;
    buffer.resize(kFrames * channels);
  }

  ~Flac() override {
    if (flac_ != nullptr) drflac_close(flac_);
  }

  bool Opened() const { return flac_ != nullptr && rate > 0 && channels > 0; }

  bool Read(int64* frames) override {
    *frames = drflac_read_pcm_frames_f32(flac_, kFrames, buffer.data());
    return *frames > 0;
  }

  bool Find(int64 target, int64* start, int64* frames) override {
    *start = target;
    return drflac_seek_to_pcm_frame(flac_, target) && Read(frames);
  }

 private:
  static constexpr int64 kFrames = 4096;
  drflac* flac_;
};

// A part of another, from [first] up to [last], or its end when that is below 0.
class Cut : public Source {
 public:
  Cut(std::unique_ptr<Source> whole, int64 first, int64 last)
      : whole_(std::move(whole)), first_(first), last_(last), at_(first) {
    rate = whole_->rate;
    channels = whole_->channels;
    length = last >= 0 ? (last - first) * 1000000 / rate
                       : std::max((bigtime_t)0, whole_->length - first * 1000000 / rate);
    buffer.resize(whole_->buffer.size());
  }

  bool Read(int64* frames) override {
    return (last_ < 0 || at_ < last_) && whole_->Read(frames) && Keep(frames);
  }

  bool Find(int64 target, int64* start, int64* frames) override {
    if (!whole_->Find(target + first_, start, frames)) return false;
    at_ = *start;
    *start -= first_;
    return Keep(frames);
  }

 private:
  bool Keep(int64* frames) {
    if (last_ >= 0) *frames = std::min(*frames, last_ - at_);
    if (*frames <= 0) return false;
    at_ += *frames;
    buffer.swap(whole_->buffer);
    return true;
  }

  std::unique_ptr<Source> whole_;
  const int64 first_, last_;
  int64 at_;  // the frame the next buffer starts at
};

// Another at another rate: each of its frames is a sum of the other's around it,
// weighed by a windowed sinc, so what a rate is too low for is left out.
class Resampled : public Source {
 public:
  Resampled(std::unique_ptr<Source> whole, int to) : whole_(std::move(whole)), from_(whole_->rate) {
    rate = to;
    channels = whole_->channels;
    length = whole_->length;
    buffer.resize(kFrames * channels);
    double fit = std::min(1.0, (double)to / from_);
    reach_ = (int64)std::ceil(kReach / fit);
    weights_.resize((kPhases + 1) * 2 * reach_);
    for (int64 phase = 0; phase <= kPhases; phase++) {
      float* row = &weights_[phase * 2 * reach_];
      double sum = 0;
      for (int64 i = 0; i < 2 * reach_; i++) {
        double x = i - (reach_ - 1) - (double)phase / kPhases, along = x / reach_;
        double angle = M_PI * x * fit * kCutoff;
        double sinc = std::fabs(angle) < 1e-9 ? 1 : std::sin(angle) / angle;
        double window = std::fabs(along) >= 1 ? 0
                                              : 0.42 + 0.5 * std::cos(M_PI * along) +
                                                    0.08 * std::cos(2 * M_PI * along);
        row[i] = sinc * window;
        sum += row[i];
      }
      for (int64 i = 0; i < 2 * reach_; i++) row[i] /= sum;
    }
  }

  bool Read(int64* frames) override {
    int64 made = 0;
    for (; made < kFrames; made++, at_++) {
      int64 middle = at_ * from_ / rate, rest = at_ * from_ % rate;
      while (!ended_ && start_ + Held() <= middle + reach_) Take();
      if (middle >= start_ + Held()) break;
      double phase = (double)rest * kPhases / rate;
      int64 low = (int64)phase;
      float share = phase - low;
      const float* one = &weights_[low * 2 * reach_];
      const float* other = one + 2 * reach_;
      for (int c = 0; c < channels; c++) {
        float sum = 0;
        for (int64 i = 0; i < 2 * reach_; i++) {
          int64 place = middle - (reach_ - 1) + i - start_;
          if (place >= 0 && place < Held())
            sum += held_[place * channels + c] * (one[i] + share * (other[i] - one[i]));
        }
        buffer[made * channels + c] = sum;
      }
    }
    *frames = made;
    return made > 0;
  }

  bool Find(int64 target, int64* start, int64* frames) override {
    int64 first = std::max((int64)0, target * from_ / rate - reach_), got;
    if (!whole_->Find(first, &start_, &got)) return false;
    held_.assign(whole_->buffer.begin(), whole_->buffer.begin() + got * channels);
    ended_ = false;
    at_ = *start = target;
    return Read(frames);
  }

 private:
  static constexpr int64 kFrames = 2048;
  static constexpr int64 kPhases = 256;
  static constexpr int kReach = 24;        // frames to each side
  static constexpr double kCutoff = 0.95;  // of the lower rate's half

  int64 Held() const { return held_.size() / channels; }

  // Its next frames, in place of those no frame to come needs.
  void Take() {
    int64 done = at_ * from_ / rate - reach_ - start_;
    if (done > kFrames) {
      done = std::min(done, Held());
      held_.erase(held_.begin(), held_.begin() + done * channels);
      start_ += done;
    }
    int64 got;
    if (whole_->Read(&got))
      held_.insert(held_.end(), whole_->buffer.begin(), whole_->buffer.begin() + got * channels);
    else
      ended_ = true;
  }

  std::unique_ptr<Source> whole_;
  const int64 from_;
  int64 reach_;
  std::vector<float> weights_;  // of each phase between two frames
  std::vector<float> held_;     // the other's frames, from [start_] on
  int64 start_ = 0, at_ = 0;
  bool ended_ = false;
};

// What of a file's sound is wanted: the samples that are the song's own, as
// gapless.ml says, and of those what is between two places, in a CD's frames of
// a 75th of a second. Below 0 is to the end.
struct Wanted {
  int64 skip, count, from, until;
};

// Null, with why, where it cannot be.
std::unique_ptr<Source> open_whole(const char* path, Tags* tags, std::string* why) {
  entry_ref ref;
  status_t status = get_ref_for_path(path, &ref);
  if (status != B_OK) {
    *why = strerror(status);
    return nullptr;
  }
  auto media = std::make_unique<Media>(&ref);
  *why = media->Open();
  if (why->empty()) media->Read(tags);
  const char* ending = strrchr(path, '.');
  if (ending != nullptr && strcasecmp(ending, ".flac") == 0) {
    auto flac = std::make_unique<Flac>(path);
    if (flac->Opened()) {
      why->clear();
      return flac;
    }
  }
  if (!why->empty()) return nullptr;
  return media;
}

std::unique_ptr<Source> open_source(const char* path, const Wanted& wanted, Tags* tags,
                                    std::string* why) {
  auto whole = open_whole(path, tags, why);
  if (whole == nullptr) return nullptr;
  auto place = [&](int64 frame) { return wanted.skip + frame * whole->rate / 75; };
  int64 first = place(wanted.from);
  int64 last = wanted.count >= 0 ? wanted.skip + wanted.count : -1;
  if (wanted.until >= 0) last = last < 0 ? place(wanted.until) : std::min(last, place(wanted.until));
  if (first == 0 && last < 0) return whole;
  if (last >= 0 && last <= first) {
    *why = "It is past the end of its file.";
    return nullptr;
  }
  return std::make_unique<Cut>(std::move(whole), first, last);
}
