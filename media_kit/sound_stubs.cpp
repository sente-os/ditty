// A song decoded on a thread of its own into a buffer that the sound
// player's callback empties. The buffer's lock is held for a copy at most,
// never for the disk or a decoder, so the callback never waits for either. The
// song that follows goes into the same buffer, right after the one before.

#include <SoundPlayer.h>
#include <string.h>
#include <unistd.h>

#include <algorithm>
#include <condition_variable>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

#include "equalizer.h"
#include "source.h"
#include "station.h"

extern "C" {
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>
}

namespace {

struct Song {
  Tags tags;
  bigtime_t length = 0;
  int rate = 0, channels = 0;

  void Set(const Source& source) {
    length = source.length;
    rate = source.rate;
    channels = source.channels;
  }
};

class Sound {
 public:
  explicit Sound(int ended_fd) : ended_fd_(ended_fd), decoder_([this] { Decode(); }) {}

  ~Sound() {
    {
      std::lock_guard<std::mutex> guard(lock_);
      quit_ = true;
      Abort();
    }
    changed_.notify_all();
    decoder_.join();
    if (player_ != nullptr) player_->Stop();
    player_.reset();
  }

  // Empty, or why not.
  std::string Open(const char* path, const Wanted& wanted, Song* described) {
    Close();
    std::string why;
    auto song = open_source(path, wanted, &described->tags, &why);
    if (song == nullptr) return why;
    described->Set(*song);
    return Begin(std::move(song));
  }

  // In place of what was open, and paused. Empty, or why not.
  std::string Begin(std::unique_ptr<Source> song) {
    Close();
    status_t status = Listen(song->rate);
    if (status != B_OK) return std::string("The sound could not start: ") + strerror(status);
    std::lock_guard<std::mutex> guard(lock_);
    rate_ = song->rate;
    Tune();
    waiting_ = song->live;
    ring_.assign(rate_ * 2 * (song->live ? kAhead : 1), 0);  // in seconds
    song_ = std::move(song);
    song_->Tell(ended_fd_);
    Restart(0);
    return {};
  }

  // The song goes once the decoder is out of it.
  void Close() {
    std::unique_ptr<Source> old, before, next;
    std::unique_lock<std::mutex> held(lock_);
    Abort();
    playing_ = waiting_ = false;
    generation_++;
    count_ = 0;
    ended_ = crossing_ = false;
    followed_ = expected_ = 0;
    old = std::move(song_);
    before = std::move(before_);
    next = std::move(next_);
    changed_.wait(held, [this] { return !reading_; });
    held.unlock();
  }

  // What follows is not decided until [Follow], whose number is this.
  void Expect(int number) {
    std::unique_ptr<Source> old, heard;
    std::unique_lock<std::mutex> held(lock_);
    if (crossing_) {
      // Some of it is in the buffer.
      old = std::move(song_);
      song_ = std::move(before_);
      count_ = ahead_;
      crossing_ = false;
      decoded_ = true;
      moved_ = false;
      generation_++;
    } else {
      old = std::move(next_);
      heard = std::move(before_);
    }
    expected_ = number;
    // A station may be read for long, and nothing that goes is in its place.
    if (old != nullptr || heard != nullptr) changed_.wait(held, [this] { return !reading_; });
  }

  // Empty, or why not. One at another rate is turned to this one's.
  std::string Follow(int number, const char* path, const Wanted& wanted, Song* described) {
    std::string why;
    auto song = open_source(path, wanted, &described->tags, &why);
    if (song == nullptr) return why;
    described->Set(*song);
    int rate;
    {
      std::lock_guard<std::mutex> guard(lock_);
      rate = rate_;
    }
    if (rate > 0 && song->rate != rate) song = std::make_unique<Resampled>(std::move(song), rate);
    std::lock_guard<std::mutex> guard(lock_);
    if (number != expected_ || song_ == nullptr || rate != rate_) return {};
    next_ = std::move(song);
    if (decoded_ && !ended_) Cross();
    changed_.notify_all();
    return {};
  }

  // Once each: the number of a song that followed, -1 for the end, -2 for what
  // a station says plays, then in [said], or 0.
  int Happened(std::string* said) {
    std::lock_guard<std::mutex> guard(lock_);
    if (int number = followed_) {
      followed_ = 0;
      return number;
    }
    bool end = ended_ && !told_;
    told_ = ended_;
    if (end) return -1;
    return song_ != nullptr && song_->News(said) ? -2 : 0;
  }

  void Play(bool playing) {
    std::lock_guard<std::mutex> guard(lock_);
    playing_ = playing && song_ != nullptr && !ended_;
  }

  void Seek(bigtime_t place) {
    {
      std::lock_guard<std::mutex> guard(lock_);
      if (song_ == nullptr) return;
      if (crossing_) {
        next_ = std::move(song_);
        song_ = std::move(before_);
        crossing_ = false;
      }
      Restart(place * rate_ / 1000000);
    }
    changed_.notify_all();
  }

  bigtime_t Position() {
    std::lock_guard<std::mutex> guard(lock_);
    return rate_ == 0 ? 0 : heard_ * 1000000 / rate_;
  }

  void SetLevels(float left, float right) {
    std::lock_guard<std::mutex> guard(lock_);
    left_ = left;
    right_ = right;
  }

  // The samples up to the one heard now, which is as far into the last
  // buffer as the time since it was asked for.
  void Heard(std::vector<float>* left, std::vector<float>* right) {
    std::lock_guard<std::mutex> guard(lock_);
    int64 passed = (system_time() - filled_) * rate_ / 1000000;
    int64 now = wrote_ - given_ + std::clamp(passed, (int64)0, given_);
    int64 oldest = std::max((int64)0, wrote_ - kHistory);
    int64 count = left->size();
    for (int64 i = 0; i < count; i++) {
      int64 at = now - count + i;
      if (at < oldest) continue;
      (*left)[i] = history_[at % kHistory * 2];
      (*right)[i] = history_[at % kHistory * 2 + 1];
    }
  }

  void Equalize(bool on, float gain, const std::vector<float>& bands) {
    std::lock_guard<std::mutex> guard(lock_);
    on_ = on;
    gain_ = gain;
    std::copy(bands.begin(), bands.end(), bands_);
    Tune();
  }

 private:
  // Held.
  void Tune() {
    if (rate_ > 0) equalizer_.Set(on_, gain_, bands_, rate_);
  }

  // Held: the decoder goes on to the next song.
  void Cross() {
    before_ = std::move(song_);
    song_ = std::move(next_);
    crossing_ = moved_ = true;
    decoded_ = false;
    ahead_ = count_;
    target_ = 0;
  }

  // Held: the song from [frame], its buffer empty.
  void Restart(int64 frame) {
    generation_++;
    target_ = heard_ = frame;
    first_ = count_ = 0;
    moved_ = true;
    decoded_ = ended_ = told_ = false;
    changed_.notify_all();
  }

  // Held.
  void Abort() {
    for (auto* source : {&song_, &before_, &next_})
      if (*source != nullptr) (*source)->Abort();
  }

  // A player at this rate, kept from song to song.
  status_t Listen(int rate) {
    if (player_ != nullptr && player_rate_ == rate) return B_OK;
    if (player_ != nullptr) player_->Stop();
    player_.reset();
    media_raw_audio_format format = media_raw_audio_format::wildcard;
    format.frame_rate = rate;
    format.channel_count = 2;
    format.format = media_raw_audio_format::B_AUDIO_FLOAT;
    format.byte_order = B_MEDIA_HOST_ENDIAN;
    format.buffer_size = 2048 * 2 * sizeof(float);
    std::unique_ptr<BSoundPlayer> player(
        new BSoundPlayer(&format, "Ditty", &Sound::Filled, nullptr, this));
    status_t status = player->InitCheck();
    if (status == B_OK) status = player->Start();
    if (status != B_OK) return status;
    player->SetHasData(true);
    player_ = std::move(player);
    player_rate_ = rate;
    return B_OK;
  }

  static void Filled(void* cookie, void* buffer, size_t size, const media_raw_audio_format&) {
    static_cast<Sound*>(cookie)->Fill(static_cast<float*>(buffer), size / sizeof(float) / 2);
  }

  void Fill(float* out, size_t frames) {
    bool finished = false;
    size_t given = 0;
    {
      std::lock_guard<std::mutex> guard(lock_);
      size_t room = ring_.size() / 2;
      // A station is not begun, nor gone on with once nothing came, until it
      // is a little ahead.
      if (count_ >= (size_t)rate_ * kLead || decoded_) waiting_ = false;
      if (playing_ && !waiting_) given = std::min(frames, count_);
      if (playing_ && given < frames && !decoded_ && song_ != nullptr && song_->live) waiting_ = true;
      for (size_t i = 0; i < given; i++) {
        size_t at = (first_ + i) % room * 2;
        out[i * 2] = ring_[at];
        out[i * 2 + 1] = ring_[at + 1];
      }
      equalizer_.Run(out, given);
      for (size_t i = 0; i < given; i++) {
        size_t at = (wrote_ + i) % kHistory * 2;
        history_[at] = out[i * 2];
        history_[at + 1] = out[i * 2 + 1];
      }
      for (size_t i = 0; i < given; i++) {
        out[i * 2] *= left_;
        out[i * 2 + 1] *= right_;
      }
      wrote_ += given;
      given_ = given;
      filled_ = system_time();
      if (given > 0) first_ = (first_ + given) % room;
      count_ -= given;
      heard_ += given;
      if (playing_ && crossing_) {
        if (given >= ahead_) {
          heard_ = given - ahead_;
          crossing_ = false;
          followed_ = expected_;
          finished = true;
        } else {
          ahead_ -= given;
        }
      }
      if (playing_ && count_ == 0 && decoded_ && next_ == nullptr) {
        playing_ = false;
        ended_ = finished = true;
      }
    }
    std::fill(out + given * 2, out + frames * 2, 0.0f);
    if (given > 0) changed_.notify_all();
    char byte = 0;
    if (finished && write(ended_fd_, &byte, 1) < 0) {
      // A full pipe already wakes whoever waits.
    }
  }

  // The decoder's thread. What comes before the place sought is dropped.
  void Decode() {
    std::unique_lock<std::mutex> held(lock_);
    for (;;) {
      changed_.wait(held, [this] {
        return quit_ || (song_ != nullptr && !decoded_ &&
                         ((moved_ && !crossing_) || count_ + song_->buffer.size() / song_->channels <=
                                        ring_.size() / 2));
      });
      if (quit_) return;
      Source* song = song_.get();
      int64 generation = generation_, target = target_;
      bool moved = moved_;
      moved_ = false;
      reading_ = true;
      held.unlock();

      int64 frames = 0, start = reached_;
      bool more;
      if (moved)
        more = song->Find(target, &start, &frames);
      else
        more = song->Read(&frames);
      reached_ = start + frames;

      held.lock();
      reading_ = false;
      changed_.notify_all();
      if (generation != generation_) continue;
      if (!more) {
        if (next_ != nullptr && !crossing_)
          Cross();
        else
          decoded_ = true;
        continue;
      }
      const float* samples = song->buffer.data();
      size_t channels = song->channels, room = ring_.size() / 2;
      for (int64 i = std::max((int64)0, target - start); i < frames && count_ < room; i++) {
        size_t at = (first_ + count_) % room * 2;
        ring_[at] = samples[i * channels];
        ring_[at + 1] = samples[i * channels + (channels > 1 ? 1 : 0)];
        count_++;
      }
    }
  }

  static constexpr int kAhead = 5, kLead = 2;  // in seconds

  std::mutex lock_;
  std::condition_variable changed_;
  const int ended_fd_;
  // Under the lock.
  std::unique_ptr<Source> song_;  // what is decoded
  std::unique_ptr<Source> next_;
  // While [crossing_] the buffer holds the end of one song, [ahead_] frames,
  // which [before_] decoded, and the start of the next.
  std::unique_ptr<Source> before_;
  bool crossing_ = false, told_ = false;
  size_t ahead_ = 0;
  int expected_ = 0, followed_ = 0;
  std::vector<float> ring_;  // stereo
  size_t first_ = 0, count_ = 0;  // in frames
  int rate_ = 0;
  int64 heard_ = 0, target_ = 0, generation_ = 0;
  float left_ = 1, right_ = 1;
  Equalizer equalizer_;
  // What was played last, how much of it in the last buffer, and when that
  // was.
  static const int64 kHistory = 16384;
  std::vector<float> history_ = std::vector<float>(kHistory * 2, 0);
  int64 wrote_ = 0, given_ = 0;
  bigtime_t filled_ = 0;
  bool on_ = false;
  float gain_ = 0, bands_[kBands] = {};
  bool playing_ = false, moved_ = false, reading_ = false, decoded_ = false, ended_ = false;
  bool waiting_ = false;  // for more of a station
  bool quit_ = false;
  // The decoder's alone: the frame its next buffer starts at.
  int64 reached_ = 0;
  // OCaml's thread's alone.
  std::unique_ptr<BSoundPlayer> player_;
  int player_rate_ = 0;
  std::thread decoder_;  // last, as it starts with the rest made
};

Sound* sound_of(value handle) { return reinterpret_cast<Sound*>(Nativeint_val(handle)); }

}  // namespace

extern "C" {

value media_kit_create(value fd) {
  CAMLparam1(fd);
  CAMLreturn(caml_copy_nativeint(reinterpret_cast<intnat>(new Sound(Int_val(fd)))));
}

value media_kit_close(value handle) {
  CAMLparam1(handle);
  Sound* sound = sound_of(handle);
  caml_release_runtime_system();
  delete sound;
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

// A song as sound.ml reads it, or why there is none.
static value described(const std::string& why, const Song& song) {
  CAMLparam0();
  CAMLlocal3(result, fields, text);
  if (!why.empty()) {
    text = caml_copy_string(why.c_str());
    result = caml_alloc_small(1, 1);
    Field(result, 0) = text;
    CAMLreturn(result);
  }
  fields = caml_alloc(6, 0);
  Store_field(fields, 0, caml_copy_string(song.tags.title.c_str()));
  Store_field(fields, 1, caml_copy_string(song.tags.artist.c_str()));
  Store_field(fields, 2, caml_copy_string(song.tags.album.c_str()));
  Store_field(fields, 3, Val_long(song.length));
  Store_field(fields, 4, Val_int(song.rate));
  Store_field(fields, 5, Val_int(song.channels));
  result = caml_alloc_small(1, 0);
  Field(result, 0) = fields;
  CAMLreturn(result);
}

static Wanted wanted_of(value wanted) {
  return {Long_val(Field(wanted, 0)), Long_val(Field(wanted, 1)), Long_val(Field(wanted, 2)),
          Long_val(Field(wanted, 3))};
}

value media_kit_open(value handle, value path, value wanted) {
  CAMLparam3(handle, path, wanted);
  Sound* sound = sound_of(handle);
  std::string file = String_val(path);
  Wanted part = wanted_of(wanted);
  Song song;
  caml_release_runtime_system();
  std::string why = sound->Open(file.c_str(), part, &song);
  caml_acquire_runtime_system();
  CAMLreturn(described(why, song));
}

value media_kit_expect(value handle, value number) {
  Sound* sound = sound_of(handle);
  int expected = Int_val(number);
  caml_release_runtime_system();
  sound->Expect(expected);
  caml_acquire_runtime_system();
  return Val_unit;
}

value media_kit_follow(value handle, value number, value path, value wanted) {
  CAMLparam4(handle, number, path, wanted);
  Sound* sound = sound_of(handle);
  int expected = Int_val(number);
  std::string file = String_val(path);
  Wanted part = wanted_of(wanted);
  Song song;
  caml_release_runtime_system();
  std::string why = sound->Follow(expected, file.c_str(), part, &song);
  caml_acquire_runtime_system();
  CAMLreturn(described(why, song));
}

value media_kit_read(value path, value wanted) {
  CAMLparam2(path, wanted);
  std::string file = String_val(path), why;
  Wanted part = wanted_of(wanted);
  Song song;
  caml_release_runtime_system();
  if (auto source = open_source(file.c_str(), part, &song.tags, &why)) song.Set(*source);
  caml_acquire_runtime_system();
  CAMLreturn(described(why, song));
}

value media_kit_equalize(value handle, value on, value gain, value list) {
  std::vector<float> bands;
  for (value l = list; l != Val_emptylist && bands.size() < kBands; l = Field(l, 1))
    bands.push_back(Double_val(Field(l, 0)));
  sound_of(handle)->Equalize(Bool_val(on), Double_val(gain), bands);
  return Val_unit;
}

value media_kit_play(value handle) {
  sound_of(handle)->Play(true);
  return Val_unit;
}

value media_kit_pause(value handle) {
  sound_of(handle)->Play(false);
  return Val_unit;
}

value media_kit_seek(value handle, value place) {
  sound_of(handle)->Seek(Long_val(place));
  return Val_unit;
}

value media_kit_position(value handle) { return Val_long(sound_of(handle)->Position()); }

value media_kit_levels(value handle, value left, value right) {
  sound_of(handle)->SetLevels(Double_val(left), Double_val(right));
  return Val_unit;
}

value media_kit_heard(value handle, value count) {
  CAMLparam1(handle);
  CAMLlocal3(left, right, pair);
  size_t n = Long_val(count);
  std::vector<float> one(n, 0), other(n, 0);
  sound_of(handle)->Heard(&one, &other);
  left = caml_alloc_float_array(n);
  right = caml_alloc_float_array(n);
  for (size_t i = 0; i < n; i++) {
    Store_double_flat_field(left, i, one[i]);
    Store_double_flat_field(right, i, other[i]);
  }
  pair = caml_alloc_small(2, 0);
  Field(pair, 0) = left;
  Field(pair, 1) = right;
  CAMLreturn(pair);
}

// What happened, and what a station says plays.
value media_kit_happened(value handle) {
  CAMLparam1(handle);
  CAMLlocal2(pair, text);
  std::string said;
  int happened = sound_of(handle)->Happened(&said);
  text = caml_alloc_initialized_string(said.size(), said.data());
  pair = caml_alloc_small(2, 0);
  Field(pair, 0) = Val_int(happened);
  Field(pair, 1) = text;
  CAMLreturn(pair);
}

value media_kit_leave(value handle) {
  Sound* sound = sound_of(handle);
  caml_release_runtime_system();
  sound->Close();
  caml_acquire_runtime_system();
  return Val_unit;
}

static Station* station_of(value station) {
  return reinterpret_cast<Station*>(Nativeint_val(station));
}

static std::shared_ptr<Stream>& stream_of(value stream) {
  return *reinterpret_cast<std::shared_ptr<Stream>*>(Nativeint_val(stream));
}

static std::string text_of(value text) {
  return std::string(String_val(text), caml_string_length(text));
}

value media_kit_stream(value) {
  auto* stream = new std::shared_ptr<Stream>(new Stream);
  return caml_copy_nativeint(reinterpret_cast<intnat>(stream));
}

// Waits, on a system thread, while there is enough.
value media_kit_stream_append(value stream, value data) {
  CAMLparam2(stream, data);
  std::shared_ptr<Stream> into = stream_of(stream);
  std::string more = text_of(data);
  caml_release_runtime_system();
  bool wanted = into->Append(more.data(), more.size());
  caml_acquire_runtime_system();
  CAMLreturn(Val_bool(wanted));
}

value media_kit_stream_say(value stream, value text) {
  stream_of(stream)->Say(text_of(text));
  return Val_unit;
}

value media_kit_stream_finish(value stream, value why) {
  stream_of(stream)->Finish(text_of(why));
  return Val_unit;
}

value media_kit_stream_stop(value stream) {
  stream_of(stream)->Stop();
  return Val_unit;
}

value media_kit_stream_drop(value stream) {
  delete &stream_of(stream);
  return Val_unit;
}

value media_kit_station(value stream) {
  CAMLparam1(stream);
  CAMLreturn(caml_copy_nativeint(reinterpret_cast<intnat>(new Station(stream_of(stream)))));
}

// Waits, on a system thread: empty, or why it cannot be heard.
value media_kit_station_connect(value station) {
  CAMLparam1(station);
  Station* connecting = station_of(station);
  caml_release_runtime_system();
  std::string why = connecting->Connect();
  caml_acquire_runtime_system();
  CAMLreturn(caml_copy_string(why.c_str()));
}

value media_kit_station_stop(value station) {
  station_of(station)->Abort();
  return Val_unit;
}

value media_kit_station_drop(value station) {
  delete station_of(station);
  return Val_unit;
}

// The station is the sound's from then on. Why not, a rate and how many
// channels.
value media_kit_tune(value handle, value station) {
  CAMLparam2(handle, station);
  CAMLlocal1(fields);
  Sound* sound = sound_of(handle);
  std::unique_ptr<Station> tuned(station_of(station));
  int rate = tuned->rate, channels = tuned->channels;
  caml_release_runtime_system();
  std::string why = sound->Begin(std::move(tuned));
  caml_acquire_runtime_system();
  fields = caml_alloc(3, 0);
  Store_field(fields, 0, caml_copy_string(why.c_str()));
  Store_field(fields, 1, Val_int(rate));
  Store_field(fields, 2, Val_int(channels));
  CAMLreturn(fields);
}

}  // extern "C"
