// A radio station: sound that comes over HTTP without an end.

#pragma once

#include <MediaIO.h>
#include <string.h>
#include <unistd.h>

#include <algorithm>
#include <condition_variable>
#include <memory>
#include <mutex>
#include <string>
#include <vector>

#include "source.h"

// What has come of a station: put in by whoever fetches it, and read by the
// thread that decodes it.
class Stream {
 public:
  // Waits while there is enough. False once no more is wanted.
  bool Append(const char* data, size_t size) {
    std::unique_lock<std::mutex> held(lock_);
    changed_.wait(held, [this] { return stopped_ || data_.size() < kMost; });
    if (stopped_) return false;
    data_.insert(data_.end(), data, data + size);
    changed_.notify_all();
    return true;
  }

  // There is no more, and why.
  void Finish(const std::string& why) {
    std::lock_guard<std::mutex> guard(lock_);
    over_ = true;
    why_ = why;
    changed_.notify_all();
  }

  // Nobody waits any longer.
  void Stop() {
    std::lock_guard<std::mutex> guard(lock_);
    stopped_ = true;
    changed_.notify_all();
  }

  // What plays, as its server wrote it.
  void Say(const std::string& text) {
    std::lock_guard<std::mutex> guard(lock_);
    if (stopped_ || text.empty() || text == said_) return;
    said_ = text;
    news_ = true;
    Wake();
  }

  // Writes a byte to [fd] when the station says what plays, until it stops.
  void Tell(int fd) {
    std::lock_guard<std::mutex> guard(lock_);
    told_ = fd;
    if (news_) Wake();
  }

  // As much as there is of so many bytes from [place] on, and waits for one.
  ssize_t ReadAt(int64 place, void* buffer, size_t size) {
    std::unique_lock<std::mutex> held(lock_);
    changed_.wait(held, [&] { return stopped_ || over_ || place < End(); });
    if (stopped_ || place >= End()) return 0;
    if (place < first_) return B_BAD_VALUE;
    size = std::min(size, (size_t)(End() - place));
    memcpy(buffer, &data_[place - first_], size);
    // A decoder looks back a little, as it finds out what it is given.
    int64 done = place - kBehind - first_;
    if (done > kBehind) {
      data_.erase(data_.begin(), data_.begin() + done);
      first_ += done;
      changed_.notify_all();
    }
    return size;
  }

  // What it says plays, as its server wrote it: once each time.
  bool News(std::string* said) {
    std::lock_guard<std::mutex> guard(lock_);
    if (!news_) return false;
    news_ = false;
    *said = said_;
    return true;
  }

  // Why it ended, or never began.
  std::string Why() {
    std::lock_guard<std::mutex> guard(lock_);
    return why_;
  }

 private:
  static constexpr int64 kBehind = 256 * 1024;
  static constexpr size_t kMost = 4 * 1024 * 1024;  // beyond it the server waits

  int64 End() const { return first_ + (int64)data_.size(); }

  // Held.
  void Wake() {
    char byte = 0;
    if (told_ >= 0 && !stopped_ && write(told_, &byte, 1) < 0) {
      // A full pipe already wakes whoever waits.
    }
  }

  std::mutex lock_;
  std::condition_variable changed_;
  // Under the lock.
  std::vector<char> data_;  // from [first_] on
  int64 first_ = 0;
  bool stopped_ = false, over_ = false, news_ = false;
  std::string said_, why_;
  int told_ = -1;
};

// A stream as the Media Kit reads one.
class Stream_io : public BMediaIO {
 public:
  explicit Stream_io(std::shared_ptr<Stream> stream) : stream_(std::move(stream)) {}

  void GetFlags(int32* flags) const override {
    *flags = B_MEDIA_STREAMING | B_MEDIA_SEEK_BACKWARD;
  }
  ssize_t ReadAt(off_t place, void* buffer, size_t size) override {
    return stream_->ReadAt(place, buffer, size);
  }
  ssize_t Read(void* buffer, size_t size) override {
    ssize_t read = ReadAt(place_, buffer, size);
    if (read > 0) place_ += read;
    return read;
  }
  ssize_t WriteAt(off_t, const void*, size_t) override { return B_NOT_ALLOWED; }
  off_t Seek(off_t place, uint32 from) override {
    if (from == SEEK_END) return B_NOT_SUPPORTED;
    return place_ = from == SEEK_SET ? place : place_ + place;
  }
  off_t Position() const override { return place_; }
  status_t SetSize(off_t) override { return B_NOT_SUPPORTED; }
  status_t GetSize(off_t*) const override { return B_NOT_SUPPORTED; }

 private:
  std::shared_ptr<Stream> stream_;
  off_t place_ = 0;
};

class Station : public Source {
 public:
  explicit Station(std::shared_ptr<Stream> stream) : stream_(std::move(stream)), io_(stream_) { live = true; }
  ~Station() override { stream_->Stop(); }

  // Waits until it can be heard. Empty, or why not.
  std::string Connect() {
    char first;
    if (stream_->ReadAt(0, &first, 1) <= 0) return stream_->Why();
    media_ = std::make_unique<Media>(&io_);
    std::string why = media_->Open();
    rate = media_->rate;
    channels = media_->channels;
    buffer.resize(media_->buffer.size());
    return why.empty() ? why : "It sends sound the system cannot read.";
  }

  void Abort() override { stream_->Stop(); }
  void Tell(int fd) override { stream_->Tell(fd); }
  bool News(std::string* said) override { return stream_->News(said); }

  bool Read(int64* frames) override {
    if (!media_->Read(frames)) return false;
    buffer.swap(media_->buffer);
    return true;
  }

  // It is heard from now on.
  bool Find(int64 target, int64* start, int64* frames) override {
    *start = target;
    return Read(frames);
  }

 private:
  std::shared_ptr<Stream> stream_;
  Stream_io io_;
  std::unique_ptr<Media> media_;  // which reads the one above
};
