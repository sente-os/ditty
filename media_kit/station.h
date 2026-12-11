// A radio station: sound that comes over HTTP without an end.

#pragma once

#include <curl/curl.h>
#include <MediaIO.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <unistd.h>

#include <algorithm>
#include <chrono>
#include <condition_variable>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

#include "source.h"

// What comes of a station, on a thread of its own that connects again when it
// is cut off. The thread shares it and may outlive whoever made it, as curl
// may look for a server for seconds after it is told to stop.
class Stream {
 public:
  explicit Stream(std::string url) : url_(std::move(url)) {}

  static std::shared_ptr<Stream> Start(const std::string& url) {
    auto stream = std::make_shared<Stream>(url);
    std::thread([stream] { stream->Run(); }).detach();
    return stream;
  }

  void Stop() {
    std::lock_guard<std::mutex> guard(lock_);
    stopped_ = true;
    changed_.notify_all();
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

  std::string Name() {
    std::lock_guard<std::mutex> guard(lock_);
    return name_;
  }

  int Kbps() {
    std::lock_guard<std::mutex> guard(lock_);
    return kbps_;
  }

  // Why it ended, or never began.
  std::string Why() {
    std::lock_guard<std::mutex> guard(lock_);
    return why_;
  }

 private:
  static constexpr int64 kBehind = 256 * 1024;
  static constexpr size_t kMost = 4 * 1024 * 1024;  // beyond it the server waits
  // Lookups fail often in a VM, six seconds each.
  static constexpr int kTries = 5, kTriesAgain = 10;

  int64 End() const { return first_ + (int64)data_.size(); }

  void Run() {
    static std::once_flag initialized;
    std::call_once(initialized, [] { curl_global_init(CURL_GLOBAL_DEFAULT); });
    CURL* curl = curl_easy_init();
    curl_slist* headers = curl_slist_append(nullptr, "Icy-MetaData: 1");
    curl_slist* answers = curl_slist_append(nullptr, "ICY 200 OK");
    char error[CURL_ERROR_SIZE];
    curl_easy_setopt(curl, CURLOPT_URL, url_.c_str());
    curl_easy_setopt(curl, CURLOPT_PROTOCOLS_STR, "http,https");
    curl_easy_setopt(curl, CURLOPT_REDIR_PROTOCOLS_STR, "http,https");
    curl_easy_setopt(curl, CURLOPT_FOLLOWLOCATION, 1L);
    curl_easy_setopt(curl, CURLOPT_FAILONERROR, 1L);
    curl_easy_setopt(curl, CURLOPT_NOSIGNAL, 1L);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "Ditty");
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_HTTP200ALIASES, answers);
    curl_easy_setopt(curl, CURLOPT_CONNECTTIMEOUT, 15L);
    curl_easy_setopt(curl, CURLOPT_LOW_SPEED_LIMIT, 1L);
    curl_easy_setopt(curl, CURLOPT_LOW_SPEED_TIME, 20L);
    curl_easy_setopt(curl, CURLOPT_ERRORBUFFER, error);
    curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, &Stream::Heads);
    curl_easy_setopt(curl, CURLOPT_HEADERDATA, this);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, &Stream::Comes);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, this);
    curl_easy_setopt(curl, CURLOPT_NOPROGRESS, 0L);
    curl_easy_setopt(curl, CURLOPT_XFERINFOFUNCTION, &Stream::Going);
    curl_easy_setopt(curl, CURLOPT_XFERINFODATA, this);
    bool ever = false;
    for (int failed = 0;;) {
      error[0] = 0;
      came_ = false;
      CURLcode result = curl_easy_perform(curl);
      curl_off_t length = -1;
      long status = 0;
      curl_easy_getinfo(curl, CURLINFO_CONTENT_LENGTH_DOWNLOAD_T, &length);
      curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &status);
      ever = ever || came_;
      failed = came_ ? 0 : failed + 1;
      std::string why = status >= 400 ? "It answered " + std::to_string(status) + "."
                        : !wrong_.empty()      ? wrong_
                        : error[0] != 0        ? std::string(error) + "."
                        : result != CURLE_OK   ? std::string(curl_easy_strerror(result)) + "."
                                               : "It sent nothing.";
      // One that says how long it is, is a file.
      bool whole = came_ && result == CURLE_OK && length > 0;
      bool refused = !ever && (status >= 400 || !wrong_.empty());
      std::unique_lock<std::mutex> held(lock_);
      if (!stopped_ && !whole && !refused && failed < (ever ? kTriesAgain : kTries)) {
        // Or it is told again of addresses it could not reach.
        curl_easy_setopt(curl, CURLOPT_DNS_CACHE_TIMEOUT, 0L);
        auto pause = std::chrono::seconds(ever ? std::min(failed + 1, 5) : 0);
        changed_.wait_for(held, pause, [this] { return stopped_; });
      }
      if (stopped_ || whole || refused || failed >= (ever ? kTriesAgain : kTries)) {
        over_ = true;
        why_ = why;
        changed_.notify_all();
        break;
      }
    }
    curl_easy_cleanup(curl);
    curl_slist_free_all(headers);
    curl_slist_free_all(answers);
  }

  static int Going(void* stream, curl_off_t, curl_off_t, curl_off_t, curl_off_t) {
    auto* self = static_cast<Stream*>(stream);
    std::lock_guard<std::mutex> guard(self->lock_);
    return self->stopped_;
  }

  static size_t Heads(char* text, size_t size, size_t count, void* stream) {
    static_cast<Stream*>(stream)->Header(std::string(text, size * count));
    return size * count;
  }

  static size_t Comes(char* data, size_t size, size_t count, void* stream) {
    return static_cast<Stream*>(stream)->Came(data, size * count) ? size * count : 0;
  }

  void Header(const std::string& line) {
    // Each answer on the way has its own.
    if (line.rfind("HTTP/", 0) == 0 || line.rfind("ICY ", 0) == 0) {
      between_ = left_ = 0;
      saying_ = 0;
      said_so_far_.clear();
      wrong_.clear();
      return;
    }
    auto is = [&](const char* name) { return strncasecmp(line.c_str(), name, strlen(name)) == 0; };
    size_t from = line.find(':');
    if (from == std::string::npos) return;
    from = line.find_first_not_of(" \t", from + 1);
    size_t to = line.find_last_not_of(" \t\r\n");
    if (from == std::string::npos || to == std::string::npos || to < from) return;
    std::string value = line.substr(from, to - from + 1);
    if (is("icy-metaint:")) {
      between_ = left_ = std::max(0, atoi(value.c_str()));
    } else if (is("icy-name:") || is("icy-br:")) {
      std::lock_guard<std::mutex> guard(lock_);
      if (is("icy-name:"))
        name_ = value;
      else
        kbps_ = std::max(0, atoi(value.c_str()));
    } else if (is("content-type:") &&
               (strncasecmp(value.c_str(), "text/", 5) == 0 ||
                strcasestr(value.c_str(), "mpegurl") != nullptr)) {
      wrong_ = "There is no station at that address.";
    }
  }

  // Sound, with what plays told between it every so many bytes: a byte of how
  // long that is, in sixteens, and the text.
  bool Came(const char* data, size_t size) {
    if (!wrong_.empty()) return false;
    while (size > 0) {
      size_t taken = 1;
      if (between_ == 0 || left_ > 0) {
        taken = between_ == 0 ? size : std::min(size, (size_t)left_);
        if (!Keep(data, taken)) return false;
        left_ -= between_ == 0 ? 0 : taken;
        if (between_ > 0 && left_ == 0) saying_ = -1;
      } else if (saying_ < 0) {
        saying_ = (unsigned char)*data * 16;
        if (saying_ == 0) left_ = between_;
      } else {
        taken = std::min(size, (size_t)saying_);
        said_so_far_.append(data, taken);
        saying_ -= taken;
        if (saying_ == 0) {
          Say(said_so_far_.substr(0, said_so_far_.find('\0')));
          said_so_far_.clear();
          left_ = between_;
        }
      }
      data += taken;
      size -= taken;
    }
    return true;
  }

  bool Keep(const char* data, size_t size) {
    std::unique_lock<std::mutex> held(lock_);
    changed_.wait(held, [this] { return stopped_ || data_.size() < kMost; });
    if (stopped_) return false;
    data_.insert(data_.end(), data, data + size);
    came_ = true;
    changed_.notify_all();
    return true;
  }

  void Say(const std::string& text) {
    std::lock_guard<std::mutex> guard(lock_);
    if (stopped_ || text.empty() || text == said_) return;
    said_ = text;
    news_ = true;
    Wake();
  }

  // Held.
  void Wake() {
    char byte = 0;
    if (told_ >= 0 && !stopped_ && write(told_, &byte, 1) < 0) {
      // A full pipe already wakes whoever waits.
    }
  }

  const std::string url_;
  std::mutex lock_;
  std::condition_variable changed_;
  // Under the lock.
  std::vector<char> data_;  // from [first_] on
  int64 first_ = 0;
  bool stopped_ = false, over_ = false, news_ = false;
  std::string said_, name_, why_;
  int kbps_ = 0, told_ = -1;
  // Its thread's alone.
  bool came_ = false;
  std::string wrong_, said_so_far_;
  int between_ = 0, left_ = 0, saying_ = 0;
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
  explicit Station(const std::string& url) : stream_(Stream::Start(url)), io_(stream_) { live = true; }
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
  std::string Name() { return stream_->Name(); }
  int Kbps() { return stream_->Kbps(); }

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
