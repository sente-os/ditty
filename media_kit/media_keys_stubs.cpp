// The media keys. The mediakey command, which the system starts for one, asks
// every program whether it takes the key and gives it to one that does. They
// are not taken as a player of the system's media controls, which puts a
// second icon in Deskbar's tray for any program that does.
//
// Only air/OS has them, and their header: on Haiku none is ever pressed.

#if __has_include(<MediaKeys.h>)

#include <Application.h>
#include <MediaKeys.h>
#include <MessageFilter.h>
#include <unistd.h>

#include <atomic>
#include <deque>
#include <mutex>

extern "C" {
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>
}

namespace {

class Keys : public BMessageFilter {
 public:
  explicit Keys(int fd)
      : BMessageFilter(B_ANY_DELIVERY, B_ANY_SOURCE, kMsgMediaKey), fd_(fd) {}

  filter_result Filter(BMessage* message, BHandler**) override {
    int32 key = message->GetInt32("key", -1);
    bool ours = key >= B_MEDIA_KEY_PLAY_PAUSE && key <= B_MEDIA_KEY_PREVIOUS;
    if (message->GetBool("query", false)) {
      reply_media_key_query(message, ours, playing_);
      return B_SKIP_MESSAGE;
    }
    if (ours) {
      {
        std::lock_guard<std::mutex> guard(lock_);
        pressed_.push_back(key);
      }
      char byte = 0;
      if (write(fd_, &byte, 1) < 0) {
        // A full pipe already wakes whoever waits.
      }
    }
    reply_media_key_handled(message, ours);
    return B_SKIP_MESSAGE;
  }

  // -1 when there is none.
  int32 Pressed() {
    std::lock_guard<std::mutex> guard(lock_);
    if (pressed_.empty()) return -1;
    int32 key = pressed_.front();
    pressed_.pop_front();
    return key;
  }

  std::atomic<bool> playing_{false};

 private:
  const int fd_;
  std::mutex lock_;
  std::deque<int32> pressed_;
};

Keys* keys_of(value handle) { return reinterpret_cast<Keys*>(Nativeint_val(handle)); }

}  // namespace

extern "C" {

value media_kit_keys_create(value fd) {
  CAMLparam1(fd);
  Keys* keys = new Keys(Int_val(fd));
  caml_release_runtime_system();
  if (be_app != nullptr && be_app->Lock()) {
    be_app->AddFilter(keys);
    be_app->Unlock();
  }
  caml_acquire_runtime_system();
  CAMLreturn(caml_copy_nativeint(reinterpret_cast<intnat>(keys)));
}

value media_kit_keys_close(value handle) {
  CAMLparam1(handle);
  Keys* keys = keys_of(handle);
  caml_release_runtime_system();
  // A program already gone took its filters with it.
  if (be_app != nullptr && be_app->Lock()) {
    bool removed = be_app->RemoveFilter(keys);
    be_app->Unlock();
    if (removed) delete keys;
  }
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

value media_kit_keys_playing(value handle, value playing) {
  keys_of(handle)->playing_ = Bool_val(playing);
  return Val_unit;
}

value media_kit_keys_pressed(value handle) {
  CAMLparam1(handle);
  int32 key = keys_of(handle)->Pressed();
  if (key < 0) CAMLreturn(Val_none);
  CAMLreturn(caml_alloc_some(Val_int(key)));
}

}  // extern "C"

#else

extern "C" {
#include <caml/alloc.h>
#include <caml/mlvalues.h>

value media_kit_keys_create(value) { return caml_copy_nativeint(0); }
value media_kit_keys_close(value) { return Val_unit; }
value media_kit_keys_playing(value, value) { return Val_unit; }
value media_kit_keys_pressed(value) { return Val_none; }

}  // extern "C"

#endif
