// What the Media Kit is off Haiku, where there is nothing to call: it links,
// so the Mac builds and lints all that needs no Haiku, and a call says so.

#include <caml/fail.h>
#include <caml/mlvalues.h>

#define NOT_HERE(name) \
  value name(value unused) { caml_failwith(#name ": only on Haiku"); }

NOT_HERE(media_kit_create)
NOT_HERE(media_kit_close)
NOT_HERE(media_kit_open)
NOT_HERE(media_kit_play)
NOT_HERE(media_kit_pause)
NOT_HERE(media_kit_seek)
NOT_HERE(media_kit_position)
NOT_HERE(media_kit_levels)
NOT_HERE(media_kit_heard)
NOT_HERE(media_kit_happened)
NOT_HERE(media_kit_expect)
NOT_HERE(media_kit_follow)
NOT_HERE(media_kit_keys_create)
NOT_HERE(media_kit_keys_close)
NOT_HERE(media_kit_keys_playing)
NOT_HERE(media_kit_keys_pressed)
NOT_HERE(media_kit_read)
NOT_HERE(media_kit_equalize)
NOT_HERE(media_kit_leave)
NOT_HERE(media_kit_stream)
NOT_HERE(media_kit_stream_append)
NOT_HERE(media_kit_stream_say)
NOT_HERE(media_kit_stream_finish)
NOT_HERE(media_kit_stream_stop)
NOT_HERE(media_kit_stream_drop)
NOT_HERE(media_kit_station)
NOT_HERE(media_kit_station_connect)
NOT_HERE(media_kit_station_stop)
NOT_HERE(media_kit_station_drop)
NOT_HERE(media_kit_tune)
