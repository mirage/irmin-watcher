(*---------------------------------------------------------------------------
   Copyright (c) 2016 Thomas Gazagnaire. All rights reserved.
   Distributed under the ISC license, see terms at the end of the file.
   %%NAME%% %%VERSION%%
  ---------------------------------------------------------------------------*)

(** Irmin watchers.

    {e %%VERSION%% — {{:%%PKG_HOMEPAGE%%} homepage}} *)

type t
(** The type for listeners. *)

type hook =
  int -> string -> (string -> unit Lwt.t) -> (unit -> unit Lwt.t) Lwt.t
(** The type for Irmin watch hooks. [hook id dir f] calls [f file] every time
    a file changes under the directory [dir], where [file] is the path of that
    file relative to [dir]. With Inotify, only the files directly in [dir] are
    reported. It returns a function that removes the hook. [id] identifies the
    hook among those of [dir]. *)

val v : t
(** [v] is the listener of {!val-hook}. It uses FSevents on macOS and Inotify on
    Linux, and polls the directory otherwise. *)

val mode : [ `FSEvents | `Inotify | `Polling ]

type stats = { watchdogs : int; dispatches : int }

val hook : hook
(** [hook] is the Irmin watch hook of {!v}. *)

val stats : unit -> stats
(** [stats ()] is a snapshot of [v]'s stats. *)

val set_polling_time : float -> unit
(** [set_polling_time f] set the polling interval to [f]. Only valid when
    [mode = `Polling]. *)

(*---------------------------------------------------------------------------
   Copyright (c) 2016 Thomas Gazagnaire

   Permission to use, copy, modify, and/or distribute this software for any
   purpose with or without fee is hereby granted, provided that the above
   copyright notice and this permission notice appear in all copies.

   THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
   WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
   MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
   ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
   WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
   ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
   OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
  ---------------------------------------------------------------------------*)
