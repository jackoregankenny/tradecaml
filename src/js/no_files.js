// The standard library opens stdin, stdout and stderr as it starts. That links
// js_of_ocaml's simulated file system, about 6 KB of the compressed bundle, for a
// library that never reads or prints. Here the channels are only their numbers.
// Code that did print would link caml_ml_output and fail for want of a channel.

//Provides: caml_ml_open_descriptor_in
function caml_ml_open_descriptor_in(fd) { return fd; }

//Provides: caml_ml_open_descriptor_out
function caml_ml_open_descriptor_out(fd) { return fd; }

//Provides: caml_ml_out_channels_list
function caml_ml_out_channels_list() { return 0; }

//Provides: caml_ml_flush
function caml_ml_flush(_channel) { return 0; }
