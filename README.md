# Tox audio and video calls in Haskell

This library implements call signalling, RTP, and audio/video codecs for Tox
calls, compatible with c-toxcore's toxav. It doesn't depend on a specific Tox
implementation. Instead, the client passes packet-sending callbacks to
`Tox.AV.new`, forwards incoming `losslessIds` and `lossyIds` packets, and
reports when friends go online or offline.

Audio uses Opus via libopus. Video uses libavcodec on native platforms and
WebCodecs on wasm32. It supports VP8 for all clients and H.264 for peers that
advertise H.264 decode support, and incoming H.265 is decoded as well. On
Android 9 and newer, MediaCodec is used for H.264 encoding.

`Tox.AV.Session` implements the call logic without codecs as pure functions.
`Tox.AV.Playout` is also pure and schedules incoming audio and video frames to
keep them in sync.

Despite pure functions, this code should be efficient and work well on old
mobile phones.

## Browser demo

The `browser/` directory contains a small page that runs a local call between
two ToxAV instances, so we can test codecs without a Tox network.

```sh
nix-shell browser/shell.nix --run 'browser/build.sh out'
python3 -m http.server -d out
```

Then open <http://localhost:8000>. Browsers only allow camera and microphone
access on localhost or over HTTPS.
