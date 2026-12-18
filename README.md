# Tox audio and video calls in Haskell

Call signalling, RTP, and audio/video codecs for Tox calls, compatible with
c-toxcore toxav. It is independent of any Tox implementation: the client passes
packet-sending callbacks to `Tox.AV.new`, forwards incoming `losslessIds` and
`lossyIds` packets, and reports friend online/offline changes.

Audio uses Opus via libopus. Video uses libavcodec, or WebCodecs on wasm32: VP8
for all clients and H.264 for peers that advertise H.264 decode support.
Incoming H.265 is decoded as well. On Android 9+, MediaCodec handles H.264
encoding.

`Tox.AV.Session` is the call logic without the codecs, as pure functions.
`Tox.AV.Playout` decides when to play the audio and show the pictures that
come, keeping them in step, also pure.

Despite pure functions, this code should be efficient and work well on old
mobile phones.

## In a browser

`browser/` contains a page running a local call between two ToxAV instances to
test codecs without a Tox network:

```sh
nix-shell browser/shell.nix --run 'browser/build.sh out'
python3 -m http.server -d out
```

Then open <http://localhost:8000>. Browsers allow camera and microphone access
only on localhost or HTTPS.
