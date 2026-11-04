# Group calls

This is a design for audio and video calls with more than two participants in
hs-toxav, the Haskell implementation of Tox calls. It is a draft for review.
Once we agree on it, the protocol section will become the spec.

## Scope

A call can include any set of people: a whole NGC group, a subset of one,
friends, or a mix. Calls are built on NGC groups. We leave out legacy conference
audio (c-toxcore's `groupav.c`), because few people use it and it cannot carry
video.

No other client supports group calls yet. We will define a versioned protocol
and document it so other clients can implement it.

One-to-one calls do not change and stay compatible with c-toxcore clients.
hs-toxav does not depend on toxcore; the client passes packets in and out and
manages group membership.

Version 1 allows at most 16 people in a call. [Growing later](#growing-later)
explains why and how we could support larger calls.

## Rooms

Every call takes place in a room, which is an NGC group. There are two kinds of
room:

- A regular NGC group room, used for a call with everyone in that group.
- A call room, which is a private NGC group created for a single call and
  contains only invited peers.

NGC already gives every pair of peers a direct connection (through NATs or TCP
relays), with each packet encrypted for the recipient. Each peer has a key in
the group, and the available roles are founder, moderator, user, and observer.

### Direct joins for call rooms

Call rooms are private groups and are not announced in the DHT. To join a
private group, a client needs the group ID, the password, and a member's key and
address. The c-toxcore API gets these from a friend invite, but the protocol
itself does not require friendship. Our invite includes these details for
several members, so any recipient can join through any listed member without
searching the DHT, even after the inviter leaves.

The c-toxcore API does not support direct joins yet. We will add a direct join
function to hs-toxcore that accepts these details.

### Call rooms in the client

A call room is not a normal group, so the client should not show it in the group
list or save it. You leave the room when you hang up or after staying alone in
it for a while. The room disappears once everyone leaves.

## Who's who

In a call room, peers generate a fresh key and pick a display name. Names prove
nothing, because anyone with the password can join as "Alice".

When joining a call room, the client sends each `Capable` friend an `IAm`
message containing a hash of the room ID and its room key. It also sends `IAm`
to friends who come online during the call. Receivers keep these hashes until
the call ends. A friend in the same room hashes the room ID with each member key
to recognise you. Friends outside the room do not know the room ID, so they only
learn that you joined some call.

The rule is simple: in a call room, you know who someone is if and only if they
are your friend. Everyone else is shown as unknown, regardless of who invited
them. Until you join the room, the names listed in an `Invite` are only what the
inviter claims.

## Room rules

Calls do not have separate rules. They follow the room rules set and signed by
NGC. In a call room, the peer who starts the call is the founder.

| In the room       | In the call |
| ----------------- | ----------- |
| Voice state, role | Controls who may send audio and video. Only peers allowed to speak in the room can send media; observers can only listen and watch. |
| Kick              | Disconnects the peer from the call as well. NGC has no bans, so in a call room the founder's client also changes the password to keep them out and resends any pending invites with the new password. |
| Peer limit        | Limits how many people can join a call room. A call never exceeds 16 people regardless of the room limit, and anyone else is told the call is full. |
| Password          | Controls who can enter a call room. Anyone who has the password can pass it on by inviting others. |
| Founder leaving   | This happens often, e.g. when a phone dies. The founder's client promotes the first few known peers to moderator so they can still kick. Only the password can no longer be changed. If a kicked peer keeps rejoining, the call moves to a new call room. |
| Privacy           | Participants connect to each other directly, so they learn each other's IP addresses. |

NGC delivers custom packets regardless of the sender's role. Receivers must
therefore enforce voice rules by dropping audio and video from peers without
speaking permission.

## Inviting

An `Invite` can be sent over any channel that reaches the peer. For a friend,
that is a lossless friend packet; for someone in a shared group, it is a private
custom packet (whether or not they are a friend).

An `Invite` contains the call ID, protocol version, video flag, current member
names, and opaque room bytes for the client. For a call room, those bytes encode
the group ID, the password, and the keys and addresses of the inviter plus up to
three other members. The recipient tries these peers in turn until one responds
and sends the full member list, so the invite stays valid as long as any listed
peer remains in the call. For friends, the invite also includes an NGC group
invite so c-toxcore clients can join via the existing API while the inviter is
still present.

Clients that support group calls announce it via `Capable`. We only invite
capable peers, because other clients cannot answer.

Ringing stops when the inviter sends `Cancel` or after one minute. The recipient
can send `Decline`, and peers who are already in a call decline as busy. Clients
should deduplicate repeated invites and rate-limit invites per peer. If an
invite leads to a room without the expected call, the client leaves within a few
seconds.

This covers the main use cases:

- A subgroup creates a call room and invites members through the shared group.
  The rest of the group never learns about the call.
- Any participant can invite an external friend directly.
- Adding a third person to a one-to-one call creates a call room for the two
  original peers and moves the call there once the third peer joins. If both
  sides add someone at the same time, the room with the lower call ID wins and
  the other side invites its new guest there.
- A whole-group call uses the group room directly without invites.

## User experience

Invites ring the recipient like a one-to-one call and show the current
participants before answering. Missed invites stay available while the call is
still running. Only invites from friends ring loudly; invites from non-friends
or muted groups appear quietly.

A call with a whole group does not ring anyone. It appears in the group as
"Alice started a call" with a "Join" button, and triggers a notification unless
the group is muted. A call ends when the last person leaves.

The UI shows current participants, mute states, active video streams, and active
speakers. If a peer loses connectivity or stops sending media, the UI marks them
as reconnecting within a few seconds instead of waiting for the one-minute NGC
timeout. Video appears as soon as you join.

Audio always takes priority. On a poor link, video resolution drops first, and
then fewer video streams arrive (showing avatars instead) while audio stays
clear. Each participant chooses which video streams to show in the main view or
as tiles.

## Protocol

Every message starts with `0xb0 0x01` followed by a message type byte. Inside a
room, messages are sent as NGC custom packets. Because other extensions share
NGC custom packets, the first byte identifies the namespace, following the
Green-Sky scheme:

- Legacy Green-Sky one-byte packet types use 0x81 to 0xa6. Old parsers match
  those first, so new namespaces must avoid that range.
- 0x90 is the Green-Sky namespace for extensions like file sharing (FT1), which
  hs-toxsync also implements.
- 0xb0 is the TokTok namespace, with 0x01 assigned to group calls.

Packets do not have a global version header. `CallState` carries the call
version, and out-of-call messages include their own version field.

`Capable` lists all protocol versions a client supports. When a call starts, its
protocol version is fixed to the highest version supported by all initial
participants. Clients that do not support that version cannot join.

After the three-byte prefix, messages are msgpack arrays, except for `Audio` and
`Video`, which use a fixed binary header (see [Media](#media)). Receivers ignore
unknown message types and trailing unknown fields, and we only append new fields
at the end. This allows us to extend messages without bumping the protocol
version (e.g. `Report` can later add arrival timestamps for delay-based
congestion control).

| Message     | Sent                                         | Contents |
| ----------- | -------------------------------------------- | -------- |
| `Capable`   | lossless, to friends and in groups           | Supported group call protocol versions. |
| `Invite`    | lossless, outside the room                   | See [Inviting](#inviting). |
| `Cancel`    | lossless, to the invited peer                | Call ID, cancelling a pending invite. |
| `Decline`   | lossless, back to the inviter                | Call ID and whether the recipient is busy in another call. |
| `IAm`       | lossless, to each `Capable` friend           | Hash of the room ID and the sender's room key. See [Who's who](#whos-who). |
| `CallState` | lossless, to everyone in the room            | Call ID and version, whether the sender is in the call, audio and video sending flags, mute state, supported decode codecs, and a revision counter that increments on each change. |
| `WantVideo` | lossless, to one sender                      | Whether the receiver wants the sender's video and the maximum display resolution. Requesting video also asks for a key frame. |
| `KeyFrame`  | lossless, to one sender                      | Requests a key frame after lost video. |
| `Report`    | lossy, to everyone in the call, every second | Bytes lost and received from the target peer, plus the last `CallState` revision received from them. Sent even when no media is flowing. |
| `Audio`     | lossy, to each peer in the call              | One Opus frame. |
| `Video`     | lossy, to each peer that wants it            | One fragment of a video frame. |

Ringing is outside the protocol. The client decides whether an invite or call
rings, notifies, or stays quiet.

The call ID is 64 random bits chosen by the peer starting the call, so state
from an older call cannot mix with a new one. A call room only ever has one
call. In a regular group room, two calls started at the same time merge into
one. Each participant switches to the other call if it has more peers who are
allowed to speak, or the same number and a lower call ID, and sends a new
`CallState`. This prevents anyone from taking over a running call just by
picking a low ID.

NGC may drop a lossless packet during reconnection. Each `Report` includes the
last `CallState` revision received from the target peer, so that peer can
retransmit it if it is out of date.

Leaving sends a `CallState` update, and leaving the room also ends participation
in the call. If we receive no audio and no `Report` from a peer for 5 seconds,
we mark them as reconnecting and pause sending them video until packets resume.
Sending `Report` every second keeps silence from looking like a disconnect.

### Media

Audio and video do not use the 80-byte RTP header from one-to-one calls. That
header is larger than an audio frame and fills a custom packet without leaving
room for our three-byte prefix. `Audio` and `Video` use a compact 12-byte header
instead:

- A per-receiver sequence number, incremented by one for each frame sent to that
  peer rather than for each frame in the stream. If a sender skips a frame for
  one receiver, there is no gap, so the receiver does not count it as loss or
  request a key frame. This lets senders drop frames per receiver without the
  receiver needing to know, and silence leaves no gap either.
- A capture timestamp in milliseconds. Because timestamps wrap around, receivers
  must compare differences rather than raw values.
- A numeric codec identifier. Receivers drop frames that use an unknown codec.
- Two groups of flags: ignorable hints such as "key frame" (or later
  "discardable"), and mandatory flags such as "encrypted". Receivers drop frames
  with unknown mandatory flags, so we can safely extend the header without
  bumping the version.
- For video frames, the fragment offset and total frame length.

The payload is identical for every receiver and kept separate from the header,
so we can encrypt it end to end later.

## Bandwidth and CPU

We run one audio encoder and one video encoder per room and send the same
payload to all requesting peers. This keeps CPU usage constant as the call
grows. We track local upload capacity separately from per-peer paths, because
loss across all paths at the same time points to local upload congestion rather
than a single remote link.

Audio comes first in the upload budget:

- Audio uses a constant bit rate of around 24 kbps while speaking, because
  variable bit rate leaks speech content. Under tight upload limits, the encoder
  can step down to 16 kbps or 12 kbps. Those changes happen infrequently, so
  they reveal nothing about the speech.
- Opus in-band FEC lets receivers recover a lost frame from the next frame.
- During silence, Opus DTX sends only a small packet roughly every 400 ms. A
  network observer can see speech activity, but not content.
- Audio frames start at 20 ms and grow to 40 ms or 60 ms in larger calls to
  reduce packet overhead.
- Muted participants send no audio packets.

Video uses the remaining bandwidth. The encoder targets a bit rate that most
requesting peers can receive, while slower peers see an avatar instead. This
prevents a single slow link from degrading video for everyone else. The main
view has priority over tiles, and streams stay above roughly 100 kbps. We pick
the largest requested resolution from a fixed list that fits the bit rate. Rate,
resolution, and served peers change with hysteresis to avoid oscillation.

We only send key frames when requested, and at most once per second regardless
of how many peers ask. Everyone shares the same encoder, so each key frame costs
everyone.

We use H.264 when every participant can decode it, and VP8 otherwise.

## Growing later

### Why calls have a size limit

An active speaker sends audio separately to every other participant. Each stream
includes the Opus payload, our header, and NGC packet overhead, which comes to
roughly 40 to 70 kbps per recipient depending on frame length (we still need to
measure this). In a 16-person call, a speaker uploads to 15 peers (up to about
1 Mbps). In a 200-person call, upload would reach 8 to 14 Mbps, which exceeds
typical mobile data links.

Everything else scales more slowly. Silent and muted participants send almost
nothing, and video can degrade gracefully by serving fewer receivers. Audio
cannot, because a speaker who cannot reach everyone simply won't be heard by
some participants. For this reason, version 1 limits calls to a size that an
ordinary phone can still handle (16 for now, to be checked by measuring).

### Without changing the protocol

Two improvements only need changes on the sending side:

- VP8 temporal layers. A single encoder outputs layered frames, so peers on slow
  links can receive every second or fourth frame instead of none. Senders only
  drop discardable frames, and per-receiver sequence numbers hide the omissions.
- A second, smaller encoding for tiles, planned for soon after version 1. At
  about 100 kbps per receiver, a phone can only serve a handful of peers, so in
  a 10-person call most people would see avatars. A tile has a sixteenth of the
  pixels, so it costs very little CPU.

### Calls of 200 or more

Larger calls require protocol version 2, which version 1 leaves room for. It
works like Google Meet, except that selected participants act as forwarding
relays:

- Consenting peers on fast links act as forwarders. A speaker uploads once to a
  forwarder. Each forwarder serves a subset of the call and relays streams to
  other forwarders, so the speaker's upload stays constant.
- End-to-end payload encryption ensures that forwarders only see headers.
  Senders encrypt with a local key distributed over NGC. We can use SFrame
  (RFC 9605) so receivers can detect dropped frames via the inner counter.
- Selective forwarding sends only the streams that are needed. That means audio
  from the loudest speakers (which requires an audio level in the header,
  because forwarders cannot decode) and requested video layers that fit the link
  capacity.
- Forwarders assign per-receiver sequence numbers in the same way version 1
  senders do, so receiver code does not need to change.

### Can NGC handle groups that large?

Every NGC member connects to every other member, so in a group of 200 each peer
keeps 199 connections. Nobody has measured whether that is too expensive at 200
to 500 members, especially on a phone, so the first step is to measure it in the
simulator.

If it is too expensive, we would need groups where each member only keeps a few
connections that change as peers join and leave, forwarding sender-signed
messages between neighbours. c-toxcore expects a full mesh, so this would be a
new kind of group (effectively a new version of NGC). That is much bigger than
group calls and should be designed together with the c-toxcore developers. The
old conferences worked this way and were slow and fragile, so a replacement
would have to do better.

Calls of up to 16 people do not need any of this.

## Code

hs-toxav only sees rooms as a type parameter and the room in an invite as opaque
bytes. Creating, joining, and leaving groups is up to the client, using
hs-toxcore.

- A shared stream layer. The parts of `Tox.AV.Session` that handle one
  direction of media will move into their own module. This covers frame
  assembly, the jitter buffer, loss tracking, and statistics for receiving, plus
  sequence numbering and bit rate for sending. Both one-to-one calls and group
  calls will use it.
- `Tox.AV.Group.Protocol` defines the message types plus `encode` and `decode`,
  with round-trip tests like `Tox.AV.MSI`.
- `Tox.AV.Group.Session` is a pure state machine like `Tox.AV.Session`. It
  tracks active calls per room, member states, speaking permissions, video
  subscriptions, bandwidth meters, served peers, and pending key frames. Sending
  operates per room, while receiving operates per room and peer. We will test
  this module with simulated multi-peer runs.
- `Tox.AV.Mixer` is also pure. It mixes 10 ms frames from active peers without
  clipping and computes per-peer audio levels for speaker detection. Client echo
  cancellation must feed from this mixed output.
- `Tox.AV.Group` provides the group call handle alongside `Tox.AV` and shares
  codec instances. It exposes:
  - `RoomTransport r p` for broadcasting to a room or messaging a single peer;
  - packet inputs, room join/leave hooks, and voice-permission updates
    (including local changes);
  - `startCall`, `joinCall`, `leaveCall`, `wantVideo`, and room media senders;
  - `invite`, `cancel`, `decline`, `Capable`, and `IAm`;
  - call events for invite updates (incoming, cancelled, declined), member list
    and state changes, audio levels, video frames, stopped video, and call end.
- We need three additions in hs-toxcore: direct private-group join from invite
  details without friendship, ephemeral unsaved groups, and a reconnect event
  for known peers.

## Order of work

1. Extract the shared stream layer, keeping one-to-one calls and existing tests
   unchanged.
2. Add bit-rate-based resolution scaling to one-to-one calls, because group
   video builds on it.
3. Finalise the protocol spec, and implement `Tox.AV.Group.Protocol` with
   round-trip tests.
4. Implement audio-only calls in regular group rooms and `Tox.AV.Mixer`.
5. Implement peer identity (`IAm`) and capability discovery (`Capable`).
6. Implement call rooms and invites using hs-toxcore direct join and unsaved
   groups. Measure join latency and audio delay over TCP relays in both the
   simulator and the real network.
7. Implement video (subscriptions, peer selection, key frames, and room codec
   negotiation).
8. Support upgrading a one-to-one call into a call room.
9. Implement client integration (rooms, invites, ringing, and UI).

## Where the spec lives

The spec stays here alongside the code while the design settles. We can move the
protocol section to the spec repository later. It only specifies wire-level
interoperability requirements, while implementation choices belong in code
comments, as in hs-toxcore.

Before moving the spec, we also need to document the one-to-one call wire
formats (MSI, RTP framing, and bandwidth reports). Currently, the c-toxcore
codebase is the only reference for those formats.

## Open questions

- Confirm with Green-Sky that 0xb0 is available as the TokTok namespace.
- Exact field layouts (including the media header) and size limits.
- Friend packet IDs for messages sent outside a room.
- Hysteresis durations for video changes, and the fixed list of video
  resolutions.
- The participant limit, based on measured per-peer audio bandwidth and what
  phones can upload.
