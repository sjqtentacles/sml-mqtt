# sml-mqtt

[![CI](https://github.com/sjqtentacles/sml-mqtt/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-mqtt/actions)

Pure [Standard ML](https://en.wikipedia.org/wiki/Standard_ML) implementation of
an **MQTT 3.1.1 / 5.0 control-packet codec** plus a **pure client state
machine** — with **zero dependencies**. Builds and tests cleanly under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

## Overview

[MQTT](https://mqtt.org/) is a lightweight publish/subscribe messaging
protocol. This library implements the *control-packet codec* and a *pure
client*:

- **Codec** — `encode`/`decode` map between an SML `packet` datatype and the
  on-the-wire `Word8Vector.vector`. The wire layout is: a fixed-header byte
  `(packetType << 4) | flags`, a *Remaining Length* variable-byte integer
  (7 bits per byte, high bit = continuation, 1–4 bytes, max `268435455`),
  then the variable header and payload. UTF-8 string fields are length-
  prefixed (2-byte big-endian length + bytes); packet identifiers are 2-byte
  big-endian. All of CONNECT, CONNACK, PUBLISH, PUBACK, PUBREC, PUBREL,
  PUBCOMP, SUBSCRIBE, SUBACK, UNSUBSCRIBE, UNSUBACK, PINGREQ, PINGRESP,
  DISCONNECT and AUTH are covered, for QoS 0/1/2.
- **MQTT 5.0** — the version-parameterised `encodeWith`/`decodeWith` add the
  v5 *properties* block (its own variable-byte-integer length prefix followed
  by id/value pairs). Protocol level 4 (3.1.1) vs 5 (5.0) is distinguished in
  CONNECT; all 27 properties of the 5.0 specification round-trip, as does an
  empty block. A *Session Expiry Interval* of `0wxFFFFFFFF` is the session that
  never expires. A SUBSCRIBE with 5.0 options (No Local, Retain As
  Published, Retain Handling) is a `SUBSCRIBE5`; any other is a `SUBSCRIBE`.
- **Pure client** — `Client.step : state * input -> state * output list`
  models the connection as a value. The transport is *injected*: you feed it
  client commands and incoming packets, and it returns the packets to send
  (and any delivered application messages). It is fully deterministic —
  packet identifiers are allocated from the state — and covers the QoS1
  (`PUBLISH → PUBACK`) and QoS2 (`PUBLISH → PUBREC → PUBREL → PUBCOMP`)
  handshakes in both directions.

Everything operates on `Word8Vector.vector`. There is no I/O, FFI, threading,
clock or RNG anywhere in the library.

## Why

A small, readable, dependency-free MQTT codec is handy for embedding MQTT into
SML programs, for testing brokers/clients with byte-exact golden vectors, and
as a reference for the MQTT packet layout. Because the client is a pure step
function with an injected transport, it is trivial to unit-test and to drive
from any event loop or simulation without mocking sockets.

## Install

Using [smlpkg](https://github.com/diku-dk/smlpkg):

```sh
smlpkg add github.com/sjqtentacles/sml-mqtt
smlpkg sync
```

Then add the library to your MLB file:

```
$(SML_LIB)/basis/basis.mlb
lib/github.com/sjqtentacles/sml-mqtt/sources.mlb
```

## Usage

```sml
(* Encode a CONNECT and a QoS1 PUBLISH (MQTT 3.1.1) *)
val connect =
  Mqtt.encode (Mqtt.CONNECT
    { version = Mqtt.V311, cleanSession = true, keepAlive = 60,
      clientId = "test", properties = [] })

val publish =
  Mqtt.encode (Mqtt.PUBLISH
    { dup = false, qos = Mqtt.QoS1, retain = false, topic = "a/b",
      packetId = SOME 10, payload = Byte.stringToBytes "hi",
      properties = [] })

(* Decode bytes back into a packet *)
val pkt = Mqtt.decode connect

(* Drive the pure client through a QoS1 handshake *)
val s0          = Mqtt.Client.init Mqtt.V311
val (s1, outs1) = Mqtt.Client.step (s0, Mqtt.Client.Command
                    (Mqtt.Client.Connect
                       { clientId = "test", cleanSession = true,
                         keepAlive = 60 }))
(* outs1 = [Send (CONNECT ...)] *)
```

The signature exposes:

```sml
signature MQTT =
sig
  exception Mqtt of string
  datatype qos = QoS0 | QoS1 | QoS2
  datatype version = V311 | V5
  datatype property =   (* all 27 of MQTT 5.0; see mqtt.sig *)
      SessionExpiryInterval of Word32.word | TopicAlias of int
    | ReceiveMaximum of int | ReasonString of string
    | UserProperty of string * string | (* ... *)
  type properties = property list
  type subOptions = { qos : qos, noLocal : bool, retainAsPublished : bool,
                      retainHandling : int }
  val subQos : qos -> subOptions   (* every other option off *)
  datatype packet =
      CONNECT of { version : version, cleanSession : bool, keepAlive : int,
                   clientId : string, properties : properties }
    | CONNACK of { sessionPresent : bool, returnCode : int,
                   properties : properties }
    | PUBLISH of { dup : bool, qos : qos, retain : bool, topic : string,
                   packetId : int option, payload : Word8Vector.vector,
                   properties : properties }
    | PUBACK of int | PUBREC of int | PUBREL of int | PUBCOMP of int
    | SUBSCRIBE of { packetId : int, subscriptions : (string * qos) list,
                     properties : properties }
    | SUBACK of { packetId : int, returnCodes : int list,
                  properties : properties }
    | UNSUBSCRIBE of { packetId : int, filters : string list,
                       properties : properties }
    | UNSUBACK of { packetId : int, returnCodes : int list,
                    properties : properties }
    | PINGREQ | PINGRESP | DISCONNECT
    | AUTH of { reasonCode : int, properties : properties }
    | SUBSCRIBE5 of { packetId : int,
                      subscriptions : (string * subOptions) list,
                      properties : properties }

  val encodeRemainingLength : int -> Word8Vector.vector
  val decodeRemainingLength : Word8Vector.vector * int -> int * int
  val encode     : packet -> Word8Vector.vector
  val decode     : Word8Vector.vector -> packet
  val encodeWith : version -> packet -> Word8Vector.vector
  val decodeWith : version -> Word8Vector.vector -> packet

  structure Client :
  sig
    type state
    datatype command =
        Connect of { clientId : string, cleanSession : bool, keepAlive : int }
      | Publish of { topic : string, payload : Word8Vector.vector, qos : qos }
      | Subscribe of { filters : (string * qos) list }
      | Disconnect
    datatype input  = Command of command | Incoming of packet
    datatype output =
        Send of packet
      | Delivered of { topic : string, payload : Word8Vector.vector }
    val init      : version -> state
    val connected : state -> bool
    val step      : state * input -> state * output list
  end
end
```

`encode`/`decode` use the MQTT 3.1.1 wire format; `encodeWith`/`decodeWith`
take an explicit `version` (only `V5` emits a properties block). Malformed,
truncated or out-of-range input raises `Mqtt`, and so do bytes after the packet:
pass one packet at a time
(`mqtt.sig` says how to find where each ends). The will, user name and password of a CONNECT, and
the 5.0 reason code and properties of PUBACK, PUBREC, PUBREL, PUBCOMP and
DISCONNECT, are skipped when decoding, as `packet` has no field for them.

## Example

Running `make example` prints:

```
== encode packets ==
CONNECT: 10 10 00 04 4D 51 54 54 04 02 00 3C 00 04 74 65 73 74
PUBLISH: 32 09 00 03 61 2F 62 00 0A 68 69

== QoS1 handshake (pure state machine) ==
cmd: connect
  send -> 10 10 00 04 4D 51 54 54 04 02 00 3C 00 04 74 65 73 74
in:  CONNACK
cmd: publish qos1 "hi"
  send -> 32 09 00 03 61 2F 62 00 01 68 69
in:  PUBACK
connected: true
```

## Testing

The test suite (strict TDD: byte-exact golden vectors written before the
implementation) covers the Remaining Length variable-byte integer at its
boundary values, byte-exact MQTT 3.1.1 golden vectors (CONNECT, CONNACK,
PUBLISH QoS0/1/2, SUBSCRIBE, SUBACK, UNSUBSCRIBE, UNSUBACK, PINGREQ, PINGRESP,
DISCONNECT, and the PUBACK/PUBREC/PUBREL/PUBCOMP acknowledgements) verified in
*both* directions (`encode` and `decode`), MQTT 5.0 packets with an empty
properties block and with each of the 27 properties, malformed-input errors, and the full QoS1/QoS2 client handshakes (outbound and
inbound) through the pure state machine.

```sh
make test        # MLton
make test-poly   # Poly/ML
```

Both compilers report `242 passed, 0 failed`.

## License

MIT.
