structure Tests =
struct
  open Harness

  (* ---- byte-vector helpers ---- *)
  fun bytes (xs : int list) : Word8Vector.vector =
    Word8Vector.fromList (List.map Word8.fromInt xs)

  fun vecToInts (v : Word8Vector.vector) : int list =
    Word8Vector.foldr (fn (b, acc) => Word8.toInt b :: acc) [] v

  fun strBytes (s : string) : Word8Vector.vector =
    Byte.stringToBytes s

  (* readable byte-vector equality check (mirrors sml-lz4) *)
  fun checkBytes name (expected, actual) =
    if expected = actual then
      check name true
    else
      let
        fun show v = "[" ^ String.concatWith ","
                       (List.map Int.toString (vecToInts v)) ^ "]"
      in
        ( print ("    expected " ^ show expected
                 ^ " but got " ^ show actual ^ "\n");
          check name false )
      end

  (* ---- shorthands for building expected packets ---- *)
  open Mqtt

  fun connect311 (cid, clean, keep) =
    CONNECT { version = V311, cleanSession = clean, keepAlive = keep,
              clientId = cid, properties = [] }

  fun publish (q, dup, retain, topic, pid, payload) =
    PUBLISH { dup = dup, qos = q, retain = retain, topic = topic,
              packetId = pid, payload = strBytes payload, properties = [] }

  (* round-trip helper: encode = bytes AND decode bytes = packet *)
  fun roundtrip ver name (pkt, raw) =
    let
      val () = checkBytes (name ^ " (encode)") (raw, encodeWith ver pkt)
      val () = checkEq    (name ^ " (decode)") (pkt, decodeWith ver raw)
    in () end

  val rt311 = roundtrip V311
  val rt5   = roundtrip V5

  (* ---------------------------------------------------------------- *)
  fun runAll () =
    let
      (* ===== remaining-length variable byte integer ===== *)
      val () = section "remaining length (variable byte integer)"
      fun rl n bs =
        ( checkBytes ("encode remlen " ^ Int.toString n)
            (bytes bs, encodeRemainingLength n)
        ; checkEq ("decode remlen " ^ Int.toString n)
            ((n, List.length bs), decodeRemainingLength (bytes bs, 0)) )
      val () = rl 0 [0x00]
      val () = rl 127 [0x7F]
      val () = rl 128 [0x80, 0x01]
      val () = rl 16383 [0xFF, 0x7F]
      val () = rl 16384 [0x80, 0x80, 0x01]
      val () = rl 268435455 [0xFF, 0xFF, 0xFF, 0x7F]
      val () = checkRaises "remlen overflow raises"
                 (fn () => encodeRemainingLength 268435456)
      val () = checkRaises "remlen non-terminating raises"
                 (fn () => decodeRemainingLength
                             (bytes [0x80,0x80,0x80,0x80,0x01], 0))

      (* ===== MQTT 3.1.1 golden vectors (authoritative) ===== *)
      val () = section "MQTT 3.1.1 golden vectors"

      (* 1. CONNECT "MQTT" level 4, clean, keepalive 60, client id "test" *)
      val () = rt311 "CONNECT clean keepalive=60 id=test"
        ( connect311 ("test", true, 60),
          bytes [0x10,0x10,0x00,0x04,0x4D,0x51,0x54,0x54,
                 0x04,0x02,0x00,0x3C,0x00,0x04,0x74,0x65,0x73,0x74] )

      (* 2. CONNACK session-present=0, return code 0 *)
      val () = rt311 "CONNACK accepted"
        ( CONNACK { sessionPresent = false, returnCode = 0, properties = [] },
          bytes [0x20,0x02,0x00,0x00] )

      (* 3. PUBLISH QoS0 topic "a/b" payload "hi" *)
      val () = rt311 "PUBLISH qos0 a/b hi"
        ( publish (QoS0, false, false, "a/b", NONE, "hi"),
          bytes [0x30,0x07,0x00,0x03,0x61,0x2F,0x62,0x68,0x69] )

      (* 4. PUBLISH QoS1 topic "a/b" packet id 10 payload "hi" *)
      val () = rt311 "PUBLISH qos1 a/b id=10 hi"
        ( publish (QoS1, false, false, "a/b", SOME 10, "hi"),
          bytes [0x32,0x09,0x00,0x03,0x61,0x2F,0x62,0x00,0x0A,0x68,0x69] )

      (* 5. SUBSCRIBE packet id 10, filter "a/b" QoS 0 (byte1 = 0x82) *)
      val () = rt311 "SUBSCRIBE id=10 a/b qos0"
        ( SUBSCRIBE { packetId = 10, subscriptions = [("a/b", QoS0)],
                      properties = [] },
          bytes [0x82,0x08,0x00,0x0A,0x00,0x03,0x61,0x2F,0x62,0x00] )

      (* 6. SUBACK packet id 10, return code 0 *)
      val () = rt311 "SUBACK id=10 rc=0"
        ( SUBACK { packetId = 10, returnCodes = [0], properties = [] },
          bytes [0x90,0x03,0x00,0x0A,0x00] )

      (* 7. PINGREQ / PINGRESP / DISCONNECT *)
      val () = rt311 "PINGREQ"    (PINGREQ,    bytes [0xC0,0x00])
      val () = rt311 "PINGRESP"   (PINGRESP,   bytes [0xD0,0x00])
      val () = rt311 "DISCONNECT" (DISCONNECT, bytes [0xE0,0x00])

      (* ===== QoS2 acknowledgement packets ===== *)
      val () = section "QoS2 acknowledgements"
      val () = rt311 "PUBREC id=10"  (PUBREC 10,  bytes [0x50,0x02,0x00,0x0A])
      val () = rt311 "PUBREL id=10"  (PUBREL 10,  bytes [0x62,0x02,0x00,0x0A])
      val () = rt311 "PUBCOMP id=10" (PUBCOMP 10, bytes [0x70,0x02,0x00,0x0A])
      val () = rt311 "PUBACK id=10"  (PUBACK 10,  bytes [0x40,0x02,0x00,0x0A])

      (* ===== more 3.1.1 packets ===== *)
      val () = section "more 3.1.1 packets"
      (* CONNECT not-clean, keepalive 0, longer client id *)
      val () = rt311 "CONNECT not-clean keepalive=0 id=client-1"
        ( connect311 ("client-1", false, 0),
          let val cid = vecToInts (strBytes "client-1")
          in bytes ([0x10,0x14,0x00,0x04,0x4D,0x51,0x54,0x54,
                     0x04,0x00,0x00,0x00,0x00,0x08] @ cid)
          end )
      (* CONNACK session present, return code 0 *)
      val () = rt311 "CONNACK session-present rc=0"
        ( CONNACK { sessionPresent = true, returnCode = 0, properties = [] },
          bytes [0x20,0x02,0x01,0x00] )
      (* CONNACK rejected, return code 5 (not authorized) *)
      val () = rt311 "CONNACK rc=5"
        ( CONNACK { sessionPresent = false, returnCode = 5, properties = [] },
          bytes [0x20,0x02,0x00,0x05] )
      (* PUBLISH QoS2 with dup+retain set, id 300 *)
      val () = rt311 "PUBLISH qos2 dup retain id=300"
        ( PUBLISH { dup = true, qos = QoS2, retain = true, topic = "x",
                    packetId = SOME 300, payload = strBytes "Z",
                    properties = [] },
          (* byte1 = 0x30 | dup 0x08 | qos2 0x04 | retain 0x01 = 0x3D *)
          bytes [0x3D,0x06,0x00,0x01,0x78,0x01,0x2C,0x5A] )
      (* SUBSCRIBE two filters, mixed QoS *)
      val () = rt311 "SUBSCRIBE two filters"
        ( SUBSCRIBE { packetId = 7,
                      subscriptions = [("a/b", QoS1), ("c", QoS2)],
                      properties = [] },
          bytes [0x82,0x0C,0x00,0x07,
                 0x00,0x03,0x61,0x2F,0x62,0x01,
                 0x00,0x01,0x63,0x02] )
      (* SUBACK with failure return code 0x80 *)
      val () = rt311 "SUBACK rc list with failure"
        ( SUBACK { packetId = 7, returnCodes = [1, 0x80], properties = [] },
          bytes [0x90,0x04,0x00,0x07,0x01,0x80] )
      (* UNSUBSCRIBE two filters *)
      val () = rt311 "UNSUBSCRIBE two filters"
        ( UNSUBSCRIBE { packetId = 9, filters = ["a/b", "c"],
                        properties = [] },
          bytes [0xA2,0x0A,0x00,0x09,
                 0x00,0x03,0x61,0x2F,0x62, 0x00,0x01,0x63] )
      (* UNSUBACK (3.1.1: just packet id) *)
      val () = rt311 "UNSUBACK id=9"
        ( UNSUBACK { packetId = 9, returnCodes = [], properties = [] },
          bytes [0xB0,0x02,0x00,0x09] )

      (* ===== MQTT 5.0 packets (properties block) ===== *)
      val () = section "MQTT 5.0 packets"
      (* CONNECT v5, empty properties: protocol level 5, props len 0x00 *)
      val () = rt5 "v5 CONNECT empty props"
        ( CONNECT { version = V5, cleanSession = true, keepAlive = 60,
                    clientId = "test", properties = [] },
          bytes [0x10,0x11,0x00,0x04,0x4D,0x51,0x54,0x54,
                 0x05,0x02,0x00,0x3C,
                 0x00,                       (* properties length 0 *)
                 0x00,0x04,0x74,0x65,0x73,0x74] )
      (* CONNACK v5, empty properties *)
      val () = rt5 "v5 CONNACK empty props"
        ( CONNACK { sessionPresent = false, returnCode = 0, properties = [] },
          bytes [0x20,0x03,0x00,0x00,0x00] )
      (* CONNECT v5 with Session Expiry Interval = 10 (0x11, 4 bytes) *)
      val () = rt5 "v5 CONNECT session-expiry=10"
        ( CONNECT { version = V5, cleanSession = true, keepAlive = 60,
                    clientId = "test",
                    properties = [SessionExpiryInterval 10] },
          bytes [0x10,0x16,0x00,0x04,0x4D,0x51,0x54,0x54,
                 0x05,0x02,0x00,0x3C,
                 0x05, 0x11,0x00,0x00,0x00,0x0A,  (* props: len 5, SEI=10 *)
                 0x00,0x04,0x74,0x65,0x73,0x74] )
      (* PUBLISH v5 QoS0 with Topic Alias = 1 (0x23, 2 bytes) *)
      val () = rt5 "v5 PUBLISH topic-alias=1"
        ( PUBLISH { dup = false, qos = QoS0, retain = false, topic = "a/b",
                    packetId = NONE, payload = strBytes "hi",
                    properties = [TopicAlias 1] },
          bytes [0x30,0x0B,0x00,0x03,0x61,0x2F,0x62,
                 0x03, 0x23,0x00,0x01,           (* props: len 3, alias=1 *)
                 0x68,0x69] )
      (* CONNACK v5 with Session Expiry Interval *)
      val () = rt5 "v5 CONNACK session-expiry=10"
        ( CONNACK { sessionPresent = false, returnCode = 0,
                    properties = [SessionExpiryInterval 10] },
          bytes [0x20,0x08,0x00,0x00,
                 0x05, 0x11,0x00,0x00,0x00,0x0A] )

      (* ===== decode robustness ===== *)
      val () = section "decode errors"
      val () = checkRaises "decode empty raises"
                 (fn () => decode (bytes []))
      val () = checkRaises "decode truncated remaining length raises"
                 (fn () => decode (bytes [0x10, 0x10, 0x00]))
      val () = checkRaises "decode unknown packet type raises"
                 (fn () => decode (bytes [0x00, 0x00]))

      (* ===== pure client state machine ===== *)
      val () = section "client state machine"
      val st0 = Client.init V311

      (* connect command -> emits CONNECT, then CONNACK marks connected *)
      val (st1, out1) = Client.step (st0, Client.Command
              (Client.Connect { clientId = "c", cleanSession = true,
                                keepAlive = 30 }))
      val () = checkEq "connect emits CONNECT"
                 ([Client.Send (CONNECT { version = V311, cleanSession = true,
                                          keepAlive = 30, clientId = "c",
                                          properties = [] })], out1)
      val () = checkBool "not yet connected" (false, Client.connected st1)
      val (st2, out2) = Client.step (st1,
              Client.Incoming (CONNACK { sessionPresent = false,
                                         returnCode = 0, properties = [] }))
      val () = checkEq "connack yields no sends" ([], out2)
      val () = checkBool "connected after CONNACK" (true, Client.connected st2)

      (* QoS1 publish: send PUBLISH id=1, ack with PUBACK completes *)
      val (st3, out3) = Client.step (st2, Client.Command
              (Client.Publish { topic = "a/b", payload = strBytes "hi",
                                qos = QoS1 }))
      val () = checkEq "qos1 publish emits PUBLISH id=1"
                 ([Client.Send (PUBLISH { dup = false, qos = QoS1,
                      retain = false, topic = "a/b", packetId = SOME 1,
                      payload = strBytes "hi", properties = [] })], out3)
      val (st4, out4) = Client.step (st3, Client.Incoming (PUBACK 1))
      val () = checkEq "qos1 puback completes (no output)" ([], out4)

      (* QoS2 publish: PUBLISH id=2 -> PUBREC -> PUBREL -> PUBCOMP *)
      val (st5, out5) = Client.step (st4, Client.Command
              (Client.Publish { topic = "a/b", payload = strBytes "yo",
                                qos = QoS2 }))
      val () = checkEq "qos2 publish emits PUBLISH id=2"
                 ([Client.Send (PUBLISH { dup = false, qos = QoS2,
                      retain = false, topic = "a/b", packetId = SOME 2,
                      payload = strBytes "yo", properties = [] })], out5)
      val (st6, out6) = Client.step (st5, Client.Incoming (PUBREC 2))
      val () = checkEq "qos2 pubrec -> pubrel"
                 ([Client.Send (PUBREL 2)], out6)
      val (st7, out7) = Client.step (st6, Client.Incoming (PUBCOMP 2))
      val () = checkEq "qos2 pubcomp completes (no output)" ([], out7)

      (* deterministic id allocation: next publish gets id=3 *)
      val (st8, out8) = Client.step (st7, Client.Command
              (Client.Publish { topic = "t", payload = strBytes "z",
                                qos = QoS1 }))
      val () = checkEq "ids allocated deterministically (id=3)"
                 ([Client.Send (PUBLISH { dup = false, qos = QoS1,
                      retain = false, topic = "t", packetId = SOME 3,
                      payload = strBytes "z", properties = [] })], out8)

      (* QoS0 publish: fire and forget, no id consumed *)
      val (_, out9) = Client.step (st2, Client.Command
              (Client.Publish { topic = "q", payload = strBytes "m",
                                qos = QoS0 }))
      val () = checkEq "qos0 publish emits PUBLISH no id"
                 ([Client.Send (PUBLISH { dup = false, qos = QoS0,
                      retain = false, topic = "q", packetId = NONE,
                      payload = strBytes "m", properties = [] })], out9)

      (* subscribe: emits SUBSCRIBE with deterministic id *)
      val (st10, out10) = Client.step (st2, Client.Command
              (Client.Subscribe { filters = [("a/b", QoS0)] }))
      val () = checkEq "subscribe emits SUBSCRIBE id=1"
                 ([Client.Send (SUBSCRIBE { packetId = 1,
                      subscriptions = [("a/b", QoS0)], properties = [] })],
                  out10)

      (* inbound QoS1 PUBLISH -> respond PUBACK and deliver *)
      val (_, out11) = Client.step (st2, Client.Incoming
              (PUBLISH { dup = false, qos = QoS1, retain = false,
                         topic = "a/b", packetId = SOME 42,
                         payload = strBytes "hi", properties = [] }))
      val () = checkEq "inbound qos1 -> PUBACK + deliver"
                 ([Client.Send (PUBACK 42),
                   Client.Delivered { topic = "a/b",
                                      payload = strBytes "hi" }], out11)

      (* inbound QoS2 PUBLISH -> PUBREC, then PUBREL -> PUBCOMP + deliver *)
      val (st12, out12) = Client.step (st2, Client.Incoming
              (PUBLISH { dup = false, qos = QoS2, retain = false,
                         topic = "a/b", packetId = SOME 43,
                         payload = strBytes "hi", properties = [] }))
      val () = checkEq "inbound qos2 -> PUBREC"
                 ([Client.Send (PUBREC 43)], out12)
      val (_, out13) = Client.step (st12, Client.Incoming (PUBREL 43))
      val () = checkEq "inbound qos2 pubrel -> PUBCOMP + deliver"
                 ([Client.Send (PUBCOMP 43),
                   Client.Delivered { topic = "a/b",
                                      payload = strBytes "hi" }], out13)

      (* disconnect: emits DISCONNECT, clears connected *)
      val (st14, out14) = Client.step (st2, Client.Command Client.Disconnect)
      val () = checkEq "disconnect emits DISCONNECT"
                 ([Client.Send DISCONNECT], out14)
      val () = checkBool "not connected after disconnect"
                 (false, Client.connected st14)

      fun raisesMqtt name f =
        check name ((ignore (f ()); false) handle Mqtt _ => true | _ => false)

      (* ===== CONNECT follows its own protocol level ===== *)
      val () = section "CONNECT version differs from the codec version"
      fun connect ver =
        CONNECT { version = ver, cleanSession = true, keepAlive = 60,
                  clientId = "test", properties = [] }
      val () = check "v5 CONNECT through encode/decode"
                 (decode (encode (connect V5)) = connect V5
                  handle Mqtt _ => false)
      val () = checkEq "v3.1.1 CONNECT through the v5 codec"
                 (connect V311, decodeWith V5 (encodeWith V5 (connect V311)))
      val () = checkBytes "v5 CONNECT bytes do not depend on the codec version"
                 (encodeWith V5 (connect V5), encodeWith V311 (connect V5))

      (* ===== integers at their wire limits ===== *)
      val () = section "integer limits"
      val () = raisesMqtt "remlen fifth byte 7F raises Mqtt"
                 (fn () => decodeRemainingLength
                             (bytes [0xFF,0xFF,0xFF,0xFF,0x7F], 0))
      val () = raisesMqtt "packet with a five-byte remlen raises Mqtt"
                 (fn () => decode (bytes [0x10,0xFF,0xFF,0xFF,0xFF,0x7F]))
      val () = raisesMqtt "truncated remlen raises Mqtt"
                 (fn () => decodeRemainingLength (bytes [0x80], 0))
      val () = raisesMqtt "remlen offset past the end raises Mqtt"
                 (fn () => decodeRemainingLength (bytes [0x00], 1))
      fun expiry b =
        decodeWith V5 (bytes ([0x20,0x08,0x00,0x00,0x05,0x11] @ b))
      fun ack n = CONNACK { sessionPresent = false, returnCode = 0,
                            properties = [SessionExpiryInterval n] }
      val () = checkEq "session expiry 2^31-1"
                 (ack 2147483647, expiry [0x7F,0xFF,0xFF,0xFF])
      val () = checkBytes "session expiry 2^31-1 (encode)"
                 (bytes [0x20,0x08,0x00,0x00,0x05,0x11,0x7F,0xFF,0xFF,0xFF],
                  encodeWith V5 (ack 2147483647))
      (* Not representable in a 32-bit int: Mqtt there, the value elsewhere. *)
      val () = check "session expiry FF FF FF FF is exact or Mqtt"
                 ((case expiry [0xFF,0xFF,0xFF,0xFF] of
                     CONNACK { properties = [SessionExpiryInterval n], ... } =>
                       Int.toString n = "4294967295"
                   | _ => false)
                  handle Mqtt _ => true | Overflow => false)
      val () = raisesMqtt "negative session expiry raises Mqtt"
                 (fn () => encodeWith V5 (ack ~1))

      (* ===== fields the encoder must refuse ===== *)
      val () = section "encode errors"
      val () = raisesMqtt "qos1 PUBLISH without packet id"
                 (fn () => encode (publish (QoS1, false, false, "a", NONE, "hi")))
      val () = raisesMqtt "qos2 PUBLISH without packet id"
                 (fn () => encode (publish (QoS2, false, false, "a", NONE, "hi")))
      val () = raisesMqtt "qos0 PUBLISH with packet id"
                 (fn () => encode (publish (QoS0, false, false, "a", SOME 1, "hi")))
      fun connack rc = CONNACK { sessionPresent = false, returnCode = rc,
                                 properties = [] }
      val () = raisesMqtt "CONNACK code 256" (fn () => encode (connack 256))
      val () = raisesMqtt "CONNACK code -1" (fn () => encode (connack ~1))
      val () = checkEq "CONNACK code 255 round-trips"
                 (connack 255, decode (encode (connack 255)))
      val () = raisesMqtt "SUBACK code 256"
                 (fn () => encode (SUBACK { packetId = 1, returnCodes = [0, 256],
                                            properties = [] }))
      val () = raisesMqtt "v5 UNSUBACK code 256"
                 (fn () => encodeWith V5 (UNSUBACK { packetId = 1,
                                                     returnCodes = [256],
                                                     properties = [] }))
      val () = raisesMqtt "AUTH reason 256"
                 (fn () => encodeWith V5 (AUTH { reasonCode = 256,
                                                 properties = [] }))

      (* ===== client: refusal, server DISCONNECT, id wrap ===== *)
      val () = section "client connection flag and packet ids"
      fun incoming (st, p) = #1 (Client.step (st, Client.Incoming p))
      val () = checkBool "refused CONNACK leaves it disconnected"
                 (false, Client.connected (incoming (st1, connack 5)))
      val () = checkBool "refused CONNACK clears the flag"
                 (false, Client.connected (incoming (st2, connack 5)))
      val () = checkBool "server DISCONNECT clears the flag"
                 (false, Client.connected (incoming (st2, DISCONNECT)))
      val sub = Client.Command (Client.Subscribe { filters = [("a", QoS0)] })
      fun nextIdOf st =
        (case Client.step (st, sub) of
           (_, [Client.Send (SUBSCRIBE { packetId, ... })]) => packetId
         | _ => ~1)
      fun subscribeTimes (0, st) = st
        | subscribeTimes (n, st) =
            subscribeTimes (n - 1, #1 (Client.step (st, sub)))
      val stLast = subscribeTimes (65534, st2)
      val () = checkInt "last packet id" (65535, nextIdOf stLast)
      val () = checkInt "Subscribe wraps to 1"
                 (1, nextIdOf (subscribeTimes (1, stLast)))
      val stPub = #1 (Client.step (stLast, Client.Command
              (Client.Publish { topic = "t", payload = strBytes "z",
                                qos = QoS1 })))
      val () = checkInt "Publish wraps to 1" (1, nextIdOf stPub)
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
