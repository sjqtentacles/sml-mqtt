(* mqtt.sml — MQTT 3.1.1 / 5.0 control-packet codec and a pure client
   state machine, in dependency-free Standard ML.

   Wire layout of every control packet:
     byte 1 : (packetType << 4) | flags
     then   : "Remaining Length" as a variable byte integer (1..4 bytes)
     then   : variable header + payload (Remaining Length bytes total)

   Strings are length-prefixed (2-byte big-endian length + UTF-8 bytes).
   Packet identifiers are 2-byte big-endian.  Under MQTT 5.0 the relevant
   packets carry a "properties" block: its own variable-byte-integer length
   prefix followed by id/value property pairs.  The codec is pure: no I/O,
   no FFI, no clock, no RNG. *)
structure Mqtt :> MQTT =
struct
  exception Mqtt of string

  datatype qos = QoS0 | QoS1 | QoS2
  datatype version = V311 | V5
  datatype property =
      SessionExpiryInterval of int   (* id 0x11 *)
    | TopicAlias of int              (* id 0x23 *)
  type properties = property list

  datatype packet =
      CONNECT of { version : version, cleanSession : bool, keepAlive : int,
                   clientId : string, properties : properties }
    | CONNACK of { sessionPresent : bool, returnCode : int,
                   properties : properties }
    | PUBLISH of { dup : bool, qos : qos, retain : bool, topic : string,
                   packetId : int option, payload : Word8Vector.vector,
                   properties : properties }
    | PUBACK  of int
    | PUBREC  of int
    | PUBREL  of int
    | PUBCOMP of int
    | SUBSCRIBE of { packetId : int, subscriptions : (string * qos) list,
                     properties : properties }
    | SUBACK    of { packetId : int, returnCodes : int list,
                     properties : properties }
    | UNSUBSCRIBE of { packetId : int, filters : string list,
                       properties : properties }
    | UNSUBACK    of { packetId : int, returnCodes : int list,
                       properties : properties }
    | PINGREQ
    | PINGRESP
    | DISCONNECT
    | AUTH of { reasonCode : int, properties : properties }

  (* ===================== small byte builders (int lists) ============== *)

  fun qosNum QoS0 = 0
    | qosNum QoS1 = 1
    | qosNum QoS2 = 2

  fun qosOfInt 0 = QoS0
    | qosOfInt 1 = QoS1
    | qosOfInt 2 = QoS2
    | qosOfInt _ = raise Mqtt "invalid QoS"

  (* big-endian 16-bit *)
  fun u16b n =
    if n < 0 orelse n > 0xFFFF then raise Mqtt "16-bit value out of range"
    else [(n div 256) mod 256, n mod 256]

  (* big-endian 32-bit *)
  fun u32b n =
    if n < 0 orelse n div 65536 > 0xFFFF
    then raise Mqtt "32-bit value out of range"
    else u16b (n div 65536) @ u16b (n mod 65536)

  (* one byte *)
  fun u8b n =
    if n < 0 orelse n > 0xFF then raise Mqtt "byte value out of range" else n

  (* variable byte integer (Remaining Length / property length) *)
  fun varEnc n =
    if n < 0 orelse n > 268435455 then
      raise Mqtt "variable byte integer out of range"
    else
      let
        fun loop x =
          let val e = x mod 128 and x' = x div 128
          in if x' > 0 then (e + 128) :: loop x' else [e] end
      in loop n end

  (* 2-byte length-prefixed UTF-8 string *)
  fun strb s =
    let
      val bv = Byte.stringToBytes s
      val n = Word8Vector.length bv
    in
      if n > 0xFFFF then raise Mqtt "string too long"
      else u16b n @ Word8Vector.foldr (fn (x, a) => Word8.toInt x :: a) [] bv
    end

  fun payloadBytes v = Word8Vector.foldr (fn (x, a) => Word8.toInt x :: a) [] v

  (* MQTT 5.0 property block: var-int length prefix + property pairs *)
  fun encProp (SessionExpiryInterval n) = 0x11 :: u32b n
    | encProp (TopicAlias n) = 0x23 :: u16b n

  fun encProps ps =
    let val body = List.concat (List.map encProp ps)
    in varEnc (List.length body) @ body end

  (* ============================== ENCODE ============================== *)

  (* returns (byte1, body-as-int-list); [ver] selects v3.1.1 vs v5, except
     that CONNECT follows its own protocol level, as the decoder does. *)
  fun encodeBody ver pkt =
    let
      fun propsFor V5 ps = encProps ps
        | propsFor V311 _ = []
      val props = propsFor ver
    in
      case pkt of
        CONNECT { version = pver, cleanSession, keepAlive, clientId,
                  properties } =>
          let
            val level = (case pver of V311 => 4 | V5 => 5)
            val flags = if cleanSession then 0x02 else 0x00
            val varHdr = strb "MQTT" @ [level, flags] @ u16b keepAlive
          in (0x10, varHdr @ propsFor pver properties @ strb clientId) end
      | CONNACK { sessionPresent, returnCode, properties } =>
          let val ackFlags = if sessionPresent then 1 else 0
          in (0x20, [ackFlags, u8b returnCode] @ props properties) end
      | PUBLISH { dup, qos, retain, topic, packetId, payload, properties } =>
          let
            val b1 = 0x30 + (if dup then 8 else 0) + qosNum qos * 2
                     + (if retain then 1 else 0)
            val idb =
              (case (qos, packetId) of
                 (QoS0, NONE) => []
               | (QoS0, SOME _) => raise Mqtt "QoS 0 PUBLISH with a packet id"
               | (_, SOME id) => u16b id
               | (_, NONE) => raise Mqtt "QoS 1/2 PUBLISH without a packet id")
          in (b1, strb topic @ idb @ props properties @ payloadBytes payload)
          end
      | PUBACK  id => (0x40, u16b id)
      | PUBREC  id => (0x50, u16b id)
      | PUBREL  id => (0x62, u16b id)   (* reserved flags 0010 *)
      | PUBCOMP id => (0x70, u16b id)
      | SUBSCRIBE { packetId, subscriptions, properties } =>
          let
            val subs = List.concat
              (List.map (fn (f, q) => strb f @ [qosNum q]) subscriptions)
          in (0x82, u16b packetId @ props properties @ subs) end
      | SUBACK { packetId, returnCodes, properties } =>
          (0x90, u16b packetId @ props properties
                 @ List.map u8b returnCodes)
      | UNSUBSCRIBE { packetId, filters, properties } =>
          (0xA2, u16b packetId @ props properties
                 @ List.concat (List.map strb filters))
      | UNSUBACK { packetId, returnCodes, properties } =>
          (case ver of
             V311 => (0xB0, u16b packetId)
           | V5 => (0xB0, u16b packetId @ encProps properties
                           @ List.map u8b returnCodes))
      | PINGREQ    => (0xC0, [])
      | PINGRESP   => (0xD0, [])
      | DISCONNECT => (0xE0, [])
      | AUTH { reasonCode, properties } =>
          if reasonCode = 0 andalso null properties then (0xF0, [])
          else (0xF0, u8b reasonCode :: encProps properties)
    end

  fun encodeWith ver pkt =
    let
      val (b1, body) = encodeBody ver pkt
      val rl = varEnc (List.length body)
    in Word8Vector.fromList (List.map Word8.fromInt (b1 :: rl @ body)) end

  fun encode pkt = encodeWith V311 pkt

  fun encodeRemainingLength n =
    Word8Vector.fromList (List.map Word8.fromInt (varEnc n))

  (* ============================== DECODE ============================== *)

  (* variable byte integer at [start] in [v]; returns (value, nextIndex). *)
  fun varDecodeAt (v, start) =
    let
      (* the limit is tested before a fifth byte is read or multiplied *)
      fun loop (i, mult, value) =
        if mult > 2097152 then raise Mqtt "malformed variable byte integer"
        else if i < 0 orelse i >= Word8Vector.length v
        then raise Mqtt "truncated variable byte integer"
        else
          let
            val byte = Word8.toInt (Word8Vector.sub (v, i))
            val value = value + (byte mod 128) * mult
          in
            if byte >= 128 then loop (i + 1, mult * 128, value)
            else (value, i + 1)
          end
    in loop (start, 1, 0) end

  fun decodeRemainingLength (v, off) =
    let val (value, next) = varDecodeAt (v, off)
    in (value, next - off) end

  fun decodeBody ver (ptype, flags, b) =
    let
      val blen = Word8Vector.length b
      val hasProps = (ver = V5)
      fun u8 i = Word8.toInt (Word8Vector.sub (b, i))
      fun rdU16 i = (u8 i * 256 + u8 (i + 1), i + 2)
      fun rdU32 i =
        let
          val (hi, i) = rdU16 i
          val (lo, i) = rdU16 i
          val fits = (case Int.maxInt of NONE => true
                                       | SOME m => hi <= m div 65536)
        in
          if fits then (hi * 65536 + lo, i)
          else raise Mqtt "4-byte value does not fit in int"
        end
      fun rdStr i =
        let val (len, i) = rdU16 i
            val s = Byte.unpackStringVec (Word8VectorSlice.slice (b, i, SOME len))
        in (s, i + len) end
      fun rdProps i =
        let
          val (plen, i) = varDecodeAt (b, i)
          val stop = i + plen
          fun loop (i, acc) =
            if i >= stop then (List.rev acc, i)
            else
              (case u8 i of
                 0x11 => let val (x, i2) = rdU32 (i + 1)
                         in loop (i2, SessionExpiryInterval x :: acc) end
               | 0x23 => let val (x, i2) = rdU16 (i + 1)
                         in loop (i2, TopicAlias x :: acc) end
               | _ => raise Mqtt "unknown property id")
        in loop (i, []) end
      fun maybeProps i = if hasProps then rdProps i else ([], i)
    in
      case ptype of
        1 =>
          let
            val (proto, i) = rdStr 0
            val () = if proto = "MQTT" then ()
                     else raise Mqtt "bad protocol name"
            val level = u8 i
            val pver = (case level of 4 => V311 | 5 => V5
                                    | _ => raise Mqtt "bad protocol level")
            val cflags = u8 (i + 1)
            val (keep, i) = rdU16 (i + 2)
            val (props, i) = (if level = 5 then rdProps i else ([], i))
            val (cid, _) = rdStr i
          in
            CONNECT { version = pver, cleanSession = (cflags div 2) mod 2 = 1,
                      keepAlive = keep, clientId = cid, properties = props }
          end
      | 2 =>
          let
            val ackFlags = u8 0
            val rc = u8 1
            val (props, _) = maybeProps 2
          in
            CONNACK { sessionPresent = ackFlags mod 2 = 1, returnCode = rc,
                      properties = props }
          end
      | 3 =>
          let
            val dup = (flags div 8) mod 2 = 1
            val qos = qosOfInt ((flags div 2) mod 4)
            val retain = flags mod 2 = 1
            val (topic, i) = rdStr 0
            val (pid, i) =
              (case qos of QoS0 => (NONE, i)
                         | _ => let val (id, i) = rdU16 i in (SOME id, i) end)
            val (props, i) = maybeProps i
            val payload =
              Word8VectorSlice.vector (Word8VectorSlice.slice (b, i, NONE))
          in
            PUBLISH { dup = dup, qos = qos, retain = retain, topic = topic,
                      packetId = pid, payload = payload, properties = props }
          end
      | 4 => PUBACK  (#1 (rdU16 0))
      | 5 => PUBREC  (#1 (rdU16 0))
      | 6 => PUBREL  (#1 (rdU16 0))
      | 7 => PUBCOMP (#1 (rdU16 0))
      | 8 =>
          let
            val (pid, i) = rdU16 0
            val (props, i) = maybeProps i
            fun loop (i, acc) =
              if i >= blen then List.rev acc
              else let val (f, i) = rdStr i
                       val q = qosOfInt (u8 i)
                   in loop (i + 1, (f, q) :: acc) end
          in
            SUBSCRIBE { packetId = pid, subscriptions = loop (i, []),
                        properties = props }
          end
      | 9 =>
          let
            val (pid, i) = rdU16 0
            val (props, i) = maybeProps i
            fun loop (i, acc) =
              if i >= blen then List.rev acc else loop (i + 1, u8 i :: acc)
          in
            SUBACK { packetId = pid, returnCodes = loop (i, []),
                     properties = props }
          end
      | 10 =>
          let
            val (pid, i) = rdU16 0
            val (props, i) = maybeProps i
            fun loop (i, acc) =
              if i >= blen then List.rev acc
              else let val (f, i) = rdStr i in loop (i, f :: acc) end
          in
            UNSUBSCRIBE { packetId = pid, filters = loop (i, []),
                          properties = props }
          end
      | 11 =>
          let val (pid, i) = rdU16 0
          in
            if hasProps then
              let
                val (props, i) = rdProps i
                fun loop (i, acc) =
                  if i >= blen then List.rev acc else loop (i + 1, u8 i :: acc)
              in
                UNSUBACK { packetId = pid, returnCodes = loop (i, []),
                           properties = props }
              end
            else UNSUBACK { packetId = pid, returnCodes = [], properties = [] }
          end
      | 12 => PINGREQ
      | 13 => PINGRESP
      | 14 => DISCONNECT
      | 15 =>
          if blen = 0 then AUTH { reasonCode = 0, properties = [] }
          else let val (props, _) = rdProps 1
               in AUTH { reasonCode = u8 0, properties = props } end
      | _ => raise Mqtt "unknown packet type"
    end

  fun decodeWith ver v =
    (let
       val n = Word8Vector.length v
       val () = if n < 2 then raise Mqtt "truncated packet" else ()
       val b1 = Word8.toInt (Word8Vector.sub (v, 0))
       val ptype = b1 div 16
       val flags = b1 mod 16
       val (remLen, lenBytes) = decodeRemainingLength (v, 1)
       val hdrLen = 1 + lenBytes
       val () = if hdrLen + remLen > n
                then raise Mqtt "truncated: shorter than remaining length"
                else ()
       val body =
         Word8VectorSlice.vector (Word8VectorSlice.slice (v, hdrLen, SOME remLen))
     in decodeBody ver (ptype, flags, body) end)
    handle Subscript => raise Mqtt "truncated packet"

  fun decode v = decodeWith V311 v

  (* ====================== pure client state machine =================== *)

  structure Client =
  struct
    datatype command =
        Connect of { clientId : string, cleanSession : bool, keepAlive : int }
      | Publish of { topic : string, payload : Word8Vector.vector, qos : qos }
      | Subscribe of { filters : (string * qos) list }
      | Disconnect

    datatype input = Command of command | Incoming of packet

    datatype output =
        Send of packet
      | Delivered of { topic : string, payload : Word8Vector.vector }

    (* pendingIn: inbound QoS2 messages awaiting PUBREL, keyed by packet id *)
    type state = { version : version, connected : bool, nextId : int,
                   pendingIn : (int * string * Word8Vector.vector) list }

    fun init ver =
      { version = ver, connected = false, nextId = 1, pendingIn = [] }

    fun connected ({ connected = c, ... } : state) = c

    (* packet ids run 1..65535; 0 is not a valid id *)
    fun idAfter n = if n >= 65535 then 1 else n + 1

    fun mk (v, c, n, p) =
      { version = v, connected = c, nextId = n, pendingIn = p }

    fun step (s : state, input) =
      let val { version, connected = conn, nextId, pendingIn } = s
      in
        case input of
          Command (Connect { clientId, cleanSession, keepAlive }) =>
            (s, [Send (CONNECT { version = version, cleanSession = cleanSession,
                                 keepAlive = keepAlive, clientId = clientId,
                                 properties = [] })])
        | Command (Publish { topic, payload, qos = QoS0 }) =>
            (s, [Send (PUBLISH { dup = false, qos = QoS0, retain = false,
                                 topic = topic, packetId = NONE,
                                 payload = payload, properties = [] })])
        | Command (Publish { topic, payload, qos }) =>
            (mk (version, conn, idAfter nextId, pendingIn),
             [Send (PUBLISH { dup = false, qos = qos, retain = false,
                              topic = topic, packetId = SOME nextId,
                              payload = payload, properties = [] })])
        | Command (Subscribe { filters }) =>
            (mk (version, conn, idAfter nextId, pendingIn),
             [Send (SUBSCRIBE { packetId = nextId, subscriptions = filters,
                                properties = [] })])
        | Command Disconnect =>
            (mk (version, false, nextId, pendingIn), [Send DISCONNECT])
        | Incoming (CONNACK { returnCode, ... }) =>
            (* any other code is a refusal *)
            (mk (version, returnCode = 0, nextId, pendingIn), [])
        | Incoming DISCONNECT =>
            (mk (version, false, nextId, pendingIn), [])
        | Incoming (PUBACK _)  => (s, [])
        | Incoming (PUBREC id) => (s, [Send (PUBREL id)])
        | Incoming (PUBCOMP _) => (s, [])
        | Incoming (PUBLISH { qos = QoS0, topic, payload, ... }) =>
            (s, [Delivered { topic = topic, payload = payload }])
        | Incoming (PUBLISH { qos = QoS1, topic, payload, packetId, ... }) =>
            let val id = (case packetId of SOME i => i | NONE => 0)
            in (s, [Send (PUBACK id),
                    Delivered { topic = topic, payload = payload }]) end
        | Incoming (PUBLISH { qos = QoS2, topic, payload, packetId, ... }) =>
            let val id = (case packetId of SOME i => i | NONE => 0)
            in (mk (version, conn, nextId, (id, topic, payload) :: pendingIn),
                [Send (PUBREC id)]) end
        | Incoming (PUBREL id) =>
            (case List.find (fn (i, _, _) => i = id) pendingIn of
               SOME (_, topic, payload) =>
                 (mk (version, conn, nextId,
                      List.filter (fn (i, _, _) => i <> id) pendingIn),
                  [Send (PUBCOMP id),
                   Delivered { topic = topic, payload = payload }])
             | NONE => (s, [Send (PUBCOMP id)]))
        | Incoming _ => (s, [])
      end
  end
end
