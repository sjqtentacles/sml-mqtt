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
      PayloadFormatIndicator of int                 (* 0x01 *)
    | MessageExpiryInterval of Word32.word          (* 0x02 *)
    | ContentType of string                         (* 0x03 *)
    | ResponseTopic of string                       (* 0x08 *)
    | CorrelationData of Word8Vector.vector         (* 0x09 *)
    | SubscriptionIdentifier of int                 (* 0x0B *)
    | SessionExpiryInterval of Word32.word          (* 0x11 *)
    | AssignedClientIdentifier of string            (* 0x12 *)
    | ServerKeepAlive of int                        (* 0x13 *)
    | AuthenticationMethod of string                (* 0x15 *)
    | AuthenticationData of Word8Vector.vector      (* 0x16 *)
    | RequestProblemInformation of int              (* 0x17 *)
    | WillDelayInterval of Word32.word              (* 0x18 *)
    | RequestResponseInformation of int             (* 0x19 *)
    | ResponseInformation of string                 (* 0x1A *)
    | ServerReference of string                     (* 0x1C *)
    | ReasonString of string                        (* 0x1F *)
    | ReceiveMaximum of int                         (* 0x21 *)
    | TopicAliasMaximum of int                      (* 0x22 *)
    | TopicAlias of int                             (* 0x23 *)
    | MaximumQoS of int                             (* 0x24 *)
    | RetainAvailable of int                        (* 0x25 *)
    | UserProperty of string * string               (* 0x26 *)
    | MaximumPacketSize of Word32.word              (* 0x27 *)
    | WildcardSubscriptionAvailable of int          (* 0x28 *)
    | SubscriptionIdentifierAvailable of int        (* 0x29 *)
    | SharedSubscriptionAvailable of int            (* 0x2A *)
  type properties = property list

  type subOptions = { qos : qos, noLocal : bool, retainAsPublished : bool,
                      retainHandling : int }

  fun subQos q : subOptions =
    { qos = q, noLocal = false, retainAsPublished = false, retainHandling = 0 }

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
    | SUBSCRIBE5 of { packetId : int,
                      subscriptions : (string * subOptions) list,
                      properties : properties }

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
  fun u32b w =
    List.map (fn k => Word32.toInt (Word32.andb (Word32.>> (w, k), 0wxFF)))
             [0w24, 0w16, 0w8, 0w0]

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

  (* packet identifier; 0 is not a valid one *)
  fun idb n = if n = 0 then raise Mqtt "packet id 0" else u16b n

  fun payloadBytes v = Word8Vector.foldr (fn (x, a) => Word8.toInt x :: a) [] v

  (* 2-byte length-prefixed binary data *)
  fun binb v =
    let val n = Word8Vector.length v
    in if n > 0xFFFF then raise Mqtt "binary data too long"
       else u16b n @ payloadBytes v end

  (* MQTT 5.0 property block: var-int length prefix + property pairs *)
  fun encProp (PayloadFormatIndicator x) = 0x01 :: [u8b x]
    | encProp (MessageExpiryInterval x) = 0x02 :: u32b x
    | encProp (ContentType x) = 0x03 :: strb x
    | encProp (ResponseTopic x) = 0x08 :: strb x
    | encProp (CorrelationData x) = 0x09 :: binb x
    | encProp (SubscriptionIdentifier x) = 0x0B :: varEnc x
    | encProp (SessionExpiryInterval x) = 0x11 :: u32b x
    | encProp (AssignedClientIdentifier x) = 0x12 :: strb x
    | encProp (ServerKeepAlive x) = 0x13 :: u16b x
    | encProp (AuthenticationMethod x) = 0x15 :: strb x
    | encProp (AuthenticationData x) = 0x16 :: binb x
    | encProp (RequestProblemInformation x) = 0x17 :: [u8b x]
    | encProp (WillDelayInterval x) = 0x18 :: u32b x
    | encProp (RequestResponseInformation x) = 0x19 :: [u8b x]
    | encProp (ResponseInformation x) = 0x1A :: strb x
    | encProp (ServerReference x) = 0x1C :: strb x
    | encProp (ReasonString x) = 0x1F :: strb x
    | encProp (ReceiveMaximum x) = 0x21 :: u16b x
    | encProp (TopicAliasMaximum x) = 0x22 :: u16b x
    | encProp (TopicAlias x) = 0x23 :: u16b x
    | encProp (MaximumQoS x) = 0x24 :: [u8b x]
    | encProp (RetainAvailable x) = 0x25 :: [u8b x]
    | encProp (UserProperty (k, v)) = 0x26 :: strb k @ strb v
    | encProp (MaximumPacketSize x) = 0x27 :: u32b x
    | encProp (WildcardSubscriptionAvailable x) = 0x28 :: [u8b x]
    | encProp (SubscriptionIdentifierAvailable x) = 0x29 :: [u8b x]
    | encProp (SharedSubscriptionAvailable x) = 0x2A :: [u8b x]

  fun encProps ps =
    let val body = List.concat (List.map encProp ps)
    in varEnc (List.length body) @ body end

  (* the options byte of a subscription *)
  fun subOptByte ver ({ qos, noLocal, retainAsPublished, retainHandling }
                      : subOptions) =
    if retainHandling < 0 orelse retainHandling > 2
    then raise Mqtt "retain handling out of range"
    else
      let val extra = (if noLocal then 4 else 0)
                      + (if retainAsPublished then 8 else 0)
                      + retainHandling * 16
      in
        if ver = V311 andalso extra <> 0
        then raise Mqtt "subscription options need MQTT 5.0"
        else qosNum qos + extra
      end

  (* no option but the QoS is set *)
  fun plain (_, { noLocal, retainAsPublished, retainHandling, ... } : subOptions) =
    not noLocal andalso not retainAsPublished andalso retainHandling = 0

  fun withOpts (f, q) = (f, subQos q)

  fun nonEmpty [] = raise Mqtt "no topic filter"
    | nonEmpty xs = xs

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
            val pid =
              (case (qos, packetId) of
                 (QoS0, NONE) => []
               | (QoS0, SOME _) => raise Mqtt "QoS 0 PUBLISH with a packet id"
               | (_, SOME id) => idb id
               | (_, NONE) => raise Mqtt "QoS 1/2 PUBLISH without a packet id")
          in (b1, strb topic @ pid @ props properties @ payloadBytes payload)
          end
      | PUBACK  id => (0x40, idb id)
      | PUBREC  id => (0x50, idb id)
      | PUBREL  id => (0x62, idb id)   (* reserved flags 0010 *)
      | PUBCOMP id => (0x70, idb id)
      | SUBSCRIBE { packetId, subscriptions, properties } =>
          encodeBody ver
            (SUBSCRIBE5 { packetId = packetId, properties = properties,
                          subscriptions = List.map withOpts subscriptions })
      | SUBSCRIBE5 { packetId, subscriptions, properties } =>
          let
            val subs = List.concat
              (List.map (fn (f, opts) => strb f @ [subOptByte ver opts])
                        (nonEmpty subscriptions))
          in (0x82, idb packetId @ props properties @ subs) end
      | SUBACK { packetId, returnCodes, properties } =>
          (0x90, idb packetId @ props properties
                 @ List.map u8b returnCodes)
      | UNSUBSCRIBE { packetId, filters, properties } =>
          (0xA2, idb packetId @ props properties
                 @ List.concat (List.map strb (nonEmpty filters)))
      | UNSUBACK { packetId, returnCodes, properties } =>
          (case ver of
             V311 => (0xB0, idb packetId)
           | V5 => (0xB0, idb packetId @ encProps properties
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

  (* variable byte integer at [start] in [v]; returns (value, nextIndex).
     MQTT 5.0 requires the shortest form, which [minimal] checks. *)
  fun varDecodeAt minimal (v, start) =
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
            else if minimal andalso byte = 0 andalso i > start
            then raise Mqtt "variable byte integer is not minimal"
            else (value, i + 1)
          end
    in loop (start, 1, 0) end

  fun decodeRemainingLength (v, off) =
    let val (value, next) = varDecodeAt false (v, off)
    in (value, next - off) end

  fun decodeBody ver (ptype, flags, b) =
    let
      val blen = Word8Vector.length b
      val hasProps = (ver = V5)
      fun u8 i = Word8.toInt (Word8Vector.sub (b, i))
      fun rdU8 i = (u8 i, i + 1)
      fun rdU16 i = (u8 i * 256 + u8 (i + 1), i + 2)
      fun rdU32 i =
        let
          fun add (k, w) = Word32.orb (Word32.<< (w, 0w8), Word32.fromInt (u8 k))
        in (List.foldl add 0w0 [i, i + 1, i + 2, i + 3], i + 4) end
      fun rdVar i = varDecodeAt true (b, i)
      fun rdSlice i =
        let val (len, i) = rdU16 i
        in (Word8VectorSlice.slice (b, i, SOME len), i + len) end
      fun rdStr i =
        let val (s, i) = rdSlice i in (Byte.unpackStringVec s, i) end
      fun rdBin i =
        let val (s, i) = rdSlice i in (Word8VectorSlice.vector s, i) end
      fun rdPair i =
        let val (k, i) = rdStr i
            val (v, i) = rdStr i
        in ((k, v), i) end
      fun rdId i =
        let val (id, i) = rdU16 i
        in if id = 0 then raise Mqtt "packet id 0" else (id, i) end
      (* the packet must end at [i] *)
      fun finish i =
        if i = blen then () else raise Mqtt "bytes after the last field"
      fun rdProps i =
        let
          val (plen, i) = rdVar i
          val stop = i + plen
          fun loop (i, acc) =
            if i = stop then (List.rev acc, i)
            else if i > stop then raise Mqtt "property runs past its block"
            else
              let
                fun get (con, rd) =
                  let val (x, i) = rd (i + 1) in loop (i, con x :: acc) end
              in
                case u8 i of
                 0x01 => get (PayloadFormatIndicator, rdU8)
               | 0x02 => get (MessageExpiryInterval, rdU32)
               | 0x03 => get (ContentType, rdStr)
               | 0x08 => get (ResponseTopic, rdStr)
               | 0x09 => get (CorrelationData, rdBin)
               | 0x0B => get (SubscriptionIdentifier, rdVar)
               | 0x11 => get (SessionExpiryInterval, rdU32)
               | 0x12 => get (AssignedClientIdentifier, rdStr)
               | 0x13 => get (ServerKeepAlive, rdU16)
               | 0x15 => get (AuthenticationMethod, rdStr)
               | 0x16 => get (AuthenticationData, rdBin)
               | 0x17 => get (RequestProblemInformation, rdU8)
               | 0x18 => get (WillDelayInterval, rdU32)
               | 0x19 => get (RequestResponseInformation, rdU8)
               | 0x1A => get (ResponseInformation, rdStr)
               | 0x1C => get (ServerReference, rdStr)
               | 0x1F => get (ReasonString, rdStr)
               | 0x21 => get (ReceiveMaximum, rdU16)
               | 0x22 => get (TopicAliasMaximum, rdU16)
               | 0x23 => get (TopicAlias, rdU16)
               | 0x24 => get (MaximumQoS, rdU8)
               | 0x25 => get (RetainAvailable, rdU8)
               | 0x26 => get (UserProperty, rdPair)
               | 0x27 => get (MaximumPacketSize, rdU32)
               | 0x28 => get (WildcardSubscriptionAvailable, rdU8)
               | 0x29 => get (SubscriptionIdentifierAvailable, rdU8)
               | 0x2A => get (SharedSubscriptionAvailable, rdU8)
               | _ => raise Mqtt "unknown property id"
              end
        in
          if stop > blen then raise Mqtt "truncated properties"
          else loop (i, [])
        end
      (* The reason code and properties that MQTT 5.0 allows at the end of an
         acknowledgement or DISCONNECT; checked, but not part of [packet]. *)
      fun skipReason i =
        if hasProps andalso blen > i + 1 then finish (#2 (rdProps (i + 1)))
        else if hasProps andalso blen = i + 1 then ()   (* reason code only *)
        else finish i
      fun ack con =
        let val (id, i) = rdId 0 in skipReason i; con id end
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
            fun flag bit = (cflags div bit) mod 2 = 1
            val will = flag 4
            val willQos = (cflags div 8) mod 4
            val () =
              if flag 1 orelse willQos = 3
                 orelse not will andalso (cflags div 8) mod 8 <> 0
                 orelse level = 4 andalso flag 64 andalso not (flag 128)
              then raise Mqtt "bad CONNECT flags" else ()
            val (keep, i) = rdU16 (i + 2)
            val (props, i) = (if level = 5 then rdProps i else ([], i))
            val (cid, i) = rdStr i
            (* will, user name and password are checked, but not returned *)
            fun skip rd i = #2 (rd i)
            val i = if will andalso level = 5 then skip rdProps i else i
            val i = if will then skip rdBin (skip rdStr i) else i
            val i = if flag 128 then skip rdStr i else i
            val i = if flag 64 then skip rdBin i else i
            val () = finish i
          in
            CONNECT { version = pver, cleanSession = flag 2,
                      keepAlive = keep, clientId = cid, properties = props }
          end
      | 2 =>
          let
            val ackFlags = u8 0
            val rc = u8 1
            val () = if ackFlags > 1 then raise Mqtt "bad CONNACK flags" else ()
            val (props, i) = maybeProps 2
            val () = finish i
          in
            CONNACK { sessionPresent = ackFlags = 1, returnCode = rc,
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
                         | _ => let val (id, i) = rdId i in (SOME id, i) end)
            val (props, i) = maybeProps i
            val payload =
              Word8VectorSlice.vector (Word8VectorSlice.slice (b, i, NONE))
          in
            PUBLISH { dup = dup, qos = qos, retain = retain, topic = topic,
                      packetId = pid, payload = payload, properties = props }
          end
      | 4 => ack PUBACK
      | 5 => ack PUBREC
      | 6 => ack PUBREL
      | 7 => ack PUBCOMP
      | 8 =>
          let
            val (pid, i) = rdId 0
            val (props, i) = maybeProps i
            fun loop (i, acc) =
              if i >= blen then List.rev acc
              else let val (f, i) = rdStr i
                       val x = u8 i
                       val () = if x >= (if hasProps then 48 else 4)
                                then raise Mqtt "bad subscription options"
                                else ()
                       val opts = { qos = qosOfInt (x mod 4),
                                    noLocal = (x div 4) mod 2 = 1,
                                    retainAsPublished = (x div 8) mod 2 = 1,
                                    retainHandling = x div 16 }
                   in loop (i + 1, (f, opts) :: acc) end
            val subs = nonEmpty (loop (i, []))
          in
            if List.all plain subs
            then SUBSCRIBE { packetId = pid, properties = props,
                             subscriptions = List.map (fn (f, opts) =>
                                                         (f, #qos opts)) subs }
            else SUBSCRIBE5 { packetId = pid, subscriptions = subs,
                              properties = props }
          end
      | 9 =>
          let
            val (pid, i) = rdId 0
            val (props, i) = maybeProps i
            fun loop (i, acc) =
              if i >= blen then List.rev acc else loop (i + 1, u8 i :: acc)
          in
            SUBACK { packetId = pid, returnCodes = loop (i, []),
                     properties = props }
          end
      | 10 =>
          let
            val (pid, i) = rdId 0
            val (props, i) = maybeProps i
            fun loop (i, acc) =
              if i >= blen then List.rev acc
              else let val (f, i) = rdStr i in loop (i, f :: acc) end
          in
            UNSUBSCRIBE { packetId = pid, filters = nonEmpty (loop (i, [])),
                          properties = props }
          end
      | 11 =>
          let val (pid, i) = rdId 0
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
            else
              (finish i;
               UNSUBACK { packetId = pid, returnCodes = [], properties = [] })
          end
      | 12 => (finish 0; PINGREQ)
      | 13 => (finish 0; PINGRESP)
      | 14 => (skipReason 0; DISCONNECT)
      | 15 =>
          if blen = 0 then AUTH { reasonCode = 0, properties = [] }
          else let val (props, i) = rdProps 1
                   val () = finish i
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
       (* the flags of every type but PUBLISH are fixed *)
       val () = if ptype = 3 then ()
                else if flags = (case ptype of 6 => 2 | 8 => 2 | 10 => 2 | _ => 0)
                then ()
                else raise Mqtt "bad fixed-header flags"
       val (remLen, hdrLen) = varDecodeAt (ver = V5) (v, 1)
       val () = if hdrLen + remLen > n
                then raise Mqtt "truncated: shorter than remaining length"
                else if hdrLen + remLen < n
                then raise Mqtt "bytes after the packet"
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
             [Send (SUBSCRIBE { packetId = nextId,
                                subscriptions = filters,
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
