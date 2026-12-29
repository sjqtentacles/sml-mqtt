(* mqtt.sig — MQTT 3.1.1 / 5.0 control-packet codec and a pure client
   state machine, in dependency-free Standard ML.

   Everything on the wire is a [Word8Vector.vector].  The codec is pure:
   no I/O, no FFI, no clock, no RNG.  The transport is injected by the
   caller — the client is modelled as a pure step function over a state
   value (see substructure [Client]). *)
signature MQTT =
sig
  (* Raised on malformed / truncated / out-of-range packet data. *)
  exception Mqtt of string

  (* Quality-of-Service level. *)
  datatype qos = QoS0 | QoS1 | QoS2

  (* Protocol level carried in CONNECT: V311 = 4 (MQTT 3.1.1),
     V5 = 5 (MQTT 5.0).  It also selects the wire format used by
     [encodeWith] / [decodeWith] (only v5 carries a properties block). *)
  datatype version = V311 | V5

  (* The MQTT 5.0 properties (section 2.2.2.2).  Only meaningful when
     encoding/decoding with [V5]; ignored under [V311].  4-byte values are
     words because they do not all fit in [int]: a session expiry of
     0wxFFFFFFFF means that the session never expires.  Whether a property may
     appear in a given packet, or twice, is not checked. *)
  datatype property =
      PayloadFormatIndicator of int                 (* 0x01, byte *)
    | MessageExpiryInterval of Word32.word          (* 0x02, 4 bytes *)
    | ContentType of string                         (* 0x03, string *)
    | ResponseTopic of string                       (* 0x08, string *)
    | CorrelationData of Word8Vector.vector         (* 0x09, binary data *)
    | SubscriptionIdentifier of int                 (* 0x0B, variable byte integer *)
    | SessionExpiryInterval of Word32.word          (* 0x11, 4 bytes *)
    | AssignedClientIdentifier of string            (* 0x12, string *)
    | ServerKeepAlive of int                        (* 0x13, 2 bytes *)
    | AuthenticationMethod of string                (* 0x15, string *)
    | AuthenticationData of Word8Vector.vector      (* 0x16, binary data *)
    | RequestProblemInformation of int              (* 0x17, byte *)
    | WillDelayInterval of Word32.word              (* 0x18, 4 bytes *)
    | RequestResponseInformation of int             (* 0x19, byte *)
    | ResponseInformation of string                 (* 0x1A, string *)
    | ServerReference of string                     (* 0x1C, string *)
    | ReasonString of string                        (* 0x1F, string *)
    | ReceiveMaximum of int                         (* 0x21, 2 bytes *)
    | TopicAliasMaximum of int                      (* 0x22, 2 bytes *)
    | TopicAlias of int                             (* 0x23, 2 bytes *)
    | MaximumQoS of int                             (* 0x24, byte *)
    | RetainAvailable of int                        (* 0x25, byte *)
    | UserProperty of string * string               (* 0x26, name, value *)
    | MaximumPacketSize of Word32.word              (* 0x27, 4 bytes *)
    | WildcardSubscriptionAvailable of int          (* 0x28, byte *)
    | SubscriptionIdentifierAvailable of int        (* 0x29, byte *)
    | SharedSubscriptionAvailable of int            (* 0x2A, byte *)

  type properties = property list

  (* The options of one subscription.  Only [qos] exists under [V311]: the
     others must then be false, false and 0.  [retainHandling] is 0..2. *)
  type subOptions = { qos : qos, noLocal : bool, retainAsPublished : bool,
                      retainHandling : int }

  (* the given QoS with every other option off *)
  val subQos : qos -> subOptions

  (* Control packets, modelled structurally.  [packetId] is present only
     where the protocol uses one.  [properties] fields are emitted only
     under [V5]; for CONNECT that is the packet's own [version], whatever
     version the codec is given. *)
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
    (* A SUBSCRIBE that sets an MQTT 5.0 option other than the QoS.  Decoding
       gives [SUBSCRIBE] when no subscription in the packet does; encoding
       takes either. *)
    | SUBSCRIBE5 of { packetId : int,
                      subscriptions : (string * subOptions) list,
                      properties : properties }

  (* ---- "Remaining Length" variable-length integer (1..4 bytes) ---- *)
  (* Encode an int in [0, 268435455] as MQTT's variable byte integer. *)
  val encodeRemainingLength : int -> Word8Vector.vector
  (* Decode a variable byte integer starting at the given offset; returns
     the value and the number of bytes consumed.  Raises [Mqtt] if it does
     not terminate within 4 bytes or runs past the end of the vector.  A form
     longer than needed is accepted here, but not by [decodeWith V5]. *)
  val decodeRemainingLength : Word8Vector.vector * int -> int * int

  (* ---- packet codec ---- *)
  (* [encode] / [decode] use the MQTT 3.1.1 wire format. *)
  (* Encoding raises [Mqtt] on a field that does not fit its wire size, and on
     a PUBLISH whose [packetId] is not [NONE] exactly when [qos] is [QoS0], on
     packet id 0 and on an empty list of subscriptions or filters.
     The vector to decode must hold exactly one packet.  To take packets from a
     longer one, note that the packet at offset [i] has [1 + used + len] bytes,
     where [(len, used) = decodeRemainingLength (v, i + 1)].  Decoding skips, without an error,
     what [packet] has no field for: the will, user name and password of a
     CONNECT, and the MQTT 5.0 reason code and properties of a PUBACK, PUBREC,
     PUBREL, PUBCOMP or DISCONNECT. *)
  val encode : packet -> Word8Vector.vector
  val decode : Word8Vector.vector -> packet

  (* Version-parameterised codec.  [encode = encodeWith V311] and
     [decode = decodeWith V311].  Under [V5] the relevant packets carry a
     properties block. *)
  val encodeWith : version -> packet -> Word8Vector.vector
  val decodeWith : version -> Word8Vector.vector -> packet

  (* A pure, deterministic MQTT client.  The transport is injected: feed it
     commands and incoming packets, get back the packets to send (and any
     delivered application messages).  Packet identifiers are allocated
     deterministically from the state. *)
  structure Client :
  sig
    type state

    datatype command =
        Connect of { clientId : string, cleanSession : bool, keepAlive : int }
      | Publish of { topic : string, payload : Word8Vector.vector, qos : qos }
      | Subscribe of { filters : (string * qos) list }
      | Disconnect

    datatype input =
        Command of command
      | Incoming of packet

    datatype output =
        Send of packet
      | Delivered of { topic : string, payload : Word8Vector.vector }

    (* Initial, disconnected client state for the given protocol version. *)
    val init : version -> state

    (* True from an accepting CONNACK (code 0) until a DISCONNECT is sent or
       received. *)
    val connected : state -> bool

    (* The pure transition: given the current state and an input, produce the
       next state and the ordered list of outputs (packets to transmit and/or
       application messages delivered). *)
    val step : state * input -> state * output list
  end
end
