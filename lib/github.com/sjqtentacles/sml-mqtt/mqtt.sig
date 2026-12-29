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

  (* A small, useful subset of MQTT 5.0 properties.  Only meaningful when
     encoding/decoding with [V5]; ignored under [V311]. *)
  datatype property =
      SessionExpiryInterval of int   (* id 0x11, 4-byte value; decoding one
                                        that does not fit in [int] raises
                                        [Mqtt] *)
    | TopicAlias of int              (* id 0x23, 2-byte value *)

  type properties = property list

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

  (* ---- "Remaining Length" variable-length integer (1..4 bytes) ---- *)
  (* Encode an int in [0, 268435455] as MQTT's variable byte integer. *)
  val encodeRemainingLength : int -> Word8Vector.vector
  (* Decode a variable byte integer starting at the given offset; returns
     the value and the number of bytes consumed.  Raises [Mqtt] if it does
     not terminate within 4 bytes or runs past the end of the vector. *)
  val decodeRemainingLength : Word8Vector.vector * int -> int * int

  (* ---- packet codec ---- *)
  (* [encode] / [decode] use the MQTT 3.1.1 wire format. *)
  (* Encoding raises [Mqtt] on a field that does not fit its wire size, and on
     a PUBLISH whose [packetId] is not [NONE] exactly when [qos] is [QoS0]. *)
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
