(* demo.sml — deterministically encode a couple of packets and run a QoS1
   handshake through the pure client state machine, printing wire bytes as
   hex.  No I/O beyond stdout; fully reproducible. *)

fun hex (v : Word8Vector.vector) : string =
  let
    fun byte b =
      let val s = Int.fmt StringCvt.HEX (Word8.toInt b)
      in if String.size s = 1 then "0" ^ s else s end
  in
    String.concatWith " " (List.map byte (Word8Vector.foldr op:: [] v))
  end

open Mqtt

fun showPacket (label, pkt) =
  print (label ^ ": " ^ hex (encode pkt) ^ "\n")

(* render a single client output as a labelled hex line *)
fun showOutput out =
  case out of
    Client.Send pkt => print ("  send -> " ^ hex (encode pkt) ^ "\n")
  | Client.Delivered { topic, payload } =>
      print ("  recv <- topic=" ^ topic ^ " payload=" ^ hex payload ^ "\n")

val () = print "== encode packets ==\n"

val connectPkt =
  CONNECT { version = V311, cleanSession = true, keepAlive = 60,
            clientId = "test", properties = [] }
val publishPkt =
  PUBLISH { dup = false, qos = QoS1, retain = false, topic = "a/b",
            packetId = SOME 10, payload = Byte.stringToBytes "hi",
            properties = [] }

val () = showPacket ("CONNECT", connectPkt)
val () = showPacket ("PUBLISH", publishPkt)

val () = print "\n== QoS1 handshake (pure state machine) ==\n"

(* drive a sequence of inputs through Client.step, printing each step *)
fun drive (st, []) = st
  | drive (st, inp :: rest) =
      let
        val label =
          (case inp of
             Client.Command (Client.Connect _) => "cmd: connect"
           | Client.Command (Client.Publish _) => "cmd: publish qos1 \"hi\""
           | Client.Command (Client.Subscribe _) => "cmd: subscribe"
           | Client.Command Client.Disconnect => "cmd: disconnect"
           | Client.Incoming (CONNACK _) => "in:  CONNACK"
           | Client.Incoming (PUBACK _) => "in:  PUBACK"
           | Client.Incoming _ => "in:  packet")
        val (st', outs) = Client.step (st, inp)
        val () = print (label ^ "\n")
        val () = List.app showOutput outs
      in drive (st', rest) end

val program =
  [ Client.Command (Client.Connect { clientId = "test", cleanSession = true,
                                     keepAlive = 60 })
  , Client.Incoming (CONNACK { sessionPresent = false, returnCode = 0,
                               properties = [] })
  , Client.Command (Client.Publish { topic = "a/b",
                                     payload = Byte.stringToBytes "hi",
                                     qos = QoS1 })
  , Client.Incoming (PUBACK 1) ]

val finalSt = drive (Client.init V311, program)
val () = print ("connected: " ^ Bool.toString (Client.connected finalSt) ^ "\n")
