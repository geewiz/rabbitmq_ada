--  RabbitMQ.Client - High-level AMQP client implementation

with Ada.Real_Time;
with Interfaces.C;
with System.Address_To_Access_Conversions;

with RabbitMQ.C_Binding;
with RabbitMQ.Client.Confirmation_Wait;
with RabbitMQ.Client.URLs;
with RabbitMQ.Exceptions;
with RabbitMQ.Publishing;

package body RabbitMQ.Client is

   use type SU.Unbounded_String;

   package CB renames RabbitMQ.C_Binding;
   package CW renames RabbitMQ.Client.Confirmation_Wait;

   AMQP_BASIC_ACK_METHOD  : constant CB.amqp_method_number_t := 16#003C0050#;
   AMQP_BASIC_NACK_METHOD : constant CB.amqp_method_number_t := 16#003C0078#;
   AMQP_CHANNEL_CLOSE_METHOD : constant CB.amqp_method_number_t :=
     16#00140028#;
   AMQP_CONNECTION_CLOSE_METHOD : constant CB.amqp_method_number_t :=
     16#000A0032#;
   AMQP_CONNECTION_BLOCKED_METHOD : constant CB.amqp_method_number_t :=
     16#000A003C#;
   AMQP_CONNECTION_UNBLOCKED_METHOD : constant CB.amqp_method_number_t :=
     16#000A003D#;

   ---------------------------------------------------------------------------
   --  Connection Management
   ---------------------------------------------------------------------------

   procedure Open_URL_Connection
     (Conn : out RabbitMQ.Connections.Connection;
      URL  : String;
      TLS  : TLS_Config)
   is
      Params : constant URLs.Connection_Params := URLs.Parse (URL);
   begin
      if Params.Use_TLS then
         --  TLS connection
         declare
            TLS_Opts : RabbitMQ.Connections.TLS_Options;
         begin
            TLS_Opts.CA_Cert_Path := TLS.CA_Cert;
            TLS_Opts.Client_Cert := TLS.Client_Cert;
            TLS_Opts.Client_Key := TLS.Client_Key;
            TLS_Opts.Verify_Peer := TLS.Verify_Peer;
            TLS_Opts.Verify_Hostname := TLS.Verify_Hostname;

            RabbitMQ.Connections.Connect_TLS
              (Conn         => Conn,
               Host         => SU.To_String (Params.Host),
               Port         => Params.Port,
               User         => SU.To_String (Params.User),
               Password     => SU.To_String (Params.Password),
               Virtual_Host => SU.To_String (Params.Virtual_Host),
               TLS          => TLS_Opts);
         end;
      else
         --  Plain TCP connection
         RabbitMQ.Connections.Connect
           (Conn         => Conn,
            Host         => SU.To_String (Params.Host),
            Port         => Params.Port,
            User         => SU.To_String (Params.User),
            Password     => SU.To_String (Params.Password),
            Virtual_Host => SU.To_String (Params.Virtual_Host));
      end if;
   end Open_URL_Connection;

   procedure Connect
     (C   : out Connection;
      URL : String;
      TLS : TLS_Config := No_TLS)
   is
   begin
      Open_URL_Connection (Conn => C.Conn, URL => URL, TLS => TLS);
      --  Open default channel
      RabbitMQ.Channels.Open (C.Channel, C.Conn, Number => 1);
   end Connect;

   function Is_Connected (C : Connection) return Boolean is
   begin
      return RabbitMQ.Connections.Is_Open (C.Conn)
        and then RabbitMQ.Channels.Is_Open (C.Channel);
   end Is_Connected;

   procedure Close (C : in out Connection) is
   begin
      --  Cancel any active subscription first
      if C.Subscribed then
         C.Subscribed := False;
      end if;

      --  Close channel before connection
      if RabbitMQ.Channels.Is_Open (C.Channel) then
         RabbitMQ.Channels.Close (C.Channel);
      end if;

      if RabbitMQ.Connections.Is_Open (C.Conn) then
         RabbitMQ.Connections.Close (C.Conn);
      end if;
   end Close;

   overriding procedure Finalize (C : in out Connection) is
   begin
      Close (C);
   end Finalize;

   ---------------------------------------------------------------------------
   --  Queue/Exchange Declaration
   ---------------------------------------------------------------------------

   procedure Declare_Queue
     (C           : Connection;
      Queue       : String;
      Durable     : Boolean := False;
      Exclusive   : Boolean := False;
      Auto_Delete : Boolean := False;
      Arguments   : Queues.Argument_Table := Queues.No_Arguments)
   is
      Info : RabbitMQ.Queues.Queue_Info;
      pragma Unreferenced (Info);
   begin
      Info := RabbitMQ.Queues.Declare_Queue
        (Ch          => C.Channel,
         Name        => Queue,
         Durable     => Durable,
         Exclusive   => Exclusive,
         Auto_Delete => Auto_Delete,
         Arguments   => Arguments);
   end Declare_Queue;

   function Declare_Queue
     (C           : Connection;
      Durable     : Boolean := False;
      Exclusive   : Boolean := True;
      Auto_Delete : Boolean := True;
      Arguments   : Queues.Argument_Table := Queues.No_Arguments)
      return String
   is
      Info : constant RabbitMQ.Queues.Queue_Info :=
        RabbitMQ.Queues.Declare_Queue
          (Ch          => C.Channel,
           Name        => "",
           Durable     => Durable,
           Exclusive   => Exclusive,
           Auto_Delete => Auto_Delete,
           Arguments   => Arguments);
   begin
      return Info.Name (1 .. Info.Name_Length);
   end Declare_Queue;

   procedure Declare_Exchange
     (C           : Connection;
      Exchange    : String;
      Kind        : String := RabbitMQ.Exchanges.Direct;
      Durable     : Boolean := False;
      Auto_Delete : Boolean := False)
   is
   begin
      RabbitMQ.Exchanges.Declare_Exchange
        (Ch          => C.Channel,
         Name        => Exchange,
         Kind        => Kind,
         Durable     => Durable,
         Auto_Delete => Auto_Delete);
   end Declare_Exchange;

   procedure Bind_Queue
     (C           : Connection;
      Queue       : String;
      Exchange    : String;
      Routing_Key : String := "")
   is
   begin
      RabbitMQ.Queues.Bind
        (Ch          => C.Channel,
         Queue       => Queue,
         Exchange    => Exchange,
         Routing_Key => Routing_Key);
   end Bind_Queue;

   ---------------------------------------------------------------------------
   --  Publishing
   ---------------------------------------------------------------------------

   procedure Publish
     (C       : Connection;
      Queue   : String;
      Message : String)
   is
   begin
      RabbitMQ.Publishing.Publish_To_Queue
        (Ch    => C.Channel,
         Queue => Queue,
         Data  => Message);
   end Publish;

   procedure Publish
     (C       : Connection;
      Queue   : String;
      Message : RabbitMQ.Messages.Message)
   is
   begin
      RabbitMQ.Publishing.Publish_To_Queue
        (Ch      => C.Channel,
         Queue   => Queue,
         Message => Message);
   end Publish;

   procedure Publish
     (C           : Connection;
      Exchange    : String;
      Routing_Key : String;
      Message     : String)
   is
   begin
      RabbitMQ.Publishing.Publish
        (Ch          => C.Channel,
         Exchange    => Exchange,
         Routing_Key => Routing_Key,
         Data        => Message);
   end Publish;

   procedure Publish
     (C           : Connection;
      Exchange    : String;
      Routing_Key : String;
      Message     : RabbitMQ.Messages.Message)
   is
   begin
      RabbitMQ.Publishing.Publish
        (Ch          => C.Channel,
         Exchange    => Exchange,
         Routing_Key => Routing_Key,
         Message     => Message);
   end Publish;

   procedure Open_Confirmation_Channel (Publisher : in out Confirmed_Publisher)
   is
   begin
      Channels.Open (Publisher.Channel, Publisher.Conn);

      if CB.amqp_confirm_select
           (Connections.Get_State (Publisher.Conn),
            Channels.Get_C_Channel (Publisher.Channel))
        = null
      then
         raise Exceptions.Channel_Error
            with "Failed to enable publisher confirms";
      end if;
      Publisher.Last_Sequence := 0;
   end Open_Confirmation_Channel;

   procedure Connect
     (Publisher : in out Confirmed_Publisher;
      URL       : String;
      TLS       : TLS_Config := No_TLS)
   is
   begin
      Close (Publisher);
      Open_URL_Connection (Conn => Publisher.Conn, URL => URL, TLS => TLS);
      Open_Confirmation_Channel (Publisher);
   exception
      when others =>
         Connections.Abort_Connection (Publisher.Conn);
         raise;
   end Connect;

   procedure Connect
     (Publisher    : in out Confirmed_Publisher;
      Host         : String;
      Port         : Natural;
      User         : String;
      Password     : String;
      Virtual_Host : String)
   is
   begin
      Close (Publisher);
      Connections.Connect
        (Conn         => Publisher.Conn,
         Host         => Host,
         Port         => Port,
         User         => User,
         Password     => Password,
         Virtual_Host => Virtual_Host);
      Open_Confirmation_Channel (Publisher);
   exception
      when others =>
         Connections.Abort_Connection (Publisher.Conn);
         raise;
   end Connect;

   function Wait_Frame
     (State      : CB.amqp_connection_state_t;
      Frame      : access CB.amqp_frame_t;
      Timeout_Us : Interfaces.C.long_long) return Interfaces.C.int
   with Import, Convention => C, External_Name => "rabbitmq_ada_wait_frame";

   function Decode_Confirmation
     (Method   : CB.amqp_method_t;
      Sequence : Interfaces.Unsigned_64) return CW.Event
   is
      use type Interfaces.C.int;
      use type Interfaces.Unsigned_32;
      use type Interfaces.Unsigned_64;
      use type System.Address;

      package Ack_Pointers is new System.Address_To_Access_Conversions
        (CB.amqp_basic_ack_t);
      package Nack_Pointers is new System.Address_To_Access_Conversions
        (CB.amqp_basic_nack_t);

      function Correlate
        (Tag      : Interfaces.Unsigned_64;
         Multiple : CB.amqp_boolean_t;
         Match    : CW.Event) return CW.Event
      is
      begin
         --  With one publish in flight, a cumulative confirmation covers
         --  it at the exact tag or at tag zero ("all outstanding").
         if Tag = Sequence or else (Tag = 0 and then Multiple /= 0) then
            return Match;
         end if;
         return CW.Protocol_Failure;
      end Correlate;
   begin
      if Method.decoded = System.Null_Address then
         return CW.Protocol_Failure;
      end if;

      case Method.id is
         when AMQP_BASIC_ACK_METHOD =>
            declare
               Ack : CB.amqp_basic_ack_t renames
                 Ack_Pointers.To_Pointer (Method.decoded).all;
            begin
               return Correlate
                 (Tag      => Ack.delivery_tag,
                  Multiple => Ack.multiple,
                  Match    => CW.Matching_Ack);
            end;
         when AMQP_BASIC_NACK_METHOD =>
            declare
               Nack : CB.amqp_basic_nack_t renames
                 Nack_Pointers.To_Pointer (Method.decoded).all;
            begin
               return Correlate
                 (Tag      => Nack.delivery_tag,
                  Multiple => Nack.multiple,
                  Match    => CW.Matching_Nack);
            end;
         when others =>
            return CW.Protocol_Failure;
      end case;
   end Decode_Confirmation;

   function Read_Confirmation_Event
     (State     : CB.amqp_connection_state_t;
      Channel   : CB.amqp_channel_t;
      Sequence  : Interfaces.Unsigned_64;
      Remaining : Ada.Real_Time.Time_Span) return CW.Event
   is
      use type Interfaces.Unsigned_8;
      use type Interfaces.Unsigned_16;
      use type Interfaces.Unsigned_32;

      Frame  : aliased CB.amqp_frame_t;
      Result : CW.Event := CW.Protocol_Failure;
   begin
      case Wait_Frame
        (State      => State,
         Frame      => Frame'Access,
         Timeout_Us => Interfaces.C.long_long
           (Long_Long_Float (Ada.Real_Time.To_Duration (Remaining))
            * 1_000_000.0))
      is
         when CB.amqp_status_enum_u_AMQP_STATUS_OK =>
            null;
         when CB.amqp_status_enum_u_AMQP_STATUS_TIMEOUT =>
            return CW.Timed_Out;
         when CB.amqp_status_enum_u_AMQP_STATUS_CONNECTION_CLOSED
            | CB.amqp_status_enum_u_AMQP_STATUS_SOCKET_CLOSED
            | CB.amqp_status_enum_u_AMQP_STATUS_SOCKET_ERROR
            | CB.amqp_status_enum_u_AMQP_STATUS_TCP_ERROR
            | CB.amqp_status_enum_u_AMQP_STATUS_SSL_ERROR
            | CB.amqp_status_enum_u_AMQP_STATUS_HEARTBEAT_TIMEOUT =>
            return CW.Transport_Lost;
         when others =>
            return CW.Protocol_Failure;
      end case;

      if Frame.channel = 0 then
         if Frame.frame_type = CB.AMQP_FRAME_HEARTBEAT then
            Result := CW.Other_Frame;
         elsif Frame.frame_type = CB.AMQP_FRAME_METHOD then
            case Frame.payload.method.id is
               when AMQP_CONNECTION_BLOCKED_METHOD
                  | AMQP_CONNECTION_UNBLOCKED_METHOD =>
                  Result := CW.Other_Frame;
               when AMQP_CONNECTION_CLOSE_METHOD =>
                  Result := CW.Transport_Lost;
               when others =>
                  null;
            end case;
         end if;
      elsif Frame.channel = Channel
        and then Frame.frame_type = CB.AMQP_FRAME_METHOD
      then
         if Frame.payload.method.id = AMQP_CHANNEL_CLOSE_METHOD then
            Result := CW.Transport_Lost;
         else
            Result := Decode_Confirmation (Frame.payload.method, Sequence);
         end if;
      end if;

      CB.amqp_maybe_release_buffers (State);
      return Result;
   end Read_Confirmation_Event;

   procedure Require_Open_Connection (Publisher : Confirmed_Publisher) is
   begin
      if not Connections.Is_Open (Publisher.Conn) then
         raise Exceptions.Connection_Closed
           with "Confirmed publisher is not connected";
      end if;
   end Require_Open_Connection;

   procedure Declare_Exchange
     (Publisher   : in out Confirmed_Publisher;
      Exchange    : String;
      Kind        : String := RabbitMQ.Exchanges.Direct;
      Durable     : Boolean := False;
      Auto_Delete : Boolean := False;
      Passive     : Boolean := False;
      Internal    : Boolean := False)
   is
   begin
      Require_Open_Connection (Publisher);

      RabbitMQ.Exchanges.Declare_Exchange
        (Ch          => Publisher.Channel,
         Name        => Exchange,
         Kind        => Kind,
         Passive     => Passive,
         Durable     => Durable,
         Auto_Delete => Auto_Delete,
         Internal    => Internal);
   exception
      when Exceptions.Protocol_Error | Exceptions.RabbitMQ_Error =>
         Connections.Abort_Connection (Publisher.Conn);
         raise;
   end Declare_Exchange;

   function Publish_Confirmed
     (Publisher   : in out Confirmed_Publisher;
      Exchange    : String;
      Routing_Key : String;
      Message     : RabbitMQ.Messages.Message;
      Timeout_Ms  : Positive) return Confirmation_Outcome
   is
      use type Interfaces.Unsigned_64;

      Sequence : Interfaces.Unsigned_64 renames Publisher.Last_Sequence;
      Outcome  : Confirmation_Outcome;

      function Read_Event
        (Remaining : Ada.Real_Time.Time_Span) return CW.Event
      is
      begin
         return Read_Confirmation_Event
           (State     => Connections.Get_State (Publisher.Conn),
            Channel   => Channels.Get_C_Channel (Publisher.Channel),
            Sequence  => Sequence,
            Remaining => Remaining);
      end Read_Event;
   begin
      Require_Open_Connection (Publisher);

      if Sequence = Interfaces.Unsigned_64'Last then
         raise Exceptions.Channel_Error
           with "Publisher sequence exhausted; reconnect required";
      end if;

      Publishing.Publish
        (Ch          => Publisher.Channel,
         Exchange    => Exchange,
         Routing_Key => Routing_Key,
         Message     => Message);
      Sequence := Sequence + 1;

      Outcome := CW.Await (Timeout_Ms, Read_Event'Access);
      if Outcome = Unknown then
         Connections.Abort_Connection (Publisher.Conn);
      end if;
      return Outcome;
   exception
      when Exceptions.RabbitMQ_Error =>
         Connections.Abort_Connection (Publisher.Conn);
         return Unknown;
   end Publish_Confirmed;

   procedure Close (Publisher : in out Confirmed_Publisher) is
   begin
      --  Closing the dedicated connection also closes its channel.
      Connections.Close (Publisher.Conn);
   end Close;

   ---------------------------------------------------------------------------
   --  Subscription
   ---------------------------------------------------------------------------

   procedure Subscribe
     (C       : in out Connection;
      Queue   : String;
      Handler : Message_Handler)
   is
      Tag      : constant String :=
        RabbitMQ.Consuming.Start_Consumer
          (Ch     => C.Channel,
           Queue  => Queue,
           No_Ack => True);
      Delivery : RabbitMQ.Consuming.Delivery;
      Got_Msg  : Boolean;
   begin
      C.Consumer_Tag := SU.To_Unbounded_String (Tag);
      C.Subscribed := True;

      --  Blocking consume loop
      while C.Subscribed loop
         Got_Msg := RabbitMQ.Consuming.Consume_Message
           (Ch         => C.Channel,
            Msg        => Delivery,
            Timeout_Ms => 1000);  --  Check Subscribed flag every second

         if Got_Msg then
            Handler (Delivery.Message);
         end if;
      end loop;

      --  Clean up consumer
      if SU.Length (C.Consumer_Tag) > 0 then
         RabbitMQ.Consuming.Cancel_Consumer
           (Ch           => C.Channel,
            Consumer_Tag => SU.To_String (C.Consumer_Tag));
         C.Consumer_Tag := SU.Null_Unbounded_String;
      end if;
   end Subscribe;

   procedure Subscribe
     (C       : in out Connection;
      Queue   : String;
      Handler : Ack_Message_Handler)
   is
      Tag      : constant String :=
        RabbitMQ.Consuming.Start_Consumer
          (Ch     => C.Channel,
           Queue  => Queue,
           No_Ack => False);
      Delivery     : RabbitMQ.Consuming.Delivery;
      Got_Msg      : Boolean;
      Current_Tag  : Natural := 0;

      procedure Do_Ack is
      begin
         RabbitMQ.Consuming.Ack
           (Ch           => C.Channel,
            Delivery_Tag => Current_Tag);
      end Do_Ack;

      procedure Do_Reject is
      begin
         RabbitMQ.Consuming.Reject
           (Ch             => C.Channel,
            Delivery_Tag   => Current_Tag,
            Should_Requeue => True);
      end Do_Reject;

   begin
      C.Consumer_Tag := SU.To_Unbounded_String (Tag);
      C.Subscribed := True;

      --  Blocking consume loop
      while C.Subscribed loop
         Got_Msg := RabbitMQ.Consuming.Consume_Message
           (Ch         => C.Channel,
            Msg        => Delivery,
            Timeout_Ms => 1000);

         if Got_Msg then
            Current_Tag := Delivery.Delivery_Tag;
            Handler (Delivery, Do_Ack'Access, Do_Reject'Access);
         end if;
      end loop;

      --  Clean up consumer
      if SU.Length (C.Consumer_Tag) > 0 then
         RabbitMQ.Consuming.Cancel_Consumer
           (Ch           => C.Channel,
            Consumer_Tag => SU.To_String (C.Consumer_Tag));
         C.Consumer_Tag := SU.Null_Unbounded_String;
      end if;
   end Subscribe;

   procedure Unsubscribe (C : in out Connection) is
   begin
      C.Subscribed := False;
   end Unsubscribe;

end RabbitMQ.Client;
