--  RabbitMQ Ada bindings - Queue management implementation

with Interfaces.C;
with RabbitMQ.C_Binding;
with RabbitMQ.Exceptions;

package body RabbitMQ.Queues is

   package CB renames C_Binding;
   package SU renames Ada.Strings.Unbounded;

   use type SU.Unbounded_String;
   use type Interfaces.C.size_t;
   use type CB.amqp_response_type_enum;

   --  Helper to create amqp_bytes_t from a char_array
   --  The char_array must remain valid for the duration of use
   function To_Bytes
     (C_Str : Interfaces.C.char_array) return CB.amqp_bytes_t
   is
      Len : constant Interfaces.C.size_t := Interfaces.C.To_Ada (C_Str)'Length;
   begin
      if Len = 0 then
         return CB.amqp_empty_bytes;
      end if;
      return (len   => Len,
              bytes => C_Str (C_Str'First)'Address);
   end To_Bytes;

   --  Helper to convert amqp_bytes_t to Ada String
   function From_Bytes (B : CB.amqp_bytes_t) return String is
   begin
      if B.len = 0 then
         return "";
      end if;
      declare
         Len : constant Natural := Natural (B.len);
         subtype Bounded_String is String (1 .. Len);
         Result : Bounded_String
           with Import, Address => B.bytes;
      begin
         return Result;
      end;
   end From_Bytes;

   --  Helper to check RPC reply and raise exception on error
   procedure Check_RPC_Reply
     (State   : CB.amqp_connection_state_t;
      Context : String)
   is
      Reply : constant CB.amqp_rpc_reply_t := CB.amqp_get_rpc_reply (State);
   begin
      case Reply.reply_type is
         when CB.AMQP_RESPONSE_NORMAL =>
            null;  --  Success

         when CB.AMQP_RESPONSE_NONE =>
            raise Exceptions.Protocol_Error
              with Context & ": missing RPC reply";

         when CB.AMQP_RESPONSE_LIBRARY_EXCEPTION =>
            raise Exceptions.RabbitMQ_Error
              with Context & ": library error";

         when CB.AMQP_RESPONSE_SERVER_EXCEPTION =>
            raise Exceptions.Protocol_Error
              with Context & ": server exception";
      end case;
   end Check_RPC_Reply;

   --  Helper to convert Boolean to amqp_boolean_t
   function To_Bool (B : Boolean) return CB.amqp_boolean_t is
   begin
      if B then
         return 1;
      else
         return 0;
      end if;
   end To_Bool;

   function Field
     (Name : String; Value : Interfaces.Integer_64) return Queue_Argument
   is (Kind          => Integer_Kind,
       Name          => SU.To_Unbounded_String (Name),
       Integer_Value => Value);

   function Field (Name : String; Value : String) return Queue_Argument
   is (Kind         => String_Kind,
       Name         => SU.To_Unbounded_String (Name),
       String_Value => SU.To_Unbounded_String (Value));

   function Field (Name : String; Value : Boolean) return Queue_Argument
   is (Kind          => Boolean_Kind,
       Name          => SU.To_Unbounded_String (Name),
       Boolean_Value => Value);

   function Validated_Byte_Count (Arguments : Argument_Table) return Natural;

   function Validated_Byte_Count (Arguments : Argument_Table) return Natural is
      MAX_KEY_LENGTH : constant := 128;
      Count          : Natural := 0;
   begin
      for Index in Arguments'Range loop
         declare
            Arg        : Queue_Argument renames Arguments (Index);
            Key_Length : constant Natural := SU.Length (Arg.Name);
         begin
            if Key_Length not in 1 .. MAX_KEY_LENGTH
              or else SU.Index (Arg.Name, (1 => ASCII.NUL)) /= 0
            then
               raise Exceptions.Invalid_Parameter
                 with "Queue argument name must be 1-128 bytes without NUL";
            end if;

            for Previous in Arguments'First .. Index - 1 loop
               if Arguments (Previous).Name = Arg.Name then
                  raise Exceptions.Invalid_Parameter
                    with
                      "Duplicate queue argument: " & SU.To_String (Arg.Name);
               end if;
            end loop;

            Count := Count + Key_Length;
            if Arg.Kind = String_Kind then
               Count := Count + SU.Length (Arg.String_Value);
            end if;
         end;
      end loop;
      return Count;
   end Validated_Byte_Count;

   -------------------
   -- Declare_Queue --
   -------------------

   function Declare_Queue
     (Ch          : RabbitMQ.Channels.Channel'Class;
      Name        : String := "";
      Passive     : Boolean := False;
      Durable     : Boolean := False;
      Exclusive   : Boolean := False;
      Auto_Delete : Boolean := False;
      Arguments   : Argument_Table := No_Arguments) return Queue_Info
   is
      State  : constant CB.amqp_connection_state_t :=
        Channels.Get_Connection_State (Ch);
      Chan   : constant CB.amqp_channel_t := Channels.Get_C_Channel (Ch);
      Result : access CB.amqp_queue_declare_ok_t;
      Info   : Queue_Info := (Name           => (others => ' '),
                              Name_Length    => 0,
                              Message_Count  => 0,
                              Consumer_Count => 0);

      --  Stack-allocated C string - remains valid for this scope
      C_Name : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Name);

      type Table_Entries is
        array (Positive range <>) of aliased CB.amqp_table_entry_t
      with Convention => C;

      Entry_Count : constant Interfaces.C.int :=
        Interfaces.C.int (Arguments'Length);
      Entries     : Table_Entries (Arguments'Range);
      Storage     :
        Interfaces.C.char_array
          (1 .. Interfaces.C.size_t (Validated_Byte_Count (Arguments)));
      Used        : Natural := 0;
      C_Arguments : CB.amqp_table_t := CB.amqp_empty_table;

      function Store_Bytes (Text : SU.Unbounded_String) return CB.amqp_bytes_t
      is
         Length : constant Natural := SU.Length (Text);
      begin
         if Length = 0 then
            return CB.amqp_empty_bytes;
         end if;

         declare
            First : constant Interfaces.C.size_t :=
              Interfaces.C.size_t (Used + 1);
         begin
            Used := Used + Length;
            Storage (First .. Interfaces.C.size_t (Used)) :=
              Interfaces.C.To_C
                (Item => SU.To_String (Text), Append_Nul => False);
            return
              (len   => Interfaces.C.size_t (Length),
               bytes => Storage (First)'Address);
         end;
      end Store_Bytes;

      function To_Field_Value
        (Arg : Queue_Argument) return CB.amqp_field_value_t is
      begin
         case Arg.Kind is
            when Integer_Kind =>
               return
                 (kind  =>
                    Interfaces.Unsigned_8
                      (CB.amqp_field_value_kind_t_AMQP_FIELD_KIND_I64),
                  value => (discr => 7, i64 => Arg.Integer_Value));

            when String_Kind  =>
               return
                 (kind  =>
                    Interfaces.Unsigned_8
                      (CB.amqp_field_value_kind_t_AMQP_FIELD_KIND_UTF8),
                  value =>
                    (discr => 12, bytes => Store_Bytes (Arg.String_Value)));

            when Boolean_Kind =>
               return
                 (kind  =>
                    Interfaces.Unsigned_8
                      (CB.amqp_field_value_kind_t_AMQP_FIELD_KIND_BOOLEAN),
                  value =>
                    (discr => 0, boolean => To_Bool (Arg.Boolean_Value)));
         end case;
      end To_Field_Value;
   begin
      if Arguments'Length /= 0 then
         for Index in Arguments'Range loop
            Entries (Index).key := Store_Bytes (Arguments (Index).Name);
            Entries (Index).value := To_Field_Value (Arguments (Index));
         end loop;

         --  The synchronous RPC borrows the entries and byte storage.
         C_Arguments :=
           (num_entries => Entry_Count,
            entries     => Entries (Entries'First)'Unchecked_Access);
      end if;

      Result := CB.amqp_queue_declare
        (state       => State,
         channel     => Chan,
         queue       => To_Bytes (C_Name),
         passive     => To_Bool (Passive),
         durable     => To_Bool (Durable),
         exclusive   => To_Bool (Exclusive),
         auto_delete => To_Bool (Auto_Delete),
         arguments   => C_Arguments);

      Check_RPC_Reply (State, "Failed to declare queue");

      if Result /= null then
         declare
            Queue_Name : constant String := From_Bytes (Result.queue);
         begin
            Info.Name_Length := Natural'Min (Queue_Name'Length, 256);
            Info.Name (1 .. Info.Name_Length) :=
              Queue_Name (Queue_Name'First ..
                          Queue_Name'First + Info.Name_Length - 1);
         end;
         Info.Message_Count := Natural (Result.message_count);
         Info.Consumer_Count := Natural (Result.consumer_count);
      end if;

      return Info;
   end Declare_Queue;

   ----------
   -- Bind --
   ----------

   procedure Bind
     (Ch          : RabbitMQ.Channels.Channel'Class;
      Queue       : String;
      Exchange    : String;
      Routing_Key : String := "")
   is
      State  : constant CB.amqp_connection_state_t :=
        Channels.Get_Connection_State (Ch);
      Chan   : constant CB.amqp_channel_t := Channels.Get_C_Channel (Ch);
      Result : access CB.amqp_queue_bind_ok_t;
      pragma Unreferenced (Result);

      --  Stack-allocated C strings
      C_Queue       : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Queue);
      C_Exchange    : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Exchange);
      C_Routing_Key : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Routing_Key);
   begin
      Result := CB.amqp_queue_bind
        (state       => State,
         channel     => Chan,
         queue       => To_Bytes (C_Queue),
         exchange    => To_Bytes (C_Exchange),
         routing_key => To_Bytes (C_Routing_Key),
         arguments   => CB.amqp_empty_table);

      Check_RPC_Reply (State, "Failed to bind queue");
   end Bind;

   ------------
   -- Unbind --
   ------------

   procedure Unbind
     (Ch          : RabbitMQ.Channels.Channel'Class;
      Queue       : String;
      Exchange    : String;
      Routing_Key : String := "")
   is
      State  : constant CB.amqp_connection_state_t :=
        Channels.Get_Connection_State (Ch);
      Chan   : constant CB.amqp_channel_t := Channels.Get_C_Channel (Ch);
      Result : access CB.amqp_queue_unbind_ok_t;
      pragma Unreferenced (Result);

      --  Stack-allocated C strings
      C_Queue       : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Queue);
      C_Exchange    : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Exchange);
      C_Routing_Key : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Routing_Key);
   begin
      Result := CB.amqp_queue_unbind
        (state       => State,
         channel     => Chan,
         queue       => To_Bytes (C_Queue),
         exchange    => To_Bytes (C_Exchange),
         routing_key => To_Bytes (C_Routing_Key),
         arguments   => CB.amqp_empty_table);

      Check_RPC_Reply (State, "Failed to unbind queue");
   end Unbind;

   -----------
   -- Purge --
   -----------

   function Purge
     (Ch    : RabbitMQ.Channels.Channel'Class;
      Queue : String) return Natural
   is
      State  : constant CB.amqp_connection_state_t :=
        Channels.Get_Connection_State (Ch);
      Chan   : constant CB.amqp_channel_t := Channels.Get_C_Channel (Ch);
      Result : access CB.amqp_queue_purge_ok_t;

      --  Stack-allocated C string
      C_Queue : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Queue);
   begin
      Result := CB.amqp_queue_purge
        (state   => State,
         channel => Chan,
         queue   => To_Bytes (C_Queue));

      Check_RPC_Reply (State, "Failed to purge queue");

      if Result /= null then
         return Natural (Result.message_count);
      else
         return 0;
      end if;
   end Purge;

   ------------
   -- Delete --
   ------------

   function Delete
     (Ch        : RabbitMQ.Channels.Channel'Class;
      Queue     : String;
      If_Unused : Boolean := False;
      If_Empty  : Boolean := False) return Natural
   is
      State  : constant CB.amqp_connection_state_t :=
        Channels.Get_Connection_State (Ch);
      Chan   : constant CB.amqp_channel_t := Channels.Get_C_Channel (Ch);
      Result : access CB.amqp_queue_delete_ok_t;

      --  Stack-allocated C string
      C_Queue : aliased constant Interfaces.C.char_array :=
        Interfaces.C.To_C (Queue);
   begin
      Result := CB.amqp_queue_delete
        (state     => State,
         channel   => Chan,
         queue     => To_Bytes (C_Queue),
         if_unused => To_Bool (If_Unused),
         if_empty  => To_Bool (If_Empty));

      Check_RPC_Reply (State, "Failed to delete queue");

      if Result /= null then
         return Natural (Result.message_count);
      else
         return 0;
      end if;
   end Delete;

   procedure Delete
     (Ch        : RabbitMQ.Channels.Channel'Class;
      Queue     : String;
      If_Unused : Boolean := False;
      If_Empty  : Boolean := False)
   is
      Ignored : Natural;
      pragma Unreferenced (Ignored);
   begin
      Ignored := Delete (Ch, Queue, If_Unused, If_Empty);
   end Delete;

end RabbitMQ.Queues;
