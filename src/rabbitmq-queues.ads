--  RabbitMQ Ada bindings - Queue management
--  Provides Ada-idiomatic queue operations

with Interfaces;
with RabbitMQ.Channels;
private with Ada.Strings.Unbounded;

package RabbitMQ.Queues is

   --  Queue declaration result
   type Queue_Info is record
      Name           : String (1 .. 256);
      Name_Length    : Natural;
      Message_Count  : Natural;
      Consumer_Count : Natural;
   end record;

   type Queue_Argument is private;
   type Argument_Table is array (Positive range <>) of Queue_Argument;
   No_Arguments : constant Argument_Table;

   --  Supply field names as UTF-8 bytes.
   function Field
     (Name : String; Value : Interfaces.Integer_64) return Queue_Argument;

   --  String values are UTF-8 bytes.
   function Field (Name : String; Value : String) return Queue_Argument;

   function Field (Name : String; Value : Boolean) return Queue_Argument;

   --  Declare a queue
   --  If Name is empty, the broker will generate a unique name
   --  Returns information about the declared queue
   --  Raises Invalid_Parameter for duplicate argument names, or names
   --  containing NUL or not between 1 and 128 bytes long.
   function Declare_Queue
     (Ch          : RabbitMQ.Channels.Channel'Class;
      Name        : String := "";
      Passive     : Boolean := False;
      Durable     : Boolean := False;
      Exclusive   : Boolean := False;
      Auto_Delete : Boolean := False;
      Arguments   : Argument_Table := No_Arguments) return Queue_Info;

   --  Bind a queue to an exchange
   procedure Bind
     (Ch          : RabbitMQ.Channels.Channel'Class;
      Queue       : String;
      Exchange    : String;
      Routing_Key : String := "");

   --  Unbind a queue from an exchange
   procedure Unbind
     (Ch          : RabbitMQ.Channels.Channel'Class;
      Queue       : String;
      Exchange    : String;
      Routing_Key : String := "");

   --  Purge all messages from a queue
   --  Returns the number of messages purged
   function Purge
     (Ch    : RabbitMQ.Channels.Channel'Class;
      Queue : String) return Natural;

   --  Delete a queue
   --  Returns the number of messages deleted
   function Delete
     (Ch        : RabbitMQ.Channels.Channel'Class;
      Queue     : String;
      If_Unused : Boolean := False;
      If_Empty  : Boolean := False) return Natural;

   --  Delete a queue (procedure version, ignores message count)
   procedure Delete
     (Ch        : RabbitMQ.Channels.Channel'Class;
      Queue     : String;
      If_Unused : Boolean := False;
      If_Empty  : Boolean := False);

private

   type Argument_Kind is (Integer_Kind, String_Kind, Boolean_Kind);

   type Queue_Argument (Kind : Argument_Kind := Boolean_Kind) is record
      Name : Ada.Strings.Unbounded.Unbounded_String;
      case Kind is
         when Integer_Kind =>
            Integer_Value : Interfaces.Integer_64;
         when String_Kind =>
            String_Value : Ada.Strings.Unbounded.Unbounded_String;
         when Boolean_Kind =>
            Boolean_Value : Boolean := False;
      end case;
   end record;

   No_Arguments : constant Argument_Table := (1 .. 0 => <>);

end RabbitMQ.Queues;
