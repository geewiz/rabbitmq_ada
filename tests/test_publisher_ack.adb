--  SPDX-License-Identifier: MIT

with Ada.Assertions;
with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Text_IO;

with RabbitMQ.Channels;
with RabbitMQ.Client;
with RabbitMQ.Connections;
with RabbitMQ.Consuming;
with RabbitMQ.Messages;
with RabbitMQ.Queues;

procedure Test_Publisher_Ack is
   package Channels renames RabbitMQ.Channels;
   package Client renames RabbitMQ.Client;
   package Connections renames RabbitMQ.Connections;
   package Consuming renames RabbitMQ.Consuming;
   package Messages renames RabbitMQ.Messages;
   package Queues renames RabbitMQ.Queues;

   use type Client.Confirmation_Outcome;

   Host      : constant String := "127.0.0.1";
   Port_Text : constant String :=
     Ada.Environment_Variables.Value ("RABBITMQ_TEST_PORT", "5672");
   URL       : constant String :=
     "amqp://guest:guest@" & Host & ":" & Port_Text;
   Exchange  : constant String := "amq.direct";
   Payload   : constant String := "Persistent message for publisher confirm";

   Reader     : Connections.Connection;
   Reader_Ch  : Channels.Channel;
   Publisher  : Client.Confirmed_Publisher;
   Delivery   : Consuming.Delivery;
begin
   Connections.Connect
     (Conn => Reader,
      Host => Host,
      Port => Positive'Value (Port_Text));
   Channels.Open (Reader_Ch, Reader);

   declare
      Queue       : constant Queues.Queue_Info :=
        Queues.Declare_Queue
          (Ch          => Reader_Ch,
           Durable     => True,
           Exclusive   => False,
           Auto_Delete => False);
      Queue_Name  : constant String := Queue.Name (1 .. Queue.Name_Length);
      Routing_Key : constant String := "publisher-ack." & Queue_Name;
   begin
      Queues.Bind
        (Ch          => Reader_Ch,
         Queue       => Queue_Name,
         Exchange    => Exchange,
         Routing_Key => Routing_Key);
      Client.Connect (Publisher => Publisher, URL => URL);

      declare
         Outcome : constant Client.Confirmation_Outcome :=
           Client.Publish_Confirmed
             (Publisher   => Publisher,
              Exchange    => Exchange,
              Routing_Key => Routing_Key,
              Message     => Messages.Persistent_Message (Payload),
              Timeout_Ms  => 5_000);
      begin
         if Outcome /= Client.Acknowledged then
            raise Ada.Assertions.Assertion_Error with
              "Expected Acknowledged, got " & Outcome'Image;
         end if;
      end;

      if not Consuming.Get_Message
        (Ch     => Reader_Ch,
         Queue  => Queue_Name,
         Msg    => Delivery,
         No_Ack => True)
      then
         raise Ada.Assertions.Assertion_Error with
           "Confirmed message was not available on the reader connection";
      end if;

      if Messages.Get_Content (Delivery.Message) /= Payload then
         raise Ada.Assertions.Assertion_Error with
           "Confirmed message had the wrong payload: " &
           Messages.Get_Content (Delivery.Message);
      end if;

      Client.Close (Publisher);
      Queues.Delete (Reader_Ch, Queue_Name);
   exception
      when others =>
         begin
            Queues.Delete (Reader_Ch, Queue_Name);
         exception
            when Cleanup_Error : others =>
               Ada.Text_IO.Put_Line
                 (Ada.Text_IO.Standard_Error, "Queue cleanup failed: " &
                  Ada.Exceptions.Exception_Message (Cleanup_Error));
         end;
         raise;
   end;

   Channels.Close (Reader_Ch);
   Connections.Close (Reader);
end Test_Publisher_Ack;
