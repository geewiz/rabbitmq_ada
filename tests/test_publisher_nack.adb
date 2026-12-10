--  SPDX-License-Identifier: MIT

with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Text_IO;

with RabbitMQ.Channels;
with RabbitMQ.Client;
with RabbitMQ.Connections;
with RabbitMQ.Messages;
with RabbitMQ.Queues;

procedure Test_Publisher_Nack is
   pragma Assertion_Policy (Check);

   package Channels renames RabbitMQ.Channels;
   package Client renames RabbitMQ.Client;
   package Connections renames RabbitMQ.Connections;
   package Messages renames RabbitMQ.Messages;
   package Queues renames RabbitMQ.Queues;

   use type Client.Confirmation_Outcome;

   Host      : constant String := "127.0.0.1";
   Port_Text : constant String :=
     Ada.Environment_Variables.Value ("RABBITMQ_TEST_PORT", "5672");
   URL       : constant String :=
     "amqp://guest:guest@" & Host & ":" & Port_Text;
   Message   : constant Messages.Message :=
     Messages.Text_Message ("Publish to a queue with a one-message limit");

   Setup     : Connections.Connection;
   Setup_Ch  : Channels.Channel;
   Publisher : Client.Confirmed_Publisher;
begin
   Connections.Connect
     (Conn => Setup,
      Host => Host,
      Port => Positive'Value (Port_Text));
   Channels.Open (Setup_Ch, Setup);

   declare
      --  This prefix selects the fixture's reject-publish policy.
      Queue : constant Queues.Queue_Info :=
        Queues.Declare_Queue
          (Ch => Setup_Ch, Name => "gh5-confirm-capacity-publisher-nack");
      Routing_Key : constant String := Queue.Name (1 .. Queue.Name_Length);

      procedure Expect_Confirmation
        (Expected : Client.Confirmation_Outcome; Context : String);

      procedure Expect_Confirmation
        (Expected : Client.Confirmation_Outcome; Context : String)
      is
         Outcome : constant Client.Confirmation_Outcome :=
           Client.Publish_Confirmed
             (Publisher   => Publisher,
              Exchange    => "",
              Routing_Key => Routing_Key,
              Message     => Message,
              Timeout_Ms  => 5_000);
      begin
         pragma Assert
           (Outcome = Expected,
            Context & ": expected " & Expected'Image &
              ", got " & Outcome'Image);
      end Expect_Confirmation;
   begin
      begin
         Client.Connect (Publisher => Publisher, URL => URL);
         Expect_Confirmation (Client.Acknowledged, "Publish to empty queue");
         Expect_Confirmation (Client.Rejected, "Publish to full queue");
      exception
         when others =>
            begin
               Queues.Delete (Setup_Ch, Routing_Key);
            exception
               when Cleanup_Error : others =>
                  Ada.Text_IO.Put_Line
                    (Ada.Text_IO.Standard_Error, "Queue cleanup failed: " &
                     Ada.Exceptions.Exception_Message (Cleanup_Error));
            end;
            raise;
      end;

      --  Deleting the queue removes its route from the default exchange.
      Queues.Delete (Setup_Ch, Routing_Key);
      Expect_Confirmation
        (Client.Acknowledged, "Unroutable publish after rejection");
   end;

   Client.Close (Publisher);
   Channels.Close (Setup_Ch);
   Connections.Close (Setup);
end Test_Publisher_Nack;
