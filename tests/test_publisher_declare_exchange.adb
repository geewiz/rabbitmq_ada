--  SPDX-License-Identifier: MIT

with Ada.Assertions;
with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Numerics.Discrete_Random;
with Ada.Text_IO;

with RabbitMQ.Channels;
with RabbitMQ.Client;
with RabbitMQ.Connections;
with RabbitMQ.Exceptions;
with RabbitMQ.Exchanges;
with RabbitMQ.Messages;

procedure Test_Publisher_Declare_Exchange is
   package Channels renames RabbitMQ.Channels;
   package Client renames RabbitMQ.Client;
   package Connections renames RabbitMQ.Connections;
   package Exchanges renames RabbitMQ.Exchanges;
   package Messages renames RabbitMQ.Messages;

   use type Client.Confirmation_Outcome;

   Host : constant String := "127.0.0.1";
   Port : constant String :=
     Ada.Environment_Variables.Value ("RABBITMQ_TEST_PORT", "5672");
   URL  : constant String := "amqp://guest:guest@" & Host & ":" & Port;

   function Unique_Exchange_Name return String;

   function Unique_Exchange_Name return String is
      type Exchange_Id is mod 2 ** 64;
      package Ids is new Ada.Numerics.Discrete_Random (Exchange_Id);
      Generator : Ids.Generator;
   begin
      Ids.Reset (Generator);
      declare
         Id : constant String := Ids.Random (Generator)'Image;
      begin
         return "gh15-publisher-topic-" & Id (Id'First + 1 .. Id'Last);
      end;
   end Unique_Exchange_Name;

   Exchange     : constant String := Unique_Exchange_Name;
   Fixture      : Connections.Connection;
   Cleanup_Ch   : Channels.Channel;
   Check_Ch     : Channels.Channel;
   Publisher    : Client.Confirmed_Publisher;

   function Publish return Client.Confirmation_Outcome;
   procedure Expect_Acknowledged (Context : String);

   function Publish return Client.Confirmation_Outcome is
   begin
      return Client.Publish_Confirmed
        (Publisher   => Publisher,
         Exchange    => Exchange,
         Routing_Key => "publisher.declare.topic",
         Message     => Messages.Text_Message ("Topic exchange message"),
         Timeout_Ms  => 5_000);
   end Publish;

   procedure Expect_Acknowledged (Context : String) is
      Outcome : constant Client.Confirmation_Outcome := Publish;
   begin
      Ada.Assertions.Assert
        (Outcome = Client.Acknowledged,
         Context & ": expected Acknowledged, got " & Outcome'Image);
   end Expect_Acknowledged;
begin
   Connections.Connect
     (Conn => Fixture, Host => Host, Port => Natural'Value (Port));
   Channels.Open (Cleanup_Ch, Fixture);
   --  A failed broker check can close its channel; keep cleanup independent.
   Channels.Open (Check_Ch, Fixture, Number => 2);
   Client.Connect (Publisher => Publisher, URL => URL);

   begin
      Client.Declare_Exchange
        (Publisher => Publisher,
         Exchange  => Exchange,
         Kind      => Exchanges.Topic,
         Durable   => True);

      --  Prove the exchange exists before the active check could create it.
      Exchanges.Declare_Exchange (Check_Ch, Exchange, Passive => True);
      Exchanges.Declare_Exchange
        (Ch      => Check_Ch,
         Name    => Exchange,
         Kind    => Exchanges.Topic,
         Durable => True);

      Expect_Acknowledged ("Publish after declaration");

      begin
         Client.Declare_Exchange
           (Publisher => Publisher,
            Exchange  => Exchange,
            Kind      => Exchanges.Direct,
            Durable   => True);
         raise Ada.Assertions.Assertion_Error with
           "Expected Protocol_Error for incompatible exchange declaration";
      exception
         when RabbitMQ.Exceptions.Protocol_Error =>
            null;
      end;

      declare
         Outcome : Client.Confirmation_Outcome;
      begin
         Outcome := Publish;
         raise Ada.Assertions.Assertion_Error with
           "Expected Connection_Closed on first publish after declaration " &
           "conflict, got " & Outcome'Image;
      exception
         when RabbitMQ.Exceptions.Connection_Closed =>
            null;
      end;

      Client.Connect (Publisher => Publisher, URL => URL);
      Expect_Acknowledged ("Publish to existing exchange after reconnect");

      Client.Close (Publisher);
      begin
         Client.Declare_Exchange
           (Publisher => Publisher,
            Exchange  => Exchange,
            Kind      => Exchanges.Topic,
            Durable   => True);
         raise Ada.Assertions.Assertion_Error with
           "Expected Connection_Closed when declaring after explicit Close";
      exception
         when RabbitMQ.Exceptions.Connection_Closed =>
            null;
      end;
   exception
      when others =>
         begin
            Exchanges.Delete (Cleanup_Ch, Exchange);
         exception
            when Cleanup_Error : others =>
               Ada.Text_IO.Put_Line
                 (Ada.Text_IO.Standard_Error, "Exchange cleanup failed: " &
                  Ada.Exceptions.Exception_Message (Cleanup_Error));
         end;
         raise;
   end;

   Exchanges.Delete (Cleanup_Ch, Exchange);
   Channels.Close (Check_Ch);
   Channels.Close (Cleanup_Ch);
   Connections.Close (Fixture);
end Test_Publisher_Declare_Exchange;
