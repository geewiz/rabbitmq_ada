--  SPDX-License-Identifier: MIT
--  Copyright (c) 2026 Jochen Lillich

with Ada.Assertions;
with Ada.Environment_Variables;

with RabbitMQ.Client;
with RabbitMQ.Exceptions;
with RabbitMQ.Messages;

procedure Test_Publisher_Channel_Close is
   package Client renames RabbitMQ.Client;
   package Messages renames RabbitMQ.Messages;

   use type Client.Confirmation_Outcome;

   Port : constant String :=
     Ada.Environment_Variables.Value ("RABBITMQ_TEST_PORT", "5672");
   URL : constant String := "amqp://guest:guest@127.0.0.1:" & Port;
   Missing_Exchange : constant String := "gh5-confirm-nonexistent-exchange";
   Existing_Exchange : constant String := "amq.direct";
   Unbound_Key : constant String := "gh5-confirm-channel-close-unbound";
   Message : constant Messages.Message :=
     Messages.Text_Message ("Publisher confirmation after channel closure");

   Publisher : Client.Confirmed_Publisher;

   function Publish (Exchange : String) return Client.Confirmation_Outcome;
   procedure Expect_Confirmation
     (Exchange : String; Expected : Client.Confirmation_Outcome);

   function Publish (Exchange : String) return Client.Confirmation_Outcome is
   begin
      return Client.Publish_Confirmed
        (Publisher   => Publisher,
         Exchange    => Exchange,
         Routing_Key => Unbound_Key,
         Message     => Message,
         Timeout_Ms  => 5_000);
   end Publish;

   procedure Expect_Confirmation
     (Exchange : String; Expected : Client.Confirmation_Outcome)
   is
      Outcome : constant Client.Confirmation_Outcome := Publish (Exchange);
   begin
      Ada.Assertions.Assert
        (Outcome = Expected,
         "Publish to " & Exchange & ": expected " & Expected'Image &
           ", got " & Outcome'Image);
   end Expect_Confirmation;
begin
   Client.Connect (Publisher => Publisher, URL => URL);
   Expect_Confirmation (Missing_Exchange, Client.Unknown);

   begin
      declare
         Outcome : constant Client.Confirmation_Outcome :=
           Publish (Existing_Exchange);
      begin
         raise Ada.Assertions.Assertion_Error with
           "Expected Connection_Closed before reconnect, got " &
           Outcome'Image;
      end;
   exception
      when RabbitMQ.Exceptions.Connection_Closed =>
         null;
   end;

   Client.Connect (Publisher => Publisher, URL => URL);
   Expect_Confirmation (Existing_Exchange, Client.Acknowledged);
   Client.Close (Publisher);
end Test_Publisher_Channel_Close;
