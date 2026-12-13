--  Copyright (C) 2026 Jochen Lillich
--  SPDX-License-Identifier: MIT

with Ada.Environment_Variables;
with RabbitMQ.Client;
with RabbitMQ.Messages;

procedure Test_Publisher_Connection_Fields is
   package Client renames RabbitMQ.Client;
   use type Client.Confirmation_Outcome;

   Port : constant Natural := Natural'Value
     (Ada.Environment_Variables.Value ("RABBITMQ_TEST_PORT", "5672"));
   Publisher : Client.Confirmed_Publisher;
   Outcome   : Client.Confirmation_Outcome;
begin
   Client.Connect
     (Publisher    => Publisher,
      Host         => "127.0.0.1",
      Port         => Port,
      User         => "gh13-publisher",
      Password     => "p@ss",
      Virtual_Host => "gh13-confirms");

   Outcome := Client.Publish_Confirmed
     (Publisher   => Publisher,
      Exchange    => "amq.direct",
      Routing_Key => "gh13-confirmation",
      Message     => RabbitMQ.Messages.Text_Message ("confirmation test"),
      Timeout_Ms  => 5_000);
   Client.Close (Publisher);

   if Outcome /= Client.Acknowledged then
      raise Program_Error with "Expected Acknowledged, got "
        & Client.Confirmation_Outcome'Image (Outcome);
   end if;
end Test_Publisher_Connection_Fields;
