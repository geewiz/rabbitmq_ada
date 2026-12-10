--  Copyright (C) 2026 Jochen Lillich
--  SPDX-License-Identifier: MIT

with Ada.Real_Time;

private package RabbitMQ.Client.Confirmation_Wait is

   type Event is
     (Matching_Ack, Matching_Nack, Timed_Out, Transport_Lost, Other_Frame,
      Protocol_Failure);

   function Await
     (Timeout_Ms : Positive;
      Read_Event : not null access function
        (Remaining : Ada.Real_Time.Time_Span) return Event)
      return Confirmation_Outcome;

end RabbitMQ.Client.Confirmation_Wait;
