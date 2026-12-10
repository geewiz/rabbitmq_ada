--  Copyright (C) 2026 Jochen Lillich
--  SPDX-License-Identifier: MIT

package body RabbitMQ.Client.Confirmation_Wait is

   use Ada.Real_Time;

   function Await
     (Timeout_Ms : Positive;
      Read_Event : not null access function
        (Remaining : Time_Span) return Event)
      return Confirmation_Outcome
   is
      Deadline : constant Time := Clock + Milliseconds (Timeout_Ms);
   begin
      loop
         declare
            Remaining : constant Time_Span := Deadline - Clock;
            Received  : Event;
         begin
            if Remaining <= Time_Span_Zero then
               return Unknown;
            end if;

            Received := Read_Event (Remaining);
            if Clock >= Deadline then
               return Unknown;
            end if;

            case Received is
               when Matching_Ack =>
                  return Acknowledged;
               when Matching_Nack =>
                  return Rejected;
               when Timed_Out | Transport_Lost | Protocol_Failure =>
                  return Unknown;
               when Other_Frame =>
                  null;
            end case;
         end;
      end loop;
   end Await;

end RabbitMQ.Client.Confirmation_Wait;
