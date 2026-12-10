--  SPDX-License-Identifier: MIT
--  Copyright (c) 2026 Jochen Lillich

with Ada.Assertions;
with Ada.Real_Time;

with RabbitMQ.Client.Confirmation_Wait;

procedure RabbitMQ.Client.Test_Confirmation_Wait is
   package Waiter renames RabbitMQ.Client.Confirmation_Wait;

   procedure Expect_Unknown (Received : Waiter.Event);

   procedure Expect_Unknown (Received : Waiter.Event) is
      Event_Pending : Boolean := True;

      function Read_Event
        (Remaining : Ada.Real_Time.Time_Span) return Waiter.Event;

      function Read_Event
        (Remaining : Ada.Real_Time.Time_Span) return Waiter.Event
      is
         pragma Unreferenced (Remaining);
      begin
         if not Event_Pending then
            raise Ada.Assertions.Assertion_Error with
              "Confirmation wait read again after " & Received'Image;
         end if;

         Event_Pending := False;
         return Received;
      end Read_Event;

      Outcome : constant Confirmation_Outcome :=
        Waiter.Await (Timeout_Ms => 5_000, Read_Event => Read_Event'Access);
   begin
      Ada.Assertions.Assert
        (Outcome = Unknown,
         "Confirmation wait received " & Received'Image &
           ": expected Unknown, got " & Outcome'Image);
   end Expect_Unknown;
begin
   Expect_Unknown (Waiter.Timed_Out);
   Expect_Unknown (Waiter.Transport_Lost);
end RabbitMQ.Client.Test_Confirmation_Wait;
