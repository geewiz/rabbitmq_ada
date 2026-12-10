--  Copyright (C) 2026 Jochen Lillich
--  SPDX-License-Identifier: MIT

with Ada.Calendar;
with Ada.Calendar.Formatting;
with Ada.Text_IO;

with RabbitMQ.Channels;
with RabbitMQ.Client;
with RabbitMQ.Connections;
with RabbitMQ.Exceptions;
with RabbitMQ.Queues;

procedure Test_Queue_Arguments is
   package Channels renames RabbitMQ.Channels;
   package Client renames RabbitMQ.Client;
   package Connections renames RabbitMQ.Connections;
   package Queues renames RabbitMQ.Queues;

   Name      : constant String :=
     "rabbitmq-ada-arguments-"
     & Ada.Calendar.Formatting.Image
         (Date => Ada.Calendar.Clock, Include_Time_Fraction => True);
   Arguments : constant Queues.Argument_Table :=
     (Queues.Field ("x-expires", 600_000),
      Queues.Field ("x-dead-letter-exchange", "amq.direct"),
      Queues.Field ("x-single-active-consumer", True));

   procedure Check_Queue (Info : Queues.Queue_Info);

   procedure Check_Queue (Info : Queues.Queue_Info) is
   begin
      if Info.Name (1 .. Info.Name_Length) /= Name then
         raise Program_Error with "Unexpected queue name";
      end if;
   end Check_Queue;
begin
   declare
      Conn : Client.Connection;
   begin
      Client.Connect (Conn, "amqp://guest:guest@localhost");
      Client.Declare_Queue
        (C => Conn, Queue => Name, Durable => True, Arguments => Arguments);

      declare
         Temp : constant String :=
           Client.Declare_Queue (Conn, Arguments => Arguments);
      begin
         if Temp'Length = 0 then
            raise Program_Error with "RabbitMQ did not assign a queue name";
         end if;
      end;

      begin
         declare
            Unexpected : constant String :=
              Client.Declare_Queue
                (Conn, Arguments => (1 => Queues.Field ("", True)));
         begin
            raise Program_Error with "Invalid arguments for " & Unexpected;
         end;
      exception
         when RabbitMQ.Exceptions.Invalid_Parameter =>
            null;
      end;
      Client.Close (Conn);
   end;

   declare
      Conn : Connections.Connection;
      Ch   : Channels.Channel;

      procedure Check_Invalid (Args : Queues.Argument_Table);
      procedure Check_Conflict
        (Number : Channels.Channel_Number; Args : Queues.Argument_Table);

      procedure Check_Invalid (Args : Queues.Argument_Table) is
      begin
         Check_Queue
           (Queues.Declare_Queue
              (Ch => Ch, Name => Name, Durable => True, Arguments => Args));
         raise Program_Error with "Invalid argument table was accepted";
      exception
         when RabbitMQ.Exceptions.Invalid_Parameter =>
            null;
      end Check_Invalid;

      procedure Check_Conflict
        (Number : Channels.Channel_Number; Args : Queues.Argument_Table)
      is
         Probe : Channels.Channel;
      begin
         Channels.Open (Ch => Probe, Conn => Conn, Number => Number);
         begin
            Check_Queue
              (Queues.Declare_Queue
                 (Ch        => Probe,
                  Name      => Name,
                  Durable   => True,
                  Arguments => Args));
            raise Program_Error with "RabbitMQ accepted a changed argument";
         exception
            when RabbitMQ.Exceptions.Protocol_Error =>
               null;
         end;
      end Check_Conflict;
   begin
      Connections.Connect (Conn, "localhost");
      Channels.Open (Ch, Conn);

      Check_Invalid
        ((Queues.Field ("x-expires", 600_000),
          Queues.Field ("x-expires", 600_000)));
      Check_Invalid ((1 => Queues.Field ("", True)));
      Check_Invalid ((1 => Queues.Field ("x-" & ASCII.NUL & "test", True)));
      Check_Invalid ((1 => Queues.Field ((1 .. 129 => 'a'), True)));

      --  Prove the queue survived disconnect before an active declare
      --  could create a replacement.
      Check_Queue
        (Queues.Declare_Queue
           (Ch        => Ch,
            Name      => Name,
            Passive   => True,
            Arguments => Queues.No_Arguments));
      Check_Queue
        (Queues.Declare_Queue
           (Ch => Ch, Name => Name, Durable => True, Arguments => Arguments));

      Check_Conflict
        (2,
         (Queues.Field ("x-expires", 601_000), Arguments (2), Arguments (3)));
      Check_Conflict
        (3,
         (Arguments (1),
          Queues.Field ("x-dead-letter-exchange", "amq.fanout"),
          Arguments (3)));
      Check_Conflict
        (4,
         (Arguments (1),
          Arguments (2),
          Queues.Field ("x-single-active-consumer", False)));

      Queues.Delete (Ch, Name);
      Channels.Close (Ch);
      Connections.Close (Conn);
   end;

   Ada.Text_IO.Put_Line
     ("Queue arguments survived reconnect and rejected changed values");
end Test_Queue_Arguments;
