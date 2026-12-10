--  Copyright (C) 2026 Jochen Lillich
--  SPDX-License-Identifier: MIT

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with RabbitMQ.Channels;
with RabbitMQ.Connections;
with RabbitMQ.Consuming;
with RabbitMQ.Exceptions;
with RabbitMQ.Messages;
with RabbitMQ.Publishing;
with RabbitMQ.Queues;

procedure Test_Prefetch is
   package Channels renames RabbitMQ.Channels;
   package Connections renames RabbitMQ.Connections;
   package Consuming renames RabbitMQ.Consuming;
   package Messages renames RabbitMQ.Messages;
   package Publishing renames RabbitMQ.Publishing;
   package Queues renames RabbitMQ.Queues;

   Delivery_Timeout_Ms : constant := 5_000;
   Blocked_Timeout_Ms  : constant := 1_000;
   First_Body         : constant String := "first";
   Second_Body        : constant String := "second";
   Check_Failed       : exception;

   function Fresh_Queue (Ch : Channels.Channel) return String;
   function Receive
     (Ch : Channels.Channel; Check : String) return Consuming.Delivery;
   procedure Check_Waits_For_Ack;
   procedure Check_Per_Consumer;
   procedure Check_Zero_Removes_Limit;
   procedure Check_Closed_Channel;
   procedure Run (Name : String; Scenario : not null access procedure);

   function Fresh_Queue (Ch : Channels.Channel) return String is
      Info : constant Queues.Queue_Info :=
        Queues.Declare_Queue (Ch, Exclusive => True, Auto_Delete => True);
   begin
      return Info.Name (1 .. Info.Name_Length);
   end Fresh_Queue;

   function Receive
     (Ch : Channels.Channel; Check : String) return Consuming.Delivery
   is
      Msg : Consuming.Delivery;
   begin
      if not Consuming.Consume_Message
        (Ch, Msg, Timeout_Ms => Delivery_Timeout_Ms)
      then
         raise Check_Failed with Check & " timed out";
      end if;
      return Msg;
   end Receive;

   procedure Check_Waits_For_Ack is
      Conn : Connections.Connection;
      Ch   : Channels.Channel;
   begin
      Connections.Connect (Conn, Host => "localhost");
      Channels.Open (Ch, Conn);
      Channels.Set_Prefetch (Ch, Count => 1);

      declare
         Queue : constant String := Fresh_Queue (Ch);
      begin
         Publishing.Publish_To_Queue (Ch, Queue, Data => First_Body);
         Publishing.Publish_To_Queue (Ch, Queue, Data => Second_Body);

         declare
            Consumer_Tag : constant String :=
              Consuming.Start_Consumer (Ch, Queue, No_Ack => False);
            First : constant Consuming.Delivery :=
              Receive (Ch, "first delivery");
            First_Tag : constant Natural := First.Delivery_Tag;
            Early : Consuming.Delivery;
         begin
            if Messages.Get_Content (First.Message) /= First_Body then
               raise Check_Failed with "first delivery has the wrong body";
            end if;

            if Consuming.Consume_Message
              (Ch, Early, Timeout_Ms => Blocked_Timeout_Ms)
            then
               raise Check_Failed with
                 "second delivery arrived before acknowledging the first";
            end if;
            Consuming.Ack (Ch, First_Tag);

            declare
               Second : constant Consuming.Delivery :=
                 Receive (Ch, "second delivery after acknowledging the first");
            begin
               if Messages.Get_Content (Second.Message) /= Second_Body then
                  raise Check_Failed with
                    "second delivery has the wrong body";
               end if;
               Consuming.Ack (Ch, Second.Delivery_Tag);
            end;
            Consuming.Cancel_Consumer (Ch, Consumer_Tag);
         end;
      end;

      Channels.Close (Ch);
   end Check_Waits_For_Ack;

   procedure Check_Per_Consumer is
      package SU renames Ada.Strings.Unbounded;
      Conn : Connections.Connection;
      Ch   : Channels.Channel;
   begin
      Connections.Connect (Conn, Host => "localhost");
      Channels.Open (Ch, Conn);
      Channels.Set_Prefetch (Ch, Count => 1);

      declare
         Queue_A : constant String := Fresh_Queue (Ch);
         Queue_B : constant String := Fresh_Queue (Ch);
      begin
         Publishing.Publish_To_Queue (Ch, Queue_A, Data => First_Body);
         Publishing.Publish_To_Queue (Ch, Queue_B, Data => Second_Body);

         declare
            Consumer_A : constant String :=
              Consuming.Start_Consumer (Ch, Queue_A, No_Ack => False);
            Consumer_B : constant String :=
              Consuming.Start_Consumer (Ch, Queue_B, No_Ack => False);
            First : constant Consuming.Delivery :=
              Receive (Ch, "first delivery");
            Second : constant Consuming.Delivery :=
              Receive (Ch, "second delivery before any acknowledgement");
            First_Tag : constant String := SU.To_String (First.Consumer_Tag);
            Second_Tag : constant String := SU.To_String (Second.Consumer_Tag);
         begin
            if First_Tag = Second_Tag
              or else (First_Tag /= Consumer_A
                       and then First_Tag /= Consumer_B)
              or else (Second_Tag /= Consumer_A
                       and then Second_Tag /= Consumer_B)
            then
               raise Check_Failed with
                 "expected one delivery from each consumer; got tags '" &
                 First_Tag & "' and '" & Second_Tag & "'";
            end if;
            Consuming.Ack (Ch, First.Delivery_Tag);
            Consuming.Ack (Ch, Second.Delivery_Tag);
            Consuming.Cancel_Consumer (Ch, Consumer_A);
            Consuming.Cancel_Consumer (Ch, Consumer_B);
         end;
      end;

      Channels.Close (Ch);
   end Check_Per_Consumer;

   procedure Check_Zero_Removes_Limit is
      Conn : Connections.Connection;
      Ch   : Channels.Channel;
   begin
      Connections.Connect (Conn, Host => "localhost");
      Channels.Open (Ch, Conn);
      Channels.Set_Prefetch (Ch, Count => 1);
      Channels.Set_Prefetch (Ch, Count => 0);

      declare
         Queue : constant String := Fresh_Queue (Ch);
      begin
         Publishing.Publish_To_Queue (Ch, Queue, Data => First_Body);
         Publishing.Publish_To_Queue (Ch, Queue, Data => Second_Body);

         declare
            Consumer_Tag : constant String :=
              Consuming.Start_Consumer (Ch, Queue, No_Ack => False);
            First : constant Consuming.Delivery :=
              Receive (Ch, "first delivery");
            Second : constant Consuming.Delivery :=
              Receive (Ch, "second delivery before any acknowledgement");
            First_Content : constant String :=
              Messages.Get_Content (First.Message);
            Second_Content : constant String :=
              Messages.Get_Content (Second.Message);
         begin
            if not ((First_Content = First_Body
                     and then Second_Content = Second_Body)
                    or else (First_Content = Second_Body
                             and then Second_Content = First_Body))
            then
               raise Check_Failed with
                 "expected both published bodies; got '" & First_Content &
                 "' and '" & Second_Content & "'";
            end if;
            Consuming.Ack (Ch, First.Delivery_Tag);
            Consuming.Ack (Ch, Second.Delivery_Tag);
            Consuming.Cancel_Consumer (Ch, Consumer_Tag);
         end;
      end;

      Channels.Close (Ch);
   end Check_Zero_Removes_Limit;

   procedure Check_Closed_Channel is
      Conn : Connections.Connection;
      Ch   : Channels.Channel;
   begin
      Connections.Connect (Conn, Host => "localhost");
      Channels.Open (Ch, Conn);
      Channels.Close (Ch);
      if Channels.Is_Open (Ch) or else not Connections.Is_Open (Conn) then
         raise Check_Failed with
           "expected a closed channel on an open connection";
      end if;

      begin
         Channels.Set_Prefetch (Ch, Count => 1);
      exception
         when RabbitMQ.Exceptions.Channel_Error =>
            return;
      end;
      raise Check_Failed with "Set_Prefetch returned without Channel_Error";
   end Check_Closed_Channel;

   procedure Run (Name : String; Scenario : not null access procedure) is
   begin
      Scenario.all;
      Ada.Text_IO.Put_Line ("PASS: " & Name);
   exception
      when E : Check_Failed =>
         Ada.Text_IO.Put_Line
           ("FAIL: " & Name & ": " & Ada.Exceptions.Exception_Message (E));
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      when E : others =>
         Ada.Text_IO.Put_Line
           ("FAIL: " & Name & " raised " &
            Ada.Exceptions.Exception_Name (E) & ": " &
            Ada.Exceptions.Exception_Message (E));
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Run;

begin
   Run ("prefetch 1 waits for acknowledgement", Check_Waits_For_Ack'Access);
   Run ("prefetch 1 is per consumer", Check_Per_Consumer'Access);
   Run ("prefetch 0 removes the limit for a new consumer",
        Check_Zero_Removes_Limit'Access);
   Run ("closed channel rejects Set_Prefetch with Channel_Error",
        Check_Closed_Channel'Access);
end Test_Prefetch;
