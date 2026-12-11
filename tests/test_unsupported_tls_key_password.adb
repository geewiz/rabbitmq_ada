--  SPDX-License-Identifier: MIT

with Ada.Assertions;
with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Strings.Fixed;

with RabbitMQ.Connections;
with RabbitMQ.Exceptions;

procedure Test_Unsupported_TLS_Key_Password is
   package CLI renames Ada.Command_Line;
   package Connections renames RabbitMQ.Connections;
   package SU renames Connections.SU;

   Key_Password : constant String := "issue-11-fixture";
   Conn         : Connections.Connection;
begin
   if CLI.Argument_Count /= 2 then
      raise Program_Error with "Expected client certificate and key paths";
   end if;

   declare
      TLS : constant Connections.TLS_Options :=
        (Client_Cert  => SU.To_Unbounded_String (CLI.Argument (1)),
         Client_Key   => SU.To_Unbounded_String (CLI.Argument (2)),
         Key_Password => SU.To_Unbounded_String (Key_Password),
         others       => <>);
   begin
      Connections.Connect_TLS
        (Conn => Conn, Host => "127.0.0.1", Port => 1, TLS => TLS);
   exception
      when Error : RabbitMQ.Exceptions.SSL_Error =>
         declare
            Message : constant String :=
              Ada.Exceptions.Exception_Message (Error);
         begin
            if Ada.Strings.Fixed.Index (Message, Key_Password) /= 0 then
               raise Ada.Assertions.Assertion_Error with
                 "SSL_Error disclosed the configured key password";
            end if;

            if Ada.Strings.Fixed.Index (Message, "librabbitmq") = 0
              or else Ada.Strings.Fixed.Index
                (Message, "password-protected TLS client keys") = 0
            then
               raise Ada.Assertions.Assertion_Error with
                 "Expected unsupported TLS client key diagnostic, got: " &
                 Message;
            end if;
         end;
         return;
      when Error : others =>
         raise Ada.Assertions.Assertion_Error with
           "Expected SSL_Error, got " & Ada.Exceptions.Exception_Name (Error);
   end;

   raise Ada.Assertions.Assertion_Error with
     "Connect_TLS returned without reporting the unsupported key password";
end Test_Unsupported_TLS_Key_Password;
