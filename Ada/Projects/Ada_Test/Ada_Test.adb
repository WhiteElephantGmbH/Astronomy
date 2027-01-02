-- *********************************************************************************************************************
-- *                       (c) 2026 .. 2027 by White Elephant GmbH, Schaffhausen, Switzerland                          *
-- *                                               www.white-elephant.ch                                               *
-- *********************************************************************************************************************
pragma Style_Astronomy;

pragma Build (Description => "Test for the package Strings",
              Version     => (1, 0, 0, 6),
              Kind        => Console,
              Icon        => False,
              Compiler    => "GNAT\14.2");

with Case_01;
with Case_02;
with Case_03;
with Case_04;
with Case_05;
with Case_06;

procedure Ada_Test is
begin
  Case_01.Run;
  Case_02.Run;
  Case_03.Run;
  Case_04.Run;
  Case_05.Run;
  Case_06.Run;
end Ada_Test;
