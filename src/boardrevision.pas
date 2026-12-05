unit BoardRevision;

{$mode ObjFPC}{$H+}

interface

type
  { Revision of the Poisk main board and the BIOS shipped with it.
    Selects the keyboard scancode tables (same matrix wiring, different BIOS
    interpretation) and the contents of the U50 palette PROM. }
  TBoardRevision = (
    br1991,   { BIOS (C)1991: PC-like keyboard layout }
    br1989    { POISK (C) 1989 UkSSR: GOST keyboard with SHIFT2 and РУС/ЛАТ keys }
  );

const
  DefaultBoardRevision = br1991;
  BoardRevisionNames: array[TBoardRevision] of String = ('1991', '1989');

function TryStrToBoardRevision(const S: String; out ARevision: TBoardRevision): Boolean;

implementation

function TryStrToBoardRevision(const S: String; out ARevision: TBoardRevision): Boolean;
var
  R: TBoardRevision;
begin
  for R := Low(TBoardRevision) to High(TBoardRevision) do
    if S = BoardRevisionNames[R] then
    begin
      ARevision := R;
      Exit(True);
    end;
  Result := False;
end;

end.
