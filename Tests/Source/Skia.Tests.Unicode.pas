{************************************************************************}
{                                                                        }
{                              Skia4Delphi                               }
{                                                                        }
{ Copyright (c) 2021-2026 Skia4Delphi Project.                           }
{                                                                        }
{ Use of this source code is governed by the MIT license that can be     }
{ found in the LICENSE file.                                             }
{                                                                        }
{************************************************************************}
unit Skia.Tests.Unicode;

interface

{$SCOPEDENUMS ON}

uses
  { Delphi }
  System.SysUtils,
  DUnitX.TestFramework,

  { Skia }
  System.Skia,

  { Tests }
  Skia.Tests.Foundation;

type
  { TSkUnicodeTests }

  [TestFixture]
  TSkUnicodeTests = class(TTestBase)
  public
    [Test]
    procedure TestBiDiRegion;
    [Test]
    procedure TestBiDiRegionEmptyText;
    [Test]
    procedure TestBiDiRegionEmbeddedLeftToRight;
    [Test]
    procedure TestBiDiRegionLeftToRightOnly;
    [Test]
    procedure TestBiDiRegionRightToLeftOnly;
    [Test]
    procedure TestCodePoint;
    [Test]
    procedure TestBreakIterator;
    [Test]
    procedure TestBreakIteratorUTF8;
    [Test]
    procedure TestForEachBreak;
    [Test]
    procedure TestGraphemes;
  end;

implementation

uses
  { Delphi }
  System.Classes,
  System.Types,
  System.IOUtils;

{ TSkUnicodeTests }

function StringHexadecimal(const AText: string): string;
var
  LChar: Char;
begin
  Result := '';
  for LChar in AText do
  begin
    if not Result.IsEmpty then
      Result := Result + ', ';
    Result := Result + '$' + InttoHex(Ord(LChar), 4);
  end;
end;

procedure TSkUnicodeTests.TestBreakIterator;
var
  LElem: TSkUnicodeBreakIteratorElem;
  LPositions: string;
  LUnicode: ISkUnicode;
begin
  LPositions := '';
  LUnicode := TSkUnicode.Create;
  for LElem in LUnicode.GetBreakIterator(TSkBreakType.Words, 'Hello world') do
    LPositions := LPositions + IntToStr(LElem.Position) + ' ';
  Assert.AreEqual('0 5 6 11 ', LPositions, 'The word breaks of "Hello world"');
end;

procedure TSkUnicodeTests.TestBreakIteratorUTF8;
var
  LElem: TSkUnicodeBreakIteratorElem;
  LPositions: string;
  LUnicode: ISkUnicode;
begin
  LPositions := '';
  LUnicode := TSkUnicode.Create;
  for LElem in LUnicode.GetBreakIteratorUTF8(TSkBreakType.Lines, UTF8String('Hello world')) do
    LPositions := LPositions + IntToStr(LElem.Position) + ' ';
  Assert.AreEqual('0 6 11 ', LPositions, 'A line can only break after the space');
end;

procedure TSkUnicodeTests.TestForEachBreak;
var
  LPositions: string;
  LPPositions: PString;
  LUnicode: ISkUnicode;
begin
  LPositions := '';
  LPPositions := @LPositions;
  LUnicode := TSkUnicode.Create;
  LUnicode.ForEachBreak('Hello world', TSkBreakType.Words,
    procedure (const APosition, AStatus: Integer)
    begin
      LPPositions^ := LPPositions^ + IntToStr(APosition) + ' ';
    end);
  Assert.AreEqual('0 5 6 11 ', LPositions, 'The word breaks of "Hello world"');
end;

function BiDiRegions(const AText: string; const ADirection: TSkDirection): string;
var
  LRegions: string;
  LPRegions: PString;
  LUnicode: ISkUnicode;
begin
  LRegions := '';
  LPRegions := @LRegions;
  LUnicode := TSkUnicode.Create;
  LUnicode.ForEachBidiRegion(AText, ADirection,
    procedure (const AStart, AEnd: Integer; const ALevel: Byte)
    begin
      if not LPRegions^.IsEmpty then
        LPRegions^ := LPRegions^ + ' ';
      LPRegions^ := LPRegions^ + Format('%d-%d:%d', [AStart, AEnd, ALevel]);
    end);
  Result := LRegions;
end;

procedure TSkUnicodeTests.TestBiDiRegion;
begin
  Assert.AreEqual('0-11:0 11-20:1 20-27:0', BiDiRegions('Testing... سلام دنیا! Hello', TSkDirection.LeftToRight));
end;

procedure TSkUnicodeTests.TestBiDiRegionEmptyText;
begin
  Assert.AreEqual('', BiDiRegions('', TSkDirection.LeftToRight));
end;

procedure TSkUnicodeTests.TestBiDiRegionEmbeddedLeftToRight;
begin
  Assert.AreEqual('0-6:1 6-17:2 17-23:1', BiDiRegions('مرحبا Google 2019 مرحبا', TSkDirection.RightToLeft));
end;

procedure TSkUnicodeTests.TestBiDiRegionLeftToRightOnly;
begin
  Assert.AreEqual('0-7:0', BiDiRegions('abc def', TSkDirection.LeftToRight));
end;

procedure TSkUnicodeTests.TestBiDiRegionRightToLeftOnly;
begin
  Assert.AreEqual('0-9:1', BiDiRegions('שלום עולם', TSkDirection.RightToLeft));
end;

procedure TSkUnicodeTests.TestCodePoint;
type
  TCodePoint = record
    Unichar: Integer;
    Start: Integer;
    &End: Integer;
  end;
const
  Text: string = 'Hello 🖐🏻';
  Expected: array[0..7] of TCodePoint = (
    (Unichar: $00000048; Start: 0; &End: 1),
    (Unichar: $00000065; Start: 1; &End: 2),
    (Unichar: $0000006C; Start: 2; &End: 3),
    (Unichar: $0000006C; Start: 3; &End: 4),
    (Unichar: $0000006F; Start: 4; &End: 5),
    (Unichar: $00000020; Start: 5; &End: 6),
    (Unichar: $0001F590; Start: 6; &End: 8),
    (Unichar: $0001F3FB; Start: 8; &End: 10));
var
  LUnicode: ISkUnicode;
  LIndexValue: Integer;
  LIndex: PInteger;
begin
  LIndexValue := 0;
  LIndex := @LIndexValue;
  LUnicode := TSkUnicode.Create;
  LUnicode.ForEachCodepoint(Text,
    procedure (const AUnichar, AStart, AEnd: Integer)
    begin
      Assert.AreEqual(Expected[LIndex^].Unichar, AUnichar);
      Assert.AreEqual(Expected[LIndex^].Start, AStart);
      Assert.AreEqual(Expected[LIndex^].&End, AEnd);
      Inc(LIndex^);
    end);
end;

procedure TSkUnicodeTests.TestGraphemes;
const
  Text: string = 'Hi! ✋🏻🙏🏻🙋🏻‍♂️';
  GraphemesHex: array[0..6] of string = ('$0048', '$0069', '$0021', '$0020', '$270B, $D83C, $DFFB', '$D83D, $DE4F, $D83C, $DFFB', '$D83D, $DE4B, $D83C, $DFFB, $200D, $2642, $FE0F');
var
  LUnicode: ISkUnicode;
  LGraphemeIndex: Integer;
  LGrapheme: string;
begin
  LGraphemeIndex := 0;
  LUnicode := TSkUnicode.Create;
  for LGrapheme in LUnicode.GetBreaks(Text, TSkBreakType.Graphemes) do
  begin
    Assert.AreEqual(GraphemesHex[LGraphemeIndex], StringHexadecimal(LGrapheme));
    Inc(LGraphemeIndex);
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TSkUnicodeTests);
end.

