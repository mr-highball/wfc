(*
MIT License

Copyright (c) 2026 mr-highball

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
*)
unit wfc_inspect;

{$mode delphi}
{$H+}

interface

uses
  SysUtils,
  wfc;

const
  WFC_INSPECT_VERSION = 1;

type
  TWfcInspectValueInfo = record
    Value: TGraphValue;
    Weight: TGraphWeight;
  end;
  TWfcInspectValueInfos = array of TWfcInspectValueInfo;

  TWfcInspectPassInfo = record
    PassIndex: Integer;
    LabelText: String;
    Mode: TGraphPassMode;
    Width: Integer;
    Height: Integer;
    Depth: Integer;
    AxisX: String;
    AxisY: String;
    AxisZ: String;
    WrapX: Boolean;
    WrapY: Boolean;
    WrapZ: Boolean;
    Dependencies: TGraphPassIndices;
    Values: TWfcInspectValueInfos;
    CellCount: Integer;
    AssignedCount: Integer;
    LockedCount: Integer;
    GeneratedCount: Integer;
    EmptyCount: Integer;
  end;
  TWfcInspectPassInfos = array of TWfcInspectPassInfo;

  TWfcInspectTopology = record
    Version: Integer;
    Seed: TGraphSeed;
    PassCount: Integer;
    Passes: TWfcInspectPassInfos;
  end;

  TWfcInspectCellInfo = record
    Index: Integer;
    X: Integer;
    Y: Integer;
    Z: Integer;
    Empty: Boolean;
    Generated: Boolean;
    Locked: Boolean;
    Value: TGraphValue;
    HasAllowedValues: Boolean;
    AllowedValues: TGraphValues;
    CandidateCount: Integer;
  end;
  TWfcInspectCells = array of TWfcInspectCellInfo;

{ Read-only detached inspection of any TGraph pass or full multi-pass DAG.
  Never mutates graph state or random streams. Portable across FPC and pas2js. }
function InspectGraphPass(const AGraph: TGraph;
  const APassIndex: Integer): TWfcInspectPassInfo;
function InspectGraphTopology(const AGraph: TGraph): TWfcInspectTopology;
function InspectGraphPassCells(const AGraph: TGraph;
  const APassIndex: Integer): TWfcInspectCells;

implementation

function InspectGraphPass(const AGraph: TGraph;
  const APassIndex: Integer): TWfcInspectPassInfo;
var
  LPass: TGraph;
  LValues: TGraphValues;
  LEntry: TGraphEntry;
  I, X, Y, Z: Integer;
begin
  if not Assigned(AGraph) then
    raise EArgumentNilException.Create('InspectGraphPass::graph is nil');
  if (APassIndex < 0) or (APassIndex >= AGraph.TotalPassCount) then
    raise ERangeError.CreateFmt(
      'InspectGraphPass::pass index out of bounds [%d]', [APassIndex]);

  Result := Default(TWfcInspectPassInfo);
  LPass := AGraph.PassGraph[APassIndex];
  Result.PassIndex := APassIndex;
  Result.LabelText := AGraph.PassLabelAt(APassIndex);
  Result.Mode := LPass.PassMode;
  Result.Width := Integer(LPass.Dimension.Width);
  Result.Height := Integer(LPass.Dimension.Height);
  Result.Depth := Integer(LPass.Dimension.Depth);
  Result.AxisX := LPass.AxisNameX;
  Result.AxisY := LPass.AxisNameY;
  Result.AxisZ := LPass.AxisNameZ;
  Result.WrapX := LPass.WrapX;
  Result.WrapY := LPass.WrapY;
  Result.WrapZ := LPass.WrapZ;

  SetLength(Result.Dependencies, LPass.DependencyCount);
  for I := 0 to LPass.DependencyCount - 1 do
    Result.Dependencies[I] := LPass.DependencyIndex[I];

  LValues := LPass.CopyRegisteredValues;
  SetLength(Result.Values, Length(LValues));
  for I := 0 to High(LValues) do
  begin
    Result.Values[I].Value := LValues[I];
    Result.Values[I].Weight := LPass.Rules[LValues[I]].Weight;
  end;

  Result.CellCount := Result.Width * Result.Height * Result.Depth;
  for Z := 0 to Result.Depth - 1 do
    for Y := 0 to Result.Height - 1 do
      for X := 0 to Result.Width - 1 do
      begin
        LEntry := LPass.Entry[X, Y, Z];
        if LEntry.Empty then
          Inc(Result.EmptyCount)
        else
        begin
          Inc(Result.AssignedCount);
          if LEntry.Generated then
            Inc(Result.GeneratedCount)
          else
            Inc(Result.LockedCount);
        end;
      end;
end;

function InspectGraphTopology(const AGraph: TGraph): TWfcInspectTopology;
var
  I: Integer;
begin
  if not Assigned(AGraph) then
    raise EArgumentNilException.Create('InspectGraphTopology::graph is nil');
  Result := Default(TWfcInspectTopology);
  Result.Version := WFC_INSPECT_VERSION;
  Result.Seed := AGraph.Seed;
  Result.PassCount := AGraph.TotalPassCount;
  SetLength(Result.Passes, Result.PassCount);
  for I := 0 to Result.PassCount - 1 do
    Result.Passes[I] := InspectGraphPass(AGraph, I);
end;

function InspectGraphPassCells(const AGraph: TGraph;
  const APassIndex: Integer): TWfcInspectCells;
var
  LPass: TGraph;
  LRegistered: TGraphValues;
  LEntry: TGraphEntry;
  W, H, D, X, Y, Z, LAt: Integer;
begin
  if not Assigned(AGraph) then
    raise EArgumentNilException.Create('InspectGraphPassCells::graph is nil');
  if (APassIndex < 0) or (APassIndex >= AGraph.TotalPassCount) then
    raise ERangeError.CreateFmt(
      'InspectGraphPassCells::pass index out of bounds [%d]', [APassIndex]);

  LPass := AGraph.PassGraph[APassIndex];
  W := Integer(LPass.Dimension.Width);
  H := Integer(LPass.Dimension.Height);
  D := Integer(LPass.Dimension.Depth);
  LRegistered := LPass.CopyRegisteredValues;
  Result := nil;
  SetLength(Result, W * H * D);
  LAt := 0;
  for Z := 0 to D - 1 do
    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
      begin
        LEntry := LPass.Entry[X, Y, Z];
        Result[LAt].Index := LEntry.Index;
        Result[LAt].X := X;
        Result[LAt].Y := Y;
        Result[LAt].Z := Z;
        Result[LAt].Empty := LEntry.Empty;
        Result[LAt].Generated := LEntry.Generated;
        Result[LAt].Locked := (not LEntry.Empty) and (not LEntry.Generated);
        Result[LAt].Value := LEntry.Value;
        Result[LAt].HasAllowedValues := LPass.HasAllowedValues(X, Y, Z);
        if Result[LAt].HasAllowedValues then
        begin
          Result[LAt].AllowedValues := LPass.CopyAllowedValues(X, Y, Z);
          Result[LAt].CandidateCount := Length(Result[LAt].AllowedValues);
        end
        else if not LEntry.Empty then
        begin
          SetLength(Result[LAt].AllowedValues, 1);
          Result[LAt].AllowedValues[0] := LEntry.Value;
          Result[LAt].CandidateCount := 1;
        end
        else
        begin
          Result[LAt].AllowedValues := Copy(LRegistered);
          Result[LAt].CandidateCount := Length(LRegistered);
        end;
        Inc(LAt);
      end;
end;

end.
