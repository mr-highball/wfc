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
program wfc_multiaxis_inspect_test;

{$mode delphi}
{$H+}

uses
  SysUtils,
  wfc,
  wfc_inspect;

procedure Check(const ACondition: Boolean; const AMessage: String);
begin
  if not ACondition then
    raise Exception.Create('FAIL: ' + AMessage);
end;

procedure TestCylindricalWrapping;
var
  LGraph: TGraph;
  LOptions: TGraphSolveOptions;
  LReport: TGraphSolveReport;
  LTopology: TWfcInspectTopology;
  LCells: TWfcInspectCells;
  X: Integer;
begin
  LGraph := TGraph.Create;
  try
    LGraph.Seed := 42;
    LGraph.Reshape(6, 3, 2);
    // Cyclic X (e.g. looping beat/bar), open Y (roles), open Z (effects)
    LGraph.SetWrapAxes(True, False, False);
    LGraph.SetAxisNames('beat', 'role', 'effect');

    Check(LGraph.WrapX, 'WrapX must be true');
    Check(not LGraph.WrapY, 'WrapY must be false');
    Check(not LGraph.WrapZ, 'WrapZ must be false');
    Check(not LGraph.WrapNeighbors, 'WrapNeighbors must be false when mixed');

    // Verify neighbor links at edges: X wraps, Y/Z do not
    Check(LGraph.Entry[5, 0, 0].Neighbor[gdEast] = LGraph.Entry[0, 0, 0], 'X East must wrap 5 -> 0');
    Check(LGraph.Entry[0, 0, 0].Neighbor[gdWest] = LGraph.Entry[5, 0, 0], 'X West must wrap 0 -> 5');
    Check(LGraph.Entry[0, 0, 0].Neighbor[gdSouth] = nil, 'Y South must be nil at Y=0');
    Check(LGraph.Entry[0, 2, 0].Neighbor[gdNorth] = nil, 'Y North must be nil at Y=2');
    Check(LGraph.Entry[0, 0, 0].Neighbor[gdDown] = nil, 'Z Down must be nil at Z=0');
    Check(LGraph.Entry[0, 0, 1].Neighbor[gdUp] = nil, 'Z Up must be nil at Z=1');

    // Alternating A-B-A-B around cyclic X (length 6 is even so cyclic solves!)
    LGraph.CurrentPass := 'lattice';
    LGraph.PassMode := gpmOverlay;
    LGraph.AddValue('A', 2)
      .NewRule([gdEast, gdWest], 'B')
      .NewRule([gdNorth, gdSouth, gdUp, gdDown], ['A', 'B']);
    LGraph.AddValue('B', 3)
      .NewRule([gdEast, gdWest], 'A')
      .NewRule([gdNorth, gdSouth, gdUp, gdDown], ['A', 'B']);

    // Lock one cell so solver has both Locked and Generated cells
    LGraph.Entry[0, 0, 0].Value := 'A';
    // Restrict a cell's domain before solving
    LGraph.SetAllowedValues(2, 1, 1, ['A']);

    // Dependent pass reading X-wrapped neighbor offset (-1, 0, 0) from pass 0
    LGraph.SwitchToPass('derived');
    LGraph.PassMode := gpmOverlay;
    LGraph.AddValue('fromA').RequireFromPassAt('lattice', MakeGraphOffset(-1, 0, 0), 'A');
    LGraph.AddValue('fromB').RequireFromPassAt('lattice', MakeGraphOffset(-1, 0, 0), 'B');

    LOptions := DefaultGraphSolveOptions;
    Check(LGraph.TrySolve(LOptions, LReport), 'Cylindrical 3D graph must solve');

    // Verify cyclic wrap seam at X=5 -> X=0
    for X := 0 to 5 do
    begin
      Check(LGraph.PassGraph[0].Entry[X, 0, 0].Value <>
        LGraph.PassGraph[0].Entry[(X + 1) mod 6, 0, 0].Value,
        'Cyclic X adjacency must hold across seam');
    end;
    // Verify derived pass wrapped offset (-1,0,0) at X=0 read lattice[5,0,0]
    if LGraph.PassGraph[0].Entry[5, 0, 0].Value = 'A' then
      Check(LGraph.PassGraph[1].Entry[0, 0, 0].Value = 'fromA', 'Offset wrap (-1,0,0) at X=0')
    else
      Check(LGraph.PassGraph[1].Entry[0, 0, 0].Value = 'fromB', 'Offset wrap (-1,0,0) at X=0');

    // Verify wfc_inspect topology and cell inspection
    LTopology := InspectGraphTopology(LGraph);
    Check(LTopology.Version = WFC_INSPECT_VERSION, 'Inspect version');
    Check(LTopology.Seed = 42, 'Inspect seed');
    Check(LTopology.PassCount = 2, 'Inspect pass count');
    Check(LTopology.Passes[0].LabelText = 'lattice', 'Pass 0 label');
    Check((LTopology.Passes[0].Width = 6) and (LTopology.Passes[0].Height = 3) and
      (LTopology.Passes[0].Depth = 2), 'Pass 0 dimensions');
    Check((LTopology.Passes[0].AxisX = 'beat') and (LTopology.Passes[0].AxisY = 'role') and
      (LTopology.Passes[0].AxisZ = 'effect'), 'Pass 0 axis labels');
    Check(LTopology.Passes[0].WrapX and (not LTopology.Passes[0].WrapY) and
      (not LTopology.Passes[0].WrapZ), 'Pass 0 wrap flags');
    Check(Length(LTopology.Passes[0].Values) = 2, 'Pass 0 value count');
    Check((LTopology.Passes[0].Values[0].Weight = 2) and
      (LTopology.Passes[0].Values[1].Weight = 3), 'Pass 0 value weights');
    Check((LTopology.Passes[0].CellCount = 36) and
      (LTopology.Passes[0].LockedCount = 1) and
      (LTopology.Passes[0].GeneratedCount = 35) and
      (LTopology.Passes[0].EmptyCount = 0), 'Pass 0 cell counts');
    Check((LTopology.Passes[1].LabelText = 'derived') and
      (Length(LTopology.Passes[1].Dependencies) = 1) and
      (LTopology.Passes[1].Dependencies[0] = 0), 'Pass 1 dependency');

    LCells := InspectGraphPassCells(LGraph, 0);
    Check(Length(LCells) = 36, 'Pass 0 cells array length');
    Check(LCells[0].Locked and (LCells[0].Value = 'A'), 'Cell 0 locked state');
    Check((not LCells[1].Locked) and LCells[1].Generated, 'Cell 1 generated state');

    // Turning WrapX off also makes derived pass's (-1,0,0) offset out-of-bounds
    // at X=0, proving per-axis wrap governs cross-pass offset resolution too.
    LGraph.WrapX := False;
    Check(not LGraph.TrySolve(LOptions, LReport),
      'Derived pass (-1,0,0) must fail at X=0 once WrapX is disabled');
  finally
    LGraph.Free;
  end;

  // Verify odd-length alternating chain: cyclic WrapX fails, open WrapX solves
  LGraph := TGraph.Create;
  try
    LGraph.Seed := 99;
    LGraph.Reshape(5, 1, 1);
    LGraph.SetWrapAxes(True, False, False);
    LGraph.SetAxisNames('step', 'role', 'effect');
    LGraph.AddValue('A').NewRule([gdEast, gdWest], 'B');
    LGraph.AddValue('B').NewRule([gdEast, gdWest], 'A');

    LOptions := DefaultGraphSolveOptions;
    Check(not LGraph.TrySolve(LOptions, LReport),
      'Odd cyclic X alternating chain of length 5 must fail');

    LGraph.WrapX := False;
    Check(LGraph.TrySolve(LOptions, LReport),
      'Open X alternating chain of length 5 must solve');
    for X := 0 to 3 do
      Check(LGraph.Entry[X, 0, 0].Value <> LGraph.Entry[X + 1, 0, 0].Value,
        'Open X alternating chain must alternate at every step');

    // Reset must preserve per-axis wrap flags and axis labels
    LGraph.Reset;
    Check((not LGraph.WrapX) and (not LGraph.WrapY) and (not LGraph.WrapZ),
      'Reset must preserve per-axis wrap flags');
    Check((LGraph.AxisNameX = 'step') and (LGraph.AxisNameY = 'role') and
      (LGraph.AxisNameZ = 'effect'), 'Reset must preserve axis labels');
  finally
    LGraph.Free;
  end;
end;

begin
  TestCylindricalWrapping;
  WriteLn('PASS wfc_multiaxis_inspect_test');
end.
