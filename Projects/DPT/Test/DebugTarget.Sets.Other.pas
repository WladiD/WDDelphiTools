unit DebugTarget.Sets.Other;

// Fixture unit for Test.DPT.Sets: the other unit of DebugTarget.Sets.
//
//   * TSeOtherKind, TSeOtherKinds -- an enumeration and a set of it that
//     DebugTarget.Sets uses: a set type declared here, and a set
//     declared there whose elements are declared here.
//   * TSeColor, TSeColors -- types under the names DebugTarget.Sets has
//     for an enumeration and a set of its own, with other elements. A
//     field there is of this TSeColors, written with the unit name.

interface

type
  TSeOtherKind = (okFirst, okSecond, okThird, okFourth);
  TSeOtherKinds = set of TSeOtherKind;

  TSeColor = (ocCyan, ocMagenta, ocAmber);
  TSeColors = set of TSeColor;

implementation

end.
