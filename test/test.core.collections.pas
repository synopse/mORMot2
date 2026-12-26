/// regression tests for most mormot.core.collections unit
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit test.core.collections;

interface

{$I ..\src\mormot.defines.inc}

{$ifdef HASGENERICS} // do-nothing unit on oldest compilers (e.g. < Delphi XE8)

// include generics.collections to the Benchmark tests
{$define RTL_BENCH}

uses
  sysutils,
  classes,
  {$ifdef RTL_BENCH}
  generics.collections,
  generics.defaults,
  {$endif RTL_BENCH}
  mormot.core.base,
  mormot.core.os,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.unicode,
  mormot.core.rtti,
  mormot.core.variants,
  mormot.core.json,
  mormot.core.data,
  mormot.core.collections,
  mormot.core.perf,
  mormot.core.log,
  mormot.core.test;

type
  /// regression tests for mormot.core.collections features
  TTestCoreCollections = class(TSynTestCase)
  protected
    procedure TestOne<T>(const li: IList<T>);
    procedure RunBenchmark(Sender: TObject);
    procedure DoIListSlow(Sender: TObject);
    procedure DoIListSorted;
    procedure DoIListBulkDelete;
    procedure DoIKeyValueBulkDelete;
    function OnCompareInteger(const A, B): integer;
  published
    procedure _IList;
    procedure _IKeyValue;
    procedure Benchmark;
  end;

implementation


{ TTestCoreCollections }

{$I-}

{$define TESTHASH128}

{$ifndef TESTHASH128}
  {$define USEEQUALOP}
{$endif TESTHASH128}

{$ifndef FPC}
  // Delphi is sometimes just buggy: equal operator is not allowed in TestOne<T>
  {$undef USEEQUALOP}
{$endif FPC}

procedure TTestCoreCollections.TestOne<T>(const li: IList<T>);
const
  MAX = 100000;
  ONLYLOG = true; // set to FALSE for verbose benchmarking console output
var
  cop: TArray<T>;
  i: T;
  n: integer;
  v: PVariantArray;
  p: ^T;
  {$ifndef USEEQUALOP}
  p0, p1: ^T;
  {$endif USEEQUALOP}
  da: PDynArray;
  name: RawUtf8;
  timer, all: TPrecisionTimer;
begin
  SetLength(cop, MAX);
  da := li.Data;
  name := da^.Info.ArrayRtti.Name;
  Check(name <> '');
  for i in li do
  begin
   TestFailed('void list');
    {%H-}cop[0] := i;  // the compiler needs to use i somewhere
  end;
  timer.Start;
  for n := 0 to MAX - 1 do
    da^.ItemRandom(@cop[n]);
  NotifyTestSpeed('random % ', [name], MAX, 0, @timer, ONLYLOG);
  all.Start;
  li.Capacity := MAX;
  timer.Start;
  for n := 0 to MAX - 1 do
    CheckEqual(li.Add(cop[n]), n);
  NotifyTestSpeed('add %    ',  [name], MAX, 0, @timer, ONLYLOG);
  CheckEqual(li.Count, MAX);
  //timer.Start;
  li.Clear;
  //NotifyTestSpeed('clear %    ',  [name], MAX, 0, @timer, ONLYLOG);
  li.Count := MAX; // pre allocate + set length
  timer.Start;
  for n := 0 to MAX - 1 do // count + SetItem (faster)
    li.Items[n] := cop[n];
  NotifyTestSpeed('add items %',  [name], MAX, 0, @timer, ONLYLOG);
  li.Clear;
  li.Count := MAX; // pre allocate + set length
  timer.Start;
  p := li.First;   // use direct pointer assignment (fastest)
  for n := 0 to MAX - 1 do
  begin
    p^ := cop[n];
    inc(p);
  end;
  NotifyTestSpeed('add ptr %',  [name], MAX, 0, @timer, ONLYLOG);
  CheckEqual(li.Count, MAX);
  timer.Start;
  for n := 0 to MAX - 1 do
  begin
    {$ifdef USEEQUALOP}
    Check(li[n] = cop[n]);
    {$else}
    i := li[n];
    CheckEqual(da.ItemCompare(@i, @cop[n]), 0, 'getitem');
    {$endif USEEQUALOP}
  end;
  NotifyTestSpeed('getitem %', [name], MAX, 0, @timer, ONLYLOG);
  timer.Start;
  n := 0;
  for i in li do
  begin
    {$ifdef USEEQUALOP}
    Check(i = cop[n]);
    {$else}
    CheckEqual(da.ItemCompare(@i, @cop[n]), 0, 'in');
    {$endif USEEQUALOP}
    inc(n);
  end;
  NotifyTestSpeed('in %     ', [name], MAX, 0, @timer, ONLYLOG);
  CheckEqual(n, MAX);
  NotifyTestSpeed(' IList<%>', [name], MAX * 5, 0, @all, {onlylog=}false);
  timer.Start; // Sort is excluded of main "all" timer since is misleading
  li.Sort;
  NotifyTestSpeed('sort %   ', [name], MAX, 0, @timer, ONLYLOG);
  if TypeInfo(T) = TypeInfo(variant) then
  begin
    v := li.First;
    for n := 0 to MAX - 2 do
      Check(VariantCompare(v[n], v[n+1]) <= 0, 'vc');
    exit; // Sort+Find do not match with variants due to duplicates
  end;
  {$ifdef USEEQUALOP}
  for n := 0 to MAX - 2 do
    Check(li[n] <= li[n+1]); // internal error on Delphi :(
  {$else}
  p1 := li.First;
  p0 := p1;
  inc(p1);
  for n := 0 to MAX - 2 do
  begin
    Check(da.ItemCompare(p0, p1) <= 0); // manual validate sort
    inc(p0);
    inc(p1);
  end;
  {$endif USEEQUALOP}
  timer.Start;
  for n := 0 to MAX - 1 do
  {$ifdef USEEQUALOP}
    Check(li[li.Find(cop[n])] = cop[n], 'sorted find');
  {$else}
  begin
    i := li[li.IndexOf(cop[n])];
    CheckEqual(da.ItemCompare(@i, @cop[n]), 0, 'sorted find');
  end;
  {$endif USEEQUALOP}
  NotifyTestSpeed('find %   ', [name], MAX, 0, @timer, ONLYLOG);
  CheckEqual(li.Count, MAX);
  li.Clear;
  CheckEqual(li.Count, 0);
end;

type
  TClassWithoutRtti = class
  private
    fSoup: RawUtf8;
  public
    property Soup: RawUtf8
      read fSoup write fSoup;
  end;

procedure TTestCoreCollections._IList;
begin
  // background run of the main IList<> validation code
  Run(DoIListSlow, self, 'IList', true, true, false);
  // validate and benchmark all main types using a generic sub method
  // call NewList<> here to circumvent FPC_64 internal error 2010021502 :(
  // - error appears only if T is coming through TestOne<T> generic method
  // - direct call of factory methods from here works fine (as in normal code),
  // and ensures early specifialization is triggered even on FPC x86_64/aarch64
  TestOne<byte>(Collections.NewList<byte>);
  TestOne<word>(Collections.NewList<word>);
  TestOne<integer>(Collections.NewList<integer>);
  TestOne<cardinal>(Collections.NewList<cardinal>);
  TestOne<Int64>(Collections.NewList<Int64>);
  TestOne<QWord>(Collections.NewList<QWord>);
  TestOne<Single>(Collections.NewList<single>);
  TestOne<Double>(Collections.NewList<double>);
  TestOne<TDateTime>(Collections.NewList<TDateTime>);
  TestOne<RawUtf8>(Collections.NewList<RawUtf8>);
  {$ifdef OSWINDOWS} // OleString on Windows only -> = UnicodeString on POSIX
  // disabled since SPECIALIZE_WSTRING is not set
  //TestOne<WideString>(Collections.NewList<WideString>);
  // note: WideString (BSTR API) is way slower than UnicodeString or RawUtf8
  {$endif OSWINDOWS}
  {$ifdef HASVARUSTRING}
  TestOne<UnicodeString>(Collections.NewList<UnicodeString>);
  {$endif HASVARUSTRING}
  TestOne<Variant>(Collections.NewList<Variant>);
  {$ifdef TESTHASH128}
  TestOne<THash128>({$ifdef SPECIALIZE_HASH}
                    Collections.NewList<THash128>
                    {$else}
                    Collections.NewPlainList<THash128>
                    {$endif SPECIALIZE_HASH});
  TestOne<TGuid>({$ifdef SPECIALIZE_HASH}
                 Collections.NewList<TGuid>
                 {$else}
                 Collections.NewPlainList<TGuid>
                 {$endif SPECIALIZE_HASH});
  {$endif TESTHASH128}
end;

procedure TTestCoreCollections.DoIListSlow(Sender: TObject);
const
  MAX = 1000; // not too big since here we validate also brute force searches
var
  i: integer;
  pi: PInteger;
  li: IList<integer>;
  d: double;
  pd: PDouble;
  ld: IList<double>;
  o: TObjectWithID;
  lo: IList<TObjectWithID>;
  s: TClassWithoutRtti;
  ls: IList<TClassWithoutRtti>;
  u: RawUtf8;
  bin: RawByteString;
  pu: PRawUtf8;
  lu: IList<RawUtf8>;
  lh: IList<THash128>;
  h: THash128;
  r: TSynTestFailed;
  lr: IList<TSynTestFailed>;

  procedure CheckAddFrom(const dest: IList<integer>; const expected: RawUtf8);
  begin
    dest.AddFrom(li, 2);
    dest.AddFrom(li, 5);
    dest.AddFrom(li, 6);
    dest.AddFrom(li, 0, 0);
    CheckEqual(dest.ToJson, '[3,4,5]');
    dest.AddFrom(li, 4, 10);
    dest.AddFrom(li, 1, 2);
    dest.AddFrom(li, li.Count - 6); // Offset < 0 = all items
    CheckEqual(dest.ToJson, expected);
  end;

begin
  // manual IList<integer> validation
  li := Collections.NewList<integer>;
  for i in li do
    Check(i < 0);
  li.Capacity := MAX + 1;       // faster Add() thanks to pre-allocation
  CheckEqual(li.Count, 0);
  for i in li do
    Check(i < 0);
  for i in li.Range(-5) do
    Check(i < 0);
  for i := 0 to MAX do          // populate with some data
    CheckEqual(li.Add(i), i);
  for i := 0 to li.Count - 1 do // regular Items[] access
    CheckEqual(li[i], i);
  for i in li do                // use an enumerator - safe and clean
    Check(cardinal(i) <= MAX);
  for i in li.Range(-5) do      // use an enumerator for the last 5 items
    Check(i > MAX - 5);
  for i in li do
    CheckEqual(li.IndexOf(i), i);   // O(n) brute force search
  pi := li.First;
  for i := 0 to li.Count - 1 do // fastest method
  begin
    CheckEqual(pi^, i);
    inc(pi);
  end;
  li := Collections.NewList<integer>([loCreateUniqueIndex]);
  li.Capacity := MAX + 1;
  for i := 0 to MAX do          // populate with some data
    CheckEqual(li.Add(i), i);
  for i in li do                // use an enumerator - safe and clean
    Check(cardinal(i) <= MAX);
  for i in li do
    CheckEqual(li.IndexOf(i), i);   // O(1) hash table search
  li := Collections.NewList<integer>;
  for i := 1 to 5 do
    CheckEqual(li.Add(i), i - 1);
  CheckEqual(li.ToJson, '[1,2,3,4,5]');
  bin := li.ToBinary;
  Check(bin <> '');
  li.Clear;
  CheckEqual(li.ToJson, '[]');
  Check(li.TryFromJson('[ 1, 3, 7 ]'));
  CheckEqual(li.ToJson, '[1,3,7]');
  Check(li.TryFromBinary(bin), 'bin');
  CheckEqual(li.ToJson, '[1,2,3,4,5]');
  li := Collections.NewList<integer>([loCreateUniqueIndex]);
  Check(li.TryFromJson('[1,3,7]'));
  CheckEqual(li.IndexOf(3), 1);
  CheckEqual(li.Add(3), 1);
  CheckEqual(li.Count, 3);
  Check(li.TryFromBinary(bin));
  CheckEqual(li.IndexOf(2), 1);
  CheckEqual(li.Add(2), 1);
  CheckEqual(li.Count, 5);
  CheckEqual(li.IndexOf(7), -1);
  Check(li.TryFromJson('[]'));
  CheckEqual(li.Count, 0);
  CheckEqual(li.IndexOf(2), -1);
  CheckEqual(li.Add(2), 0);
  Check(not li.TryFromJson('[1,3,3,7]'));
  CheckEqual(li.Count, 0);
  CheckEqual(li.IndexOf(3), -1);
  CheckEqual(li.Add(3), 0);
  CheckEqual(li.Add(3), 0);
  CheckEqual(li.Count, 1);
  Check(li.TryFromBinary(bin));
  CheckEqual(li.IndexOf(5), 4);
  // serialize duplicates from a regular list
  li := Collections.NewList<integer>;
  Check(li.TryFromJson('[1,3,3,7]'));
  CheckEqual(li.Count, 4);
  bin := li.ToBinary;
  li := Collections.NewList<integer>([loCreateUniqueIndex]);
  CheckEqual(li.Add(42), 0);
  Check(not li.TryFromBinary(bin));
  CheckEqual(li.Count, 0);
  CheckEqual(li.IndexOf(42), -1);
  CheckEqual(li.IndexOf(3), -1);
  CheckEqual(li.Add(3), 0);
  CheckEqual(li.Add(3), 0);
  CheckEqual(li.Count, 1);
  // append some items from another list
  li := Collections.NewList<integer>;
  li.Capacity := 20; // more than Count
  for i := 1 to 5 do
    li.Add(i);
  CheckAddFrom(Collections.NewList<integer>,
    '[3,4,5,5,2,3,1,2,3,4,5]');
  CheckAddFrom(Collections.NewList<integer>([loCreateUniqueIndex]),
    '[3,4,5,2,1]');
  // manual IList<double> validation
  ld := Collections.NewList<double>;
  for d in ld do
    Check(d < 0);
  ld.Capacity := MAX + 1;       // faster Add() thanks to pre-allocation
  CheckEqual(ld.Count, 0);
  for d in ld do
    Check(d < 0);
  for d in ld.Range(-5) do
    Check(d < 0);
  for i := 0 to MAX do          // populate with some data
    CheckEqual(ld.Add(i), i);
  for i := 0 to ld.Count - 1 do // regular Items[] access
    Check(ld[i] = i);
  for d in ld do                // use an enumerator - safe and clean
    Check((d >= 0) and (d <= MAX));
  for d in ld.Range(-5) do      // use an enumerator for the last 5 items
    Check(d > MAX - 5);
  for d in ld do
    Check(ld.IndexOf(d) = trunc(d));   // O(n) brute force search
  pd := ld.First;
  for i := 0 to ld.Count - 1 do // fastest method
  begin
    Check(pd^ = i);
    inc(pd);
  end;
  ld := Collections.NewList<double>([loCreateUniqueIndex]);
  ld.Capacity := MAX + 1;
  for i := 0 to MAX do          // populate with some data
    CheckEqual(ld.Add(i), i);
  for d in ld do                // use an enumerator - safe and clean
    Check(d <= MAX);
  for d in ld do
    CheckEqual(ld.IndexOf(d), trunc(d));   // O(1) hash table search
  // manual IList<TObjectWithID> validation
  lo := Collections.NewList<TObjectWithID>;
  lo.Capacity := MAX + 1;
  for i := 0 to MAX do
    Check(lo.Add(TObjectWithID.CreateWithID(i)) = i);
  CheckEqual(lo.Count, MAX + 1);
  for i := 0 to lo.Count - 1 do
    CheckEqual(lo[i].IDValue, i);
  for o in lo do
    Check(o.IDValue <= MAX);
  for o in lo.Range(-5) do
    Check(o.IDValue > MAX - 5);
  i := 0;
  for o in lo do
  begin
    CheckEqual(lo.IndexOf(o), i); // O(n) lookup by address
    inc(i);
  end;
  o := nil; // iterative Pop(o) will release the previous o<>nil instances
  for i := 0 to MAX do
    Check(lo.Pop(o, [popFromHead]));
  Check(not lo.Pop(o, [popFromHead]));
  o.Free; // but we still need to release the last o instance
  CheckEqual(lo.Count, 0);
  lo := Collections.NewList<TObjectWithID>([loCreateUniqueIndex]);
  for i := 0 to MAX do
    Check(lo.Add(TObjectWithID.CreateWithID(i)) = i);
  CheckEqual(lo.Count, MAX + 1);
  for i := 0 to MAX do
    CheckEqual(lo.Add(lo[i]), i); // duplicate found by loCreateUniqueIndex
  for i := 0 to MAX do
    CheckEqual(lo.IndexOf(lo[i]), i); // O(1) lookup via loCreateUniqueIndex
  for i := 0 to lo.Count - 1 do
    CheckEqual(lo[i].IDValue, i);
  for o in lo do
    Check(o.IDValue <= MAX);
  for o in lo.Range(-5) do
    Check(o.IDValue > MAX - 5);
  lo := Collections.NewList<TObjectWithID>([loCreateUniqueIndex]);
  i := lo.Add(TObjectWithID.CreateWithID(100));
  Check(i = 0);
  CheckEqual(lo[i].IDValue, 100);
  // manual IList<TClassWithoutRtti> validation
  ls := Collections.NewList<TClassWithoutRtti>;
  ls.Capacity := MAX + 1;
  for i := 0 to MAX do
  begin
    s := TClassWithoutRtti.Create;
    s.Soup := UInt32ToUtf8(i);
    CheckEqual(ls.Add(s), i);
    Check(ls[i] <> nil);
   end;
   for i := 0 to ls.Count - 1 do
     Check(Utf8ToInteger(ls[i].Soup) = i);
  // manual IList<RawUtf8> validation
  lu := Collections.NewList<RawUtf8>;
  for u in lu do
    Check(u = #0);
  lu.Capacity := MAX + 1;
  Check(lu.Count = 0);
  for u in lu do
    Check(u = #0);
  for u in lu.Range(-5) do
    Check(u = #0);
  for i := 0 to MAX do          // populate with some data
    Check(lu.Add(UInt32ToUtf8(i)) = i);
  for i := 0 to lu.Count - 1 do // regular Items[] access
    Check(Utf8ToInteger(lu[i]) = i);
  i := 0;
  for u in lu do                // use an enumerator - safe and clean
  begin
    CheckEqual(Utf8ToInteger(u), i);
    inc(i);
  end;
  for u in lu.Range(-5) do      // use an enumerator for the last 5 items
    Check(Utf8ToInteger(u) > MAX - 5);
  for u in lu do
    CheckEqual(lu.IndexOf(u), Utf8ToInteger(u));   // O(n) brute force search
  pu := lu.First;
  for i := 0 to lu.Count - 1 do // fastest method
  begin
    CheckEqual(Utf8ToInteger(pu^), i);
    inc(pu);
  end;
  lu := Collections.NewList<RawUtf8>([loCreateUniqueIndex]);
  lu.Capacity := MAX + 1;
  for i := 0 to MAX do          // populate with some data
    Check(lu.Add(UInt32ToUtf8(i)) = i);
  i := 0;
  for u in lu do                    // use an enumerator - safe and clean
  begin
    CheckEqual(Utf8ToInteger(u), i);
    CheckEqual(lu.IndexOf(u), i);   // O(1) hash table search
    inc(i);
  end;
  // minimal THash128 compilation check
  {$ifdef SPECIALIZE_HASH}
  lh := Collections.NewList<THash128>;
  {$else}
  lh := Collections.NewPlainList<THash128>;
  {$endif SPECIALIZE_HASH}
  FillZero(h);
  lh.Add(h);
  lh.Sort;
  lh := nil;
  // manual IList<record> validation
  lr := Collections.NewPlainList<TSynTestFailed>;
  lr.Capacity := MAX + 1;
  r.TestName := 'n';
  for i := 0 to MAX do
  begin
    r.Error := IntToStr(i);
    CheckEqual(lr.Add(r), i);
    check(lr[i].Error = r.Error);
   end;
  for i := 0 to lr.Count - 1 do
    Check(lr[i].TestName = 'n');
  for i := 0 to lr.Count - 1 do
    CheckEqual(StrToInt(lr[i].Error), i);
  DoIListSorted;
  DoIListBulkDelete;
end;

function TTestCoreCollections.OnCompareInteger(const A, B): integer;
begin
  result := integer(A) - integer(B);
end;

function SortIntegerDescending(const A, B): integer;
begin
  result := integer(B) - integer(A);
end;

procedure TTestCoreCollections.DoIListSorted;
var
  li, ref: IList<integer>;
  i: integer;
  added: boolean;
  a: TIntegerDynArray;
  da: TDynArray;

  procedure CheckNotSorted;
  var
    i: integer;
  begin
    Check(not li.Sorted);
    for i := 0 to li.Count - 1 do
      CheckEqual(li.IndexOf(li[i]), i);
    li.Sort; // for the next test
    Check(li.Sorted);
  end;

begin
  ref := Collections.NewList<integer>;
  for i := 20 downto 1 do
    ref.Add(i * 10);
  Check(not ref.Sorted);
  li := Collections.NewList<integer>;
  li.AddFrom(ref);
  li.Sort;
  // the list is still sorted after AddSorted()
  CheckEqual(li.AddSorted(15, @added), 1);
  Check(added);
  Check(li.Sorted);
  CheckEqual(li.IndexOf(15), 1);
  // it is not sorted any more after any other modification
  CheckEqual(li.Add(7), 21);
  CheckNotSorted;
  CheckEqual(li.Add(8), 22);
  Check(li.Remove(8));
  CheckNotSorted;
  li[0] := 500;
  CheckNotSorted;
  li.Reverse;
  CheckNotSorted;
  li.Sort(OnCompareInteger, {descending=}true);
  CheckNotSorted;
  li.Sort(@SortIntegerDescending);
  CheckNotSorted;
  Check(li.TryFromBinary(ref.ToBinary));
  CheckNotSorted;
  li.Clear;
  li.Sort; // a void list is sorted
  Check(li.TryFromJson(ref.ToJson));
  CheckNotSorted;
  // direct TDynArray process
  da.InitSpecific(TypeInfo(TIntegerDynArray), a, ptInteger);
  for i := 1 to 20 do
    da.Add(i);
  da.EnsureSorted;
  Check(da.Sorted, 'ordered');
  da.EnsureSorted(@SortIntegerDescending);
  Check(not da.Sorted, 'descending');
  da.EnsureSorted(@SortIntegerDescending);
  Check(not da.Sorted, 'already descending');
  da.EnsureSorted(@SortDynArrayInteger);
  Check(da.Sorted, 'same compare');
  da.SortRange(5, 15, @SortIntegerDescending);
  Check(not da.Sorted, 'range');
  da.Sort;
  Check(da.Sorted, 'default');
  da.SortRange(5, 15);
  Check(da.Sorted, 'default range');
  da.Compare := nil; // Sorted is about the supplied function
  da.Sort(@SortIntegerDescending);
  Check(da.Sorted, 'no compare');
end;

var
  BulkDeleteDestroyed: integer;

type
  TBulkDeleteObject = class(TObject)
  public
    destructor Destroy; override;
  end;

destructor TBulkDeleteObject.Destroy;
begin
  inc(BulkDeleteDestroyed);
  inherited Destroy;
end;

procedure TTestCoreCollections.DoIListBulkDelete;
var
  indexed, weak, raised, bak: boolean;
  pass, n, i, j, expected: integer;
  li: IList<integer>;
  lu: IList<RawUtf8>;
  lo: IList<TBulkDeleteObject>;
  refs: array[0..39] of TBulkDeleteObject;
  snapshot: TArray<RawUtf8>;
  objects: TArray<TBulkDeleteObject>;
  lr: IList<TSynTestFailed>;
  r: TSynTestFailed;
  a: TIntegerDynArray;
  da: TDynArray;
  dh: TDynArrayHashed;
  timer: TPrecisionTimer;
  indexes: array[0..99] of integer;
  method: integer;
begin
  // exercise both hash widths (where supported), and plain lists
  for indexed := false to true do
    for pass := 0 to ord(indexed) do
    begin
      if pass = 0 then
        n := 128
      else
        n := 70000;
      if indexed then
        li := Collections.NewList<integer>([loCreateUniqueIndex])
      else
        li := Collections.NewList<integer>;
      li.Capacity := n;
      for i := 0 to n - 1 do
        li.Add(i);
      li.Sort;
      Check(li.Sorted);
      CheckEqual(li.DeleteRange(-1, 1), 0);
      CheckEqual(li.DeleteRange(0, -1), 0);
      CheckEqual(li.DeleteRange(n - 1, 2), 0);
      CheckEqual(li.DeleteRange(n, 0), 0);
      CheckEqual(li.DeleteSeveral(nil, 1), 0);
      CheckEqual(li.DeleteSeveral([]), 0);
      CheckEqual(li.DeleteSeveral([0, 0]), 0);
      CheckEqual(li.DeleteSeveral([2, 1]), 0);
      CheckEqual(li.DeleteSeveral([-1, 2]), 0);
      CheckEqual(li.DeleteSeveral([0, n]), 0);
      CheckEqual(li.Count, n);
      for i := 0 to n - 1 do
        CheckEqual(li[i], i);
      if indexed then
      begin
        bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
        TSynLog.Family.ExceptionIgnoreCurrentThread := true;
        raised := false;
        try
          li.Count := n + 1;
        except
          on EIList do
            raised := true;
        end;
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
        Check(raised, 'indexed Count cannot grow');
        CheckEqual(li.Count, n);
      end;

      // sparse scattered deletion (mapping), then head/middle/tail ranges
      indexes[0] := 1;
      indexes[1] := n - 2;
      CheckEqual(li.DeleteSeveral(pointer(@indexes), 2), 2);
      CheckEqual(li.IndexOf(1), -1);
      CheckEqual(li.IndexOf(n - 2), -1);
      CheckEqual(li.DeleteRange(0, 2), 2); // 0, 2
      CheckEqual(li.DeleteRange(1, 2), 2); // 4, 5
      CheckEqual(li.DeleteRange(li.Count - 1, 1), 1); // n-1
      Check(li.Delete(0)); // 3, also indexed single deletion
      Check(not li.Delete(-1));
      CheckEqual(li.Count, n - 8);
      Check(li.Sorted);
      for i := 0 to li.Count - 1 do
      begin
        CheckEqual(li[i], i + 6);
        if indexed or (n < 1000) then
          CheckEqual(li.IndexOf(i + 6), i);
      end;
      // dense contiguous deletion (rehash), then dense scattered
      CheckEqual(li.DeleteRange(2, li.Count - 5), n - 13);
      CheckEqual(li.Count, 5);
      CheckEqual(li[0], 6);
      CheckEqual(li[1], 7);
      CheckEqual(li[2], n - 5);
      CheckEqual(li[4], n - 3);
      CheckEqual(li.DeleteSeveral([1, 3]), 2);
      CheckEqual(li.Count, 3);
      CheckEqual(li[0], 6);
      CheckEqual(li[1], n - 5);
      CheckEqual(li[2], n - 3);
      for i := 0 to li.Count - 1 do
        CheckEqual(li.IndexOf(li[i]), i);
      CheckEqual(li.IndexOf(7), -1);
      CheckEqual(li.Add(7), 3);
      if indexed then
        CheckEqual(li.Add(7), 3);
      CheckEqual(li.DeleteSeveral([0, 1, 2, 3]), 4);
      CheckEqual(li.Count, 0);
      CheckEqual(li.IndexOf(7), -1);
      CheckEqual(li.Add(7), 0);
      CheckEqual(li.DeleteRange(0, 1), 1);
      CheckEqual(li.Count, 0);
    end;

  // shared managed array: both compaction paths preserve its snapshot
  lu := Collections.NewList<RawUtf8>([loCreateUniqueIndex, loCaseInsensitive]);
  for i := 0 to 99 do
    lu.Add('key' + UInt32ToUtf8(i));
  snapshot := lu.AsArray;
  CheckEqual(lu.DeleteSeveral([1, 3]), 2);
  CheckEqual(lu.DeleteRange(1, 2), 2); // keys 2 and 4
  CheckEqual(lu.IndexOf('KEY2'), -1);
  CheckEqual(lu.IndexOf('KEY5'), 1);
  CheckEqual(lu.Add('KEY5'), 1);
  CheckEqual(lu.Count, 96);
  for i := 0 to high(snapshot) do
    CheckEqual(snapshot[i], 'key' + UInt32ToUtf8(i));
  CheckEqual(snapshot[99], 'key99');
  snapshot := lu.AsArray; // share the new array for a range deletion
  CheckEqual(lu.DeleteRange(0, 2), 2);
  CheckEqual(lu.IndexOf('KEY6'), 0);
  CheckEqual(snapshot[0], 'key0');
  CheckEqual(snapshot[1], 'key5');
  lu.Clear;
  CheckEqual(snapshot[95], 'key99');
  snapshot := nil;

  // Count and Capacity truncation, including COW and indexed tail removal
  for indexed := false to true do
  begin
    if indexed then
      lu := Collections.NewList<RawUtf8>([loCreateUniqueIndex])
    else
      lu := Collections.NewList<RawUtf8>;
    lu.Capacity := 64;
    for i := 0 to 9 do
      lu.Add(UInt32ToUtf8(i));
    lu.Sort;
    snapshot := lu.AsArray;
    lu.Count := 9;
    CheckEqual(lu.Count, 9);
    Check(lu.Sorted);
    CheckEqual(lu.IndexOf('9'), -1);
    CheckEqual(snapshot[9], '9');
    lu.Capacity := 8;
    CheckEqual(lu.Count, 8);
    CheckEqual(lu.Capacity, 8);
    CheckEqual(lu.IndexOf('8'), -1);
    CheckEqual(lu.IndexOf('7'), 7);
    CheckEqual(snapshot[8], '8');
    CheckEqual(lu.Add('8'), 8);
    if not indexed then
    begin
      lu.Count := 8;
      lu.Count := 9;
      CheckEqual(lu[8], ''); // truncated managed tail has been finalized
    end;
    lu.Count := 0;
    CheckEqual(lu.Count, 0);
    CheckEqual(lu.Add('8'), 0);
    snapshot := nil;
  end;

  // value-based bulk removal: one original match per requested value
  li := Collections.NewList<integer>;
  li.Add(1);
  li.Add(2);
  li.Add(1);
  li.Add(3);
  li.Add(1);
  CheckEqual(li.RemoveSeveral([]), 0);
  CheckEqual(li.RemoveSeveral([2, 1, 1, -1]), 2);
  CheckEqual(li.Count, 3);
  CheckEqual(li[0], 1);
  CheckEqual(li[1], 3);
  CheckEqual(li[2], 1);
  CheckEqual(li.RemoveAll(1), 2);
  CheckEqual(li.RemoveAll(1), 0);
  CheckEqual(li.Count, 1);
  CheckEqual(li[0], 3);
  CheckEqual(li.RemoveSeveral([3]), 1);
  CheckEqual(li.Count, 0);

  // case-insensitive comparison and shared managed array
  for indexed := false to true do
  begin
    if indexed then
      lu := Collections.NewList<RawUtf8>([loCreateUniqueIndex, loCaseInsensitive])
    else
      lu := Collections.NewList<RawUtf8>([loCaseInsensitive]);
    for i := 0 to 39 do
      lu.Add('key' + UInt32ToUtf8(i));
    snapshot := lu.AsArray;
    CheckEqual(lu.RemoveSeveral(['KEY2', 'key0', 'key2', 'absent']), 2);
    CheckEqual(lu.IndexOf('KEY2'), -1);
    CheckEqual(lu.IndexOf('KEY3'), 1);
    CheckEqual(lu.RemoveAll('KEY3'), 1);
    CheckEqual(lu.RemoveAll('KEY3'), 0);
    CheckEqual(lu.Add('KEY2'), 37);
    CheckEqual(snapshot[0], 'key0');
    CheckEqual(snapshot[2], 'key2');
    CheckEqual(snapshot[39], 'key39');
    snapshot := nil;
  end;
  // no explicit comparer: fall back to RTTI as IndexOf() does
  lu := Collections.NewList<RawUtf8>;
  lu.Add('one');
  lu.Add('two');
  lu.Add('one');
  lu.Comparer := nil;
  CheckEqual(lu.RemoveAll('one'), 2);
  CheckEqual(lu.Count, 1);
  CheckEqual(lu[0], 'two');

  // managed record finalization
  lr := Collections.NewPlainList<TSynTestFailed>;
  for i := 0 to 4 do
  begin
    r.TestName := 'item';
    r.Error := IntToStr(i);
    lr.Add(r);
  end;
  CheckEqual(lr.DeleteRange(1, 2), 2);
  Check(lr[1].Error = '3', 'lr1');
  CheckEqual(lr.DeleteSeveral([0, 2]), 2);
  Check(lr[0].Error = '3', 'lr0');
  lr := nil;

  // owned objects and weak references, including rejection of shared
  // owned arrays BEFORE modifying the hash table
  for weak := false to true do
  begin
    BulkDeleteDestroyed := 0;
    if weak then
      lo := Collections.NewList<TBulkDeleteObject>([loCreateUniqueIndex, loNoFinalize])
    else
      lo := Collections.NewList<TBulkDeleteObject>([loCreateUniqueIndex]);
    for i := 0 to high(refs) do
    begin
      refs[i] := TBulkDeleteObject.Create;
      lo.Add(refs[i]);
    end;
    if not weak then
    begin
      objects := lo.AsArray;
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        raised := false;
        try
          lo.DeleteRange(1, 1);
        except
          on EDynArray do
            raised := true;
        end;
        Check(raised, 'shared owned array');
        CheckEqual(lo.Count, length(refs));
        CheckEqual(lo.IndexOf(refs[1]), 1);
        raised := false;
        try
          lo.DeleteSeveral([1, 3]); // sparse mapped path must also fail safely
        except
          on EDynArray do
            raised := true;
        end;
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
      Check(raised, 'shared owned array, scattered deletion');
      CheckEqual(lo.Count, length(refs));
      CheckEqual(lo.IndexOf(refs[1]), 1);
      CheckEqual(lo.IndexOf(refs[3]), 3);
      objects := nil;
    end;
    CheckEqual(lo.DeleteRange(1, 2), 2);
    CheckEqual(lo.Count, length(refs) - 2);
    Check(lo[1] = refs[3]);
    CheckEqual(lo.DeleteSeveral([0, 2]), 2);
    Check(lo[0] = refs[3]);
    CheckEqual(lo.IndexOf(refs[3]), 0);
    CheckEqual(BulkDeleteDestroyed, 4 * ord(not weak));
    CheckEqual(lo.RemoveSeveral([refs[5], refs[6], refs[5]]), 2);
    CheckEqual(lo.RemoveAll(refs[7]), 1);
    CheckEqual(BulkDeleteDestroyed, 7 * ord(not weak));
    lo := nil;
    if weak then
      for i := 0 to high(refs) do
        refs[i].Free;
    CheckEqual(BulkDeleteDestroyed, length(refs));
  end;

  // direct core APIs, without an external count
  SetLength(a, 40);
  for i := 0 to high(a) do
    a[i] := i;
  dh.Init(TypeInfo(TIntegerDynArray), a);
  dh.ForceReHash;
  CheckEqual(dh.DeleteRange(2, 3, false), 3);
  CheckEqual(dh.DeleteRange(37, 1, false), 0);
  for i := 0 to 39 do
  begin
    expected := i;
    if (i >= 2) and (i <= 4) then
      expected := -1
    else if i > 4 then
      dec(expected, 3);
    CheckEqual(dh.FindHashed(i), expected);
  end;
  CheckEqual(dh.DeleteRange(0, 30), 30); // explicit full rehash path
  CheckEqual(length(a), 7);
  for i := 33 to 39 do
    CheckEqual(dh.FindHashed(i), i - 33);
  a := nil;

  // small measured comparison: physical deletion only; allocation/setup
  // excluded, same contiguous range and post-deletion checks for each method
  for i := 0 to high(indexes) do
    indexes[i] := 5000 + i;
  for method := 0 to 2 do
  begin
    SetLength(a, 10000);
    for i := 0 to high(a) do
      a[i] := i;
    da.Init(TypeInfo(TIntegerDynArray), a);
    timer.Start;
    case method of
      0:
        for j := high(indexes) downto 0 do
          da.Delete(indexes[j]);
      1:
        da.DeleteSeveral(pointer(@indexes), length(indexes));
      2:
        da.DeleteRange(indexes[0], length(indexes));
    end;
    NotifyTestSpeed('bulk delete method %', [method], length(indexes), 0,
      @timer, {onlylog=}true);
    CheckEqual(length(a), 9900);
    for i := 0 to high(a) do
      if i < 5000 then
        CheckEqual(a[i], i)
      else
        CheckEqual(a[i], i + 100);
    a := nil;
  end;
end;

procedure TTestCoreCollections.DoIKeyValueBulkDelete;
var
  di: IKeyValue<integer, Int64>;
  du: IKeyValue<RawUtf8, RawUtf8>;
  i, j: integer;
  v: RawUtf8;
begin
  di := Collections.NewKeyValue<integer, Int64>([kvoThreadSafe]);
  for i := 0 to 99 do
    di.Add(i, Int64(i) * 100);
  CheckEqual(di.RemoveSeveral([]), 0);
  CheckEqual(di.RemoveSeveral([99, 2, 0, 2, -1]), 3);
  CheckEqual(di.Count, 97);
  CheckEqual(di.RemoveSeveral([0, 2, 99]), 0);
  di.ReadLock;
  try
    j := 0;
    for i := 0 to 99 do
      if (i <> 0) and (i <> 2) and (i <> 99) then
      begin
        CheckEqual(di.Key[j], i);
        CheckEqual(di.Value[j], Int64(i) * 100);
        inc(j);
      end;
  finally
    di.ReadUnLock;
  end;
  Check(di.TryAdd(2, 123));
  CheckEqual(di[2], 123);
  CheckEqual(di.RemoveSeveral([2]), 1);
  Check(not di.ContainsKey(2));

  du := Collections.NewKeyValue<RawUtf8, RawUtf8>([kvoKeyCaseInsensitive]);
  du.Add('Alpha', 'one');
  du.Add('Beta', 'two');
  du.Add('Gamma', 'three');
  CheckEqual(du.RemoveSeveral(['BETA', 'alpha', 'beta', 'missing']), 2);
  CheckEqual(du.Count, 1);
  Check(du.TryGetValue('GAMMA', v));
  CheckEqual(v, 'three');
  CheckEqual(du.RemoveSeveral(['gamma']), 1);
  CheckEqual(du.Count, 0);
  Check(du.TryAdd('beta', 'again'));
  CheckEqual(du['BETA'], 'again');
end;

procedure TTestCoreCollections._IKeyValue;
const
  MAX = 100000; // keys are hashed so we can have some
var
  i: integer;
  vi: Int64;
  di: IKeyValue<integer, Int64>;
  ei: TPair<integer, Int64>;
  ui: IKeyValue<SynUnicode, integer>;
  u: RawUtf8;
  s: SynUnicode;
  pu: PRawUtf8Array;
  vu: double;
  du: IKeyValue<RawUtf8, double>;
  bin: RawByteString;
  eu: TPair<RawUtf8, double>;
  setcapa: boolean;
  setcapatxt: PUtf8Char;
  timer: TPrecisionTimer;
begin
  setcapatxt := nil;
  for setcapa := false to true do
  begin
    // manual IKeyValue<integer, Int64> validation
    di := Collections.NewKeyValue<integer, Int64>;
    if setcapa then
    begin
      di.Capacity := MAX + 1;
      setcapatxt := ' capa';
    end;
    timer.Start;
    for i := 0 to MAX do
      if i < 1000 then
        di.Add(i, i)
      else
        Check(di.TryAdd(i, i));
    CheckEqual(di.Count, MAX + 1);
    NotifyTestSpeed('integer,Int64 % add', [setcapatxt], MAX, 0, @timer);
    for i := 0 to MAX do
    begin
      Check(not di.TryAdd(i, i));
      Check(di.ContainsKey(i)); // key is searched with O(1) hashing
      if i < 1000 then          // value is searched as O(n)
        Check(di.ContainsValue(i));
      Check(di[i] = i);
      Check(di.TryGetValue(i, vi));
      Check(vi = i);
    end;
    timer.Start;
    for i := 0 to MAX do
      Check(di[i] = i);
    NotifyTestSpeed('integer,Int64 % get', [setcapatxt], MAX, 0, @timer);
    timer.Start;
    for i := 0 to MAX do
    begin
      Check(di.Key[i] = i);
      Check(di.Value[i] = i);
    end;
    NotifyTestSpeed('integer,Int64 % iter', [setcapatxt], MAX, 0, @timer);
    CheckEqual(di.Count, MAX + 1);
    timer.Start;
    i := 0;
    for ei in di do
    begin
      Check(ei.Key = i);
      Check(ei.Value = i);
      inc(i);
    end;
    NotifyTestSpeed('integer,Int64 % enum', [setcapatxt], MAX, 0, @timer);
    CheckEqual(i, MAX + 1);
    di.Clear;
    CheckEqual(di.Count, 0);
    for ei in di do
      Check(false);
    // manual IKeyValue<RawUtf8, double> validation
    du := Collections.NewKeyValue<RawUtf8, double>([kvoDefaultIfNotFound]);
    if setcapa then
      du.Capacity := MAX + 1;
    timer.Start;
    for i := 0 to MAX do
    begin
      UInt32ToUtf8(i, u);
      vu := i;
      if i < 1000 then
        du.Add(u, vu)
      else
        Check(du.TryAdd(u, vu));
    end;
    CheckEqual(du.Count, MAX + 1);
    NotifyTestSpeed('RawUtf8,double% add', [setcapatxt], MAX, 0, @timer);
    for i := 0 to MAX do
    begin
      UInt32ToUtf8(i, u);
      vu := i;
      Check(not du.TryAdd(u, vu));
      Check(du.ContainsKey(u));
      Check(du.GetItem(u) = vu);
      Check(du[u] = vu);
      Check(du.GetValueOrDefault(u, -1) = vu);
      if i < 1000 then
        Check(du.ContainsValue(vu));
      Check(du.TryGetValue(u, vu));
      Check(vu = i);
      UInt32ToUtf8(i + (MAX * 2), u);
      Check(not du.ContainsKey(u));
      Check(not du.TryGetValue(u, vu));
      Check(du[u] = 0); // kvoDefaultIfNotFound was set
    end;
    timer.Start;
    pu := du.Data.Keys.Value^; // fastest way to browse all keys
    for i := 0 to MAX do
      Check(du[pu[i]] = i);
    NotifyTestSpeed('RawUtf8,double% get', [setcapatxt], MAX, 0, @timer);
    timer.Start;
    for i := 0 to MAX do
    begin
      Check(du.Key[i] = pu[i]);
      Check(du.Value[i] = i);
    end;
    NotifyTestSpeed('RawUtf8,double% iter', [setcapatxt], MAX, 0, @timer);
    CheckEqual(du.Count, MAX + 1);
    timer.Start;
    i := 0;
    for eu in du do
    begin
      Check(eu.Key = pu[i]);
      Check(eu.Value = i);
      inc(i);
    end;
    NotifyTestSpeed('RawUtf8,double% enum', [setcapatxt], MAX, 0, @timer);
    CheckEqual(i, MAX + 1);
    du.Clear;
    Check(du.Count = 0);
  end;
  Check(du.Count = 0);
  CheckEqual(du.ToJson, 'null');
  du.Add('a',1.0);
  du.Add('b',2.0);
  CheckEqual(du.ToJson, '{"a":1,"b":2}');
  bin := du.ToBinary;
  Check(bin <> '', 'tobin');
  Check(du.TryFromJson('{c:3.14,d:5}'));
  CheckEqual(du.ToJson, '{"c":3.14,"d":5}');
  du.Clear;
  Check(du.Count = 0);
  Check(du.TryFromBinary(bin));
  CheckEqual(du.ToJson, '{"a":1,"b":2}');
  // manual IKeyValue<SynUnicode, integer> validation
  ui := Collections.NewKeyValue<SynUnicode, integer>;
  Utf8ToSynUnicode(RawUtf8OfChar('x', 300), s); // used to trigger GPF
  CheckEqual(length(s), 300);
  CheckEqual(ui.Count, 0);
  Check(not ui.TryGetValue(s, i));
  i := 100;
  ui.Add(s, i);
  CheckEqual(ui.Count, 1);
  i := 0;
  Check(ui.TryGetValue(s, i));
  CheckEqual(i, 100);
  CheckEqual(ui.Count, 1);
  Check(not ui.TryGetValue('abc', i));
  ui.Add('abc', 10);
  Check(ui.TryGetValue('abc', i));
  CheckEqual(i, 10);
  CheckEqual(ui.Count, 2);
  DoIKeyValueBulkDelete;
end;


{$ifdef FPC}
  {$WARN 4046 off} // needed with FPC generics.collections unit
{$endif FPC}

type
  TBenchmark = function(count: integer): string;

const
  SEARCH_INT = 1000;
  {$ifdef FPC}
  SEARCH_UTF = 10; // FPC generics use AnsiCompareStr() which is awfully slow
  {$else}
  SEARCH_UTF = 100;
  {$endif FPC}

function mORMotList1(count: integer): string;
var
  l: IList<integer>;
  i: integer;
begin
  result := 'mORMot IList<integer>';
  l := Collections.NewList<integer>;
  //l.Capacity := count;
  for i := 1 to count do
    l.Add(i);
  for i := 0 to l.Count - 1 do
    if l[i] = 0 then
      result := '';
  for i in l do
    if i = 0 then
      result := '';
  for i := count downto count - SEARCH_INT do
    if i > 0 then
      if l.IndexOf(i) < 0 then
        result := '';
end;

{$ifdef RTL_BENCH}
function systemList1(count: integer): string;
var
  l: generics.collections.TList<integer>;
  i: integer;
begin
  result := 'system TList<integer>';
  l := generics.collections.TList<integer>.Create;
  try
    //l.Capacity := count;
    for i := 1 to count do
      l.Add(i);
    for i := 0 to l.Count - 1 do
      if l[i] = 0 then
        result := '';
    for i in l do
      if i = 0 then
        result := '';
    for i := count downto count - SEARCH_INT do
      if i > 0 then
        if l.IndexOf(i) < 0 then
          result := '';
  finally
    l.Free;
  end;
end;
{$endif RTL_BENCH}

function mORMotList2(count: integer): string;
var
  l: IList<RawUtf8>;
  i: integer;
  u: RawUtf8;
begin
  result := 'mORMot IList<RawUtf8>';
  l := Collections.NewList<RawUtf8>;
  //l.Capacity := count;
  for i := 1 to count do
    l.Add(UInt32ToUtf8(i));
  for i := 0 to l.Count - 1 do
    if l[i] = '' then
      result := '';
  for u in l do
    if u = '' then
      result := '';
  for i := count downto count - SEARCH_UTF do
    if i > 0 then
      if l.IndexOf(UInt32ToUtf8(i)) < 0 then
        result := '';
end;

{$ifdef RTL_BENCH}
function systemList2(count: integer): string;
var
  l: generics.collections.TList<RawUtf8>;
  i: integer;
  u: RawUtf8;
begin
  result := 'system TList<RawUtf8>';
  l := generics.collections.TList<RawUtf8>.Create;
  try
    //l.Capacity := count;
    for i := 1 to count do
      l.Add(UInt32ToUtf8(i));
    for i := 0 to l.Count - 1 do
      if l[i] = '' then
        result := '';
    for u in l do
      if u = '' then
        result := '';
    for i := count downto count - SEARCH_UTF do
      if i > 0 then
        if l.IndexOf(UInt32ToUtf8(i)) < 0 then
          result := '';
  finally
    l.Free;
  end;
end;
{$endif RTL_BENCH}

function mORMotKeyValue1(count: integer): string;
var
  d: IKeyValue<integer, integer>;
  p: TPair<integer, integer>;
  i: integer;
begin
  result := 'mORMot IKeyValue<int,int>';
  d := Collections.NewKeyValue<integer, integer>;
  //d.Capacity := count;
  for i := 1 to count do
    d.Add(i, i shl 3);
  for i := 1 to d.Count do
    if d[i] <> i shl 3 then
      result := '';
  for p in d do
    if (p.Key = 0) or
       (p.Value = 0) then
      result := '';
  for i := count downto count - SEARCH_INT do
    if i > 0 then
      if not d.ContainsValue(i shl 3) then
        result := '';
end;

{$ifdef RTL_BENCH}
function systemMap1(count: integer): string;
var
  d: TDictionary<integer, integer>;
  p: generics.collections.TPair<integer, integer>;
  i: integer;
begin
  result := 'system TDictionary<int,int>';
  d := TDictionary<integer, integer>.Create;
  try
    //d.Capacity := count;
    for i := 1 to count do
      d.Add(i, i shl 3);
    for i := 1 to d.Count do
      if d[i] <> i shl 3 then
        result := '';
    for p in d do
      if (p.Key = 0) or
         (p.Value = 0) then
        result := '';
    for i := count downto count - SEARCH_INT do
      if i > 0 then
        if not d.ContainsValue(i shl 3) then
          result := '';
  finally
    d.Free;
  end;
end;
{$endif RTL_BENCH}

function mORMotKeyValue2(count: integer): string;
var
  d: IKeyValue<RawUtf8, integer>;
  p: TPair<RawUtf8, integer>;
  i: integer;
begin
  result := 'mORMot IKeyValue<utf,int>';
  d := Collections.NewKeyValue<RawUtf8, integer>;
  //d.Capacity := count;
  for i := 1 to count do
    d.Add(UInt32ToUtf8(i), i);
  for i := 1 to d.Count do
    if d[UInt32ToUtf8(i)] <> i then
      result := '';
  for p in d do
    if (p.Key = '') or
       (p.Value = 0) then
      result := '';
  for i := count downto count - SEARCH_UTF do
    if i > 0 then
      if not d.ContainsValue(i) then
        result := '';
end;

{$ifdef RTL_BENCH}
function systemMap2(count: integer): string;
var
  d: TDictionary<RawUtf8, integer>;
  p: generics.collections.TPair<RawUtf8, integer>;
  i: integer;
begin
  result := 'system TDictionary<utf,int>';
  d := TDictionary<RawUtf8, integer>.Create;
  try
    //d.Capacity := count;
    for i := 1 to count do
      d.Add(UInt32ToUtf8(i), i);
    for i := 1 to d.Count do
      if d[UInt32ToUtf8(i)] <> i then
        result := '';
    for p in d do
      if (p.Key = '') or
         (p.Value = 0) then
        result := '';
    for i := count downto count - SEARCH_UTF do
      if i > 0 then
        if not d.ContainsValue(i) then
          result := '';
  finally
    d.Free;
  end;
end;
{$endif RTL_BENCH}

{
  the list of all benchmark sub-routines
  - our test case consists in adding, getting, enumerating, then searching
  - to be fair, for basic features (adding + getting + enumerating), mORMot
  generics are slightly slower than latest Delphi generics.collection
  unit - but faster than FPC generics anyway
  - mORMot generics increases the .dcu size much less than Delphi's RTL
  e.g. size of test.core.collections.dcu with Delphi 11.1 on Win32:
    default mormot.core.generics:       24 KB
    NOSPECIALIZE mormot.core.generics:  47 KB
    default mormot.core.generics + Delphi generics.collection: 199 KB
    (for only 4 generics collections definition)
  - but our extended test with value searching let mORMot outperforms both
  Delphi and FPC RTL, even more the FPC generics which use the very slow
  AnsiCompareStr() call - for no benefit, and no Delphi compatibility
}
const
  {$ifdef RTL_BENCH}
  BENCHS: array[0..7] of TBenchmark = (
    systemList1,
    mORMotList1,
    systemList2,
    mORMotList2,
    systemMap1,
    mORMotKeyValue1,
    systemMap2,
    mORMotKeyValue2);
  {$else}
  BENCHS: array[0..3] of TBenchmark = (
    mORMotList1,
    mORMotList2,
    mORMotKeyValue1,
    mORMotKeyValue2);
  {$endif RTL_BENCH}

procedure TTestCoreCollections.RunBenchmark(Sender: TObject);
const
  REP = 4;
var
  func: TBenchMark;
  timer1, timer2: TPrecisionTimer;
  name: string;
  i, j, mul, n, max, tot: PtrInt;
begin
  func := BENCHS[PtrInt(Sender)];
  max := 10;
  for i := 1 to REP - 1 do
    max := max * 20;
  timer1.Start;
  tot := 0;
  n := 10;
  for i := 1 to REP do
  begin
    timer2.Start;
    mul := max div n; // to have big enough time
    for j := 1 to mul do
    begin
      name := func(n);
      Check(name <> '');
    end;
    NotifyTestSpeed('size=%', [n], n * mul, 0, @timer2, {onlylog=}true);
    inc(tot, n * mul);
    n := n * 20;
  end;
  NotifyTestSpeed(name, tot, 0, @timer1);
end;

procedure TTestCoreCollections.Benchmark;
var
  b: PtrInt;
begin
  for b := low(BENCHS) to high(BENCHS) do
    Run(RunBenchmark, pointer(b), '', {threaded=}true, {notify=}false);
  RunWait({notify=}false);
end;

{$else}

uses
  mormot.core.test;

type
  TTestCoreCollections = class(TSynTestCase)
  published
    procedure UnsupportedCompiler;
  end;

implementation

procedure TTestCoreCollections.UnsupportedCompiler;
begin
end;

{$endif HASGENERICS} // do-nothing unit on oldest compilers


end.

