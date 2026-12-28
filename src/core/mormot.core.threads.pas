/// Framework Core Multi-Threading Support
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.core.threads;

{
  *****************************************************************************

   High-Level Multi-Threading features shared by all framework units
    - TThreads thread-safe wrapper
    - IAutoFree and IAutoLocker Reference-Counted Process
    - Thread-Safe TSynQueue and TPendingTaskList
    - Thread-Safe ILockedDocVariant Storage
    - Background Thread Processing
    - Parallel Execution in a Thread Pool
    - Server Process Oriented Thread Pool
    - TPipeStream Read/Write synchronization between two threads

  *****************************************************************************
}

interface

{$I ..\mormot.defines.inc}

uses
  sysutils,
  classes,
  {$ifndef PUREMORMOT2}
  syncobjs, // please favor TSynEvent from mormot.core.os instead of TEvent
  {$endif PUREMORMOT2}
  mormot.core.base,
  mormot.core.os,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.rtti,
  mormot.core.buffers,
  mormot.core.data,
  mormot.core.variants,
  mormot.core.json,
  mormot.core.log;


{$ifndef PUREMORMOT2}

const
  // defined here to avoid explicit link to syncobjs in uses clause
  wrSignaled = syncobjs.wrSignaled;
  wrTimeout  = syncobjs.wrTimeout;
  wrError    = syncobjs.wrError;

type
  /// defined here to avoid explicit link to syncobjs in uses clause
  // - note that you may better use TSynEvent from mormot.core.os.pas
  TWaitResult = syncobjs.TWaitResult;

  /// defined here to avoid explicit link to syncobjs in uses clause
  // - note that you may better use TSynEvent from mormot.core.os.pas
  TEvent = syncobjs.TEvent;

{$endif PUREMORMOT2}


{ ************* TThreads thread-safe wrapper }

type
  /// exception class raised by this unit
  ESynThread = class(ESynException);

  /// a dynamic array of TThread
  TThreadDynArray = array of TThread;
  PThreadDynArray = ^TThreadDynArray;

  /// maintain a thread-safe list of TThread instances
  {$ifdef USERECORDWITHMETHODS}
  TThreads = record
  {$else}
  TThreads = object
  {$endif USERECORDWITHMETHODS}
  public
    /// make this list thread-safe
    Safe: TLightLock;
    /// the actual dynamic array of TThread instances
    List: TThreadDynArray;
    /// thread-safe add an item to the list
    procedure Add(t: TThread);
    /// notify the list that a thread is finished and about to be destroyed
    procedure Terminated(t: TThread);
    /// trigger all List^[].Terminate
    procedure Terminate;
    /// trigger all List^[].Terminate and wait for List^ = nil via Terminated
    // - so each background thread should notify
    procedure TerminateAndWait(secs: integer; sender: TObject = nil;
      logclass: TSynLogClass = nil);
  end;


{ ************ IAutoFree and IAutoLocker Reference-Counted Process }

{ WARNING:
    FPC and Delphi 10.4+ do require an explicit local variable or "with"
    clause to keep the reference locked - previous behavior was to keep the
    variable up to the end of the method, which is not the case any more.
}

type
  /// interface for TAutoFree to register another TObject instance
  // to an existing IAutoFree local variable
  // - WARNING: both FPC and Delphi 10.4+ don't keep the IAutoFree instance
  // up to the end-of-method -> you should not use TAutoFree for new projects :(
  IAutoFree = interface
    procedure Another(var objVar; obj: TObject);
    /// do-nothing method to circumvent the Delphi 10.4 IAutoFree early release
    procedure ForMethod;
  end;

  /// simple reference-counted storage for local objects
  // - WARNING: both FPC and Delphi 10.4+ don't keep the IAutoFree instance
  // up to the end-of-method -> you should not use TAutoFree for new projects :(
  // - be aware that it won't implement a full ARC memory model, but may be
  // just used to avoid writing some try ... finally blocks on local variables
  // - use with caution, only on well defined local scope, via a "with" clause
  // or a local variable
  TAutoFree = class(TInterfacedObject, IAutoFree)
  protected
    fObject: TObject;
    fObjectList: array of TObject;
    // do-nothing method to circumvent the Delphi 10.4 IAutoFree early release
    procedure ForMethod;
  public
    /// initialize the TAutoFree class for one local variable
    // - do not call this constructor, but class function One() instead
    constructor Create(var localVariable; obj: TObject); reintroduce; overload;
    /// initialize the TAutoFree class for several local variables
    // - do not call this constructor, but class function Several() instead
    constructor Create(const varObjPairs: array of pointer); reintroduce; overload;
    /// protect one local TObject variable instance life time
    // - for instance, instead of writing:
    // !var
    // !  myVar: TMyClass;
    // !begin
    // !  myVar := TMyClass.Create;
    // !  try
    // !    ... use myVar
    // !  finally
    // !    myVar.Free;
    // !  end;
    // !end;
    // - you may write:
    // !var
    // !  myVar: TMyClass;
    // !begin
    // !  with TAutoFree.One(myVar,TMyClass.Create) do
    // !  begin
    // !  ... use myVar
    // !  end; // Delphi 10.4 and later: myVar will be released here
    // !  ... some other code
    // !end; // Delphi 10.3 and sooner: myVar will be released here
    // - warning: under FPC, you should assign the result of this method to a local
    // IAutoFree variable - see bug http://bugs.freepascal.org/view.php?id=26602
    // - Delphi 10.4 also did change it and release the IAutoFree before the
    // end of the current method, so we inlined a void method call trying to
    // circumvent this problem - https://quality.embarcadero.com/browse/RSP-30050
    // - for both Delphi 10.4+ and FPC, you may use with TAutoFree.One() do
    class function One(var localVariable; obj: TObject): IAutoFree;
      {$ifdef ISDELPHI104} inline; {$endif}
    /// protect several local TObject variable instances life time
    // - specified as localVariable/objectInstance pairs
    // - you may write:
    // !var
    // !  var1, var2: TMyClass;
    // !begin
    // !  with TAutoFree.Several([
    // !    @var1,TMyClass.Create,
    // !    @var2,TMyClass.Create]) do
    // !  begin
    // !  ... use var1 and var2
    // !  end;
    // !  ... some other code
    // !end;
    // - warning: under FPC, you should assign the result of this method to a local
    // IAutoFree variable - see bug http://bugs.freepascal.org/view.php?id=26602
    // - Delphi 10.4 also did change it and release the IAutoFree before the
    // end of the current method, and an "array of pointer" cannot be inlined
    // by the Delphi compiler, so you could explicitly call ForMethod:
    // !  TAutoFree.Several([
    // !    @var1,TMyClass.Create,
    // !    @var2,TMyClass.Create]).ForMethod;
    class function Several(const varObjPairs: array of pointer): IAutoFree;
    /// protect another TObject variable to an existing IAutoFree instance life time
    // - you may write:
    // !var
    // !  var1, var2: TMyClass;
    // !  auto: IAutoFree;
    // !begin
    // !  auto := TAutoFree.One(var1,TMyClass.Create);,
    // !  .... do something
    // !  auto.Another(var2,TMyClass.Create);
    // !  ... use var1 and var2
    // !end; // here var1 and var2 will be released since local auto is explicit
    procedure Another(var localVariable; obj: TObject);
    /// will finalize the associated TObject instances
    // - note that releasing the TObject instances won't be protected, so
    // any exception here may induce a memory leak: use only with "safe"
    // simple objects, e.g. mORMot's TOrm
    destructor Destroy; override;
  end;


  /// an interface used by TAutoLocker to protect multi-thread execution
  IAutoLocker = interface
    ['{97559643-6474-4AD3-AF72-B9BB84B4955D}']
    /// enter the mutex
    // - any call to Enter should be ended with a call to Leave, and
    // protected by a try..finally block, as such:
    // !begin
    // !  ... // unsafe code
    // !  fSharedAutoLocker.Enter;
    // !  try
    // !    ... // thread-safe code
    // !  finally
    // !    fSharedAutoLocker.Leave;
    // !  end;
    // !end;
    procedure Enter;
    /// leave the mutex
    // - any call to Leave should be preceded with a call to Enter
    procedure Leave;
    /// will enter the mutex until the IUnknown reference is released
    // - using an IUnknown interface to let the compiler auto-generate a
    // try..finally block statement to release the lock for the code block
    // - could be used as such under Delphi:
    // !begin
    // !  ... // unsafe code
    // !  fSharedAutoLocker.ProtectMethod;
    // !  ... // thread-safe code
    // !end; // local hidden IUnknown will release the lock for the method
    // - warning: under FPC, you should assign its result to a local variable -
    // see bug http://bugs.freepascal.org/view.php?id=26602
    // !var
    // !  LockFPC: IUnknown;
    // !begin
    // !  ... // unsafe code
    // !  LockFPC := fSharedAutoLocker.ProtectMethod;
    // !  ... // thread-safe code
    // !end; // LockFPC will release the lock for the method
    // or
    // !begin
    // !  ... // unsafe code
    // !  with fSharedAutoLocker.ProtectMethod do
    // !  begin
    // !    ... // thread-safe code
    // !  end; // local hidden IUnknown will release the lock for the method
    // !end;
    function ProtectMethod: IUnknown;
    /// gives an access to the internal low-level TSynLocker instance used
    function Safe: PSynLocker;
  end;

  /// reference-counted block code critical section
  // - you can use one instance of this to protect multi-threaded execution
  // - the main class may initialize a IAutoLocker property in Create, then call
  // IAutoLocker.ProtectMethod in any method to make its execution thread safe
  // - this class inherits from TInterfacedPersistent so you could define
  // one published property of a mormot.core.interface.pas TInjectableObject as
  // IAutoLocker so that this class may be automatically injected
  // - consider inherit from high-level TSynLocked or call low-level
  // fSafe := NewSynLocker / fSafe^.DoneAndFreemem instead
  // - use with caution, only on well defined local scope, via a "with" clause
  // or a local variable, especially on FPC or Delphi 10.4+
  TAutoLocker = class(TInterfacedPersistent, IAutoLocker)
  protected
    fSafe: TSynLocker;
  public
    /// initialize the mutex
    constructor Create; override;
    /// finalize the mutex
    destructor Destroy; override;
    /// will enter the mutex until the IUnknown reference is released
    // - as expected by IAutoLocker interface
    // - could be used as such under Delphi:
    // !begin
    // !  ... // unsafe code
    // !  fSharedAutoLocker.ProtectMethod;
    // !  ... // thread-safe code
    // !end; // local hidden IUnknown will release the lock for the method
    // - warning: under FPC, you should assign its result to a local variable -
    // see bug http://bugs.freepascal.org/view.php?id=26602
    // !var
    // !  LockFPC: IUnknown;
    // !begin
    // !  ... // unsafe code
    // !  LockFPC := fSharedAutoLocker.ProtectMethod;
    // !  ... // thread-safe code
    // !end; // LockFPC will release the lock for the method
    // or
    // !begin
    // !  ... // unsafe code
    // !  with fSharedAutoLocker.ProtectMethod do
    // !  begin
    // !    ... // thread-safe code
    // !  end; // local hidden IUnknown will release the lock for the method
    // !end;
    function ProtectMethod: IUnknown;
    /// enter the mutex
    // - as expected by IAutoLocker interface
    // - any call to Enter should be ended with a call to Leave, and
    // protected by a try..finally block, as such:
    // !begin
    // !  ... // unsafe code
    // !  fSharedAutoLocker.Enter;
    // !  try
    // !    ... // thread-safe code
    // !  finally
    // !    fSharedAutoLocker.Leave;
    // !  end;
    // !end;
    procedure Enter;
      {$ifdef HASINLINE}inline;{$endif}
    /// leave the mutex
    // - as expected by IAutoLocker interface
    procedure Leave;
      {$ifdef HASINLINE}inline;{$endif}
    /// access to the locking methods of this instance
    // - as expected by IAutoLocker interface
    function Safe: PSynLocker;
    /// direct access to the locking methods of this instance
    // - sligtly faster than IAutoLocker.Safe function if you have a TAutoLocker
    property Locker: TSynLocker
      read fSafe;
  end;


{ ************ Thread-Safe TSynQueue and TPendingTaskList }

type
  /// thread-safe FIFO (First-In-First-Out) in-order queue of records
  // - uses internally a TDynArray storage, with a sliding algorithm, more
  // efficient than the FPC or Delphi TQueue, or a naive TDynArray.Add/Delete
  // - supports TObjectStore binary persistence, if needed
  // - this structure is also thread-safe by design
  TSynQueue = class(TObjectStore)
  protected
    fValueVar: PAnsiChar;
    fCount, fFirst, fLast: integer;
    fWaitPopFlags: set of (wpfDestroying);
    fWaitPopCounter: integer;
    fWaitPopSequence: cardinal; // <> 0 for OsWaitOnValue/OsWakeOnValue futex
    fValues: TDynArray;
    function ReadOnlyLockedCount: integer;
      {$ifdef HASINLINE} inline; {$endif}
    function LockedNextPtr: pointer;
      {$ifdef HASINLINE} inline; {$endif}
    procedure InternalGrow;
    procedure InternalPop(aValue: pointer);
    function InternalDestroying(incPopCounter: integer): boolean;
    /// low-level TObjectStore methods implementing the persistence
    procedure LoadFromReader; override;
    procedure SaveToWriter(aWriter: TBufferWriter); override;
  public
    /// initialize the queue storage
    // - aTypeInfo should be a dynamic array TypeInfo() RTTI pointer, which
    // would store the values within this TSynQueue instance
    // - a name can optionally be assigned to this instance
    // - you can customize the PopEquals/PeekCompare/Contains/WaitPop comparer
    constructor Create(aArrayTypeInfo: PRttiInfo; const aName: RawUtf8 = '';
      aKind: TRttiParserType = ptNone; aCaseInsensitive: boolean = false); reintroduce; virtual;
    {$ifdef HASGENERICS}
    /// initialize a queue storage, specifying event as generic type
    // - just a convenient wrapper around TSynQueue.Create()
    class function New<TEvent>(const aName: RawUtf8 = '';
      aKind: TRttiParserType = ptNone; aCaseInsensitive: boolean = false): TSynQueue;
        static; {$ifdef FPC} inline; {$endif}
    {$endif HASGENERICS}
    /// finalize the storage
    // - would release all internal stored values, and call WaitPopFinalize
    destructor Destroy; override;
    /// store one item into the queue
    // - this method is thread-safe, since it will write-lock the instance
    procedure Push(const aValue);
    /// extract one item from the queue, as FIFO (First-In-First-Out)
    // - returns true if aValue has been filled with a pending item, which
    // is removed from the queue (use Peek if you don't want to remove it)
    // - returns false if the queue is empty
    // - this method is thread-safe, since it will write-lock the instance
    function Pop(out aValue): boolean;
    /// extract one matching item from the queue, as FIFO (First-In-First-Out)
    // - the current pending item is compared with aAnother value using
    // the main Values.Compare() or a custom comparer function
    // - this method is thread-safe, since it will read/write-lock the instance
    function PopEquals(aAnother: pointer; out aValue;
      aCompare: TDynArraySortCompare = nil): boolean;
    /// search one pending item from the queue, without extracting it
    // - the queue is O(n) browsed in FIFO order for aAnother value (with aCompare)
    // - this method is thread-safe, since it will read-lock the instance
    function Contains(aAnother: pointer; aCompare: TDynArraySortCompare = nil): boolean;
    /// lookup one item from the queue, as FIFO (First-In-First-Out)
    // - returns true if aValue has been filled with a pending item, without
    // removing it from the queue (as Pop method does)
    // - returns false if the queue is empty
    // - this method is thread-safe, since it will read-lock the instance
    function Peek(out aValue): boolean;
    /// compare the Peek() value with no transient copy
    // - this method is thread-safe, since it will read-lock the instance
    function PeekCompare(aAnother: pointer; aCompare: TDynArraySortCompare = nil): integer;
    /// wait and extract one item from the queue, as FIFO (First-In-First-Out)
    // - an idle callback must return before Destroy can finish, so it must
    // not destroy this queue or wait for its destruction
    // - returns true if aValue has been filled with a pending item within the
    // specified aTimeoutMS time
    // - returns false if nothing was pushed into the queue in time, or if
    // WaitPopFinalize has been called (e.g. from Destroy)
    // - use light and efficient OsWaitOnValue() futex on Win8+ and Linux
    // - you can optionally compare the pending item before returning it (could
    // be used e.g. when several threads are putting items into the queue, but
    // be aware this use a spinning less optimized loop)
    // - aWhenIdle could be assigned e.g. to VCL/LCL Application.ProcessMessages
    // - this method is thread-safe, but will lock the instance only when needed
    function WaitPop(aTimeoutMS: integer; const aWhenIdle: TThreadMethod;
      out aValue; aCompared: pointer = nil; aCompare: TDynArraySortCompare = nil): boolean;
    /// waiting lookup of one item from the queue, as FIFO (First-In-First-Out)
    // - returns a pointer to a pending item within aTimeoutMS time
    // - Safe.ReadWriteLock is kept, so caller could check its content, then
    // call Pop() if it is the expected one, and eventually Safe.ReadWriteUnlock
    // - returns nil if nothing was pushed into the queue in time
    // - this method is thread-safe, but will lock the instance only when needed
    function WaitPeekLocked(aTimeoutMS: integer;
      const aWhenIdle: TThreadMethod): pointer;
    /// ensure any pending or future WaitPop() returns immediately as false
    // - can return on timeout with waiters still registered
    // - lock acquisition can extend this wait beyond aTimeoutMS
    // - Destroy calls this method, then waits for all registered waiters to leave
    // - once called, the whole TSynQueue instance is not usable any more,
    // until you call WaitPopReset() to reactivate the queue
    // - could be also called e.g. from an UI OnClose event to avoid any lock
    // - this method is thread-safe, but will lock the instance only when needed
    procedure WaitPopFinalize(aTimeoutMS: integer = 100);
    /// allow WaitPop() calls again after a previous WaitPopFinalize()
    // - returns true if the queue is ready to accept new WaitPop() calls
    // - returns false if some previous WaitPop() calls are still terminating
    // - should only be called after WaitPopFinalize() has returned
    // - does not alter any pending queue items
    function WaitPopReset: boolean;
    /// delete all items currently stored in this queue, and void its capacity
    // - this method is thread-safe, since it will lock the instance
    procedure Clear;
    /// initialize a dynamic array with the stored queue items
    // - aDynArrayValues should be a variable defined as aTypeInfo from Create
    // - you can retrieve an optional TDynArray wrapper, e.g. for binary or JSON
    // persistence
    // - this method is thread-safe, and will make a copy of the queue data
    procedure Save(out aDynArrayValues; aDynArray: PDynArray = nil); overload;
    /// returns how many items are currently stored in this queue
    // - this method is not thread-safe, so the returned value should be
    // either indicative, or you should use explicit Safe lock/unlock
    // - if you want to check that the queue is not void, just call Pending
    function Count: integer;
    /// returns how much slots is currently reserved in memory
    // - the queue has an optimized auto-sizing algorithm, you can use this
    // method to return its current capacity
    // - this method is not thread-safe, so returned value is indicative only
    function Capacity: integer;
    /// returns true if there are some items currently pending in the queue
    // - faster than checking Count=0, and much faster than Pop or Peek
    // - this method is not thread-safe, so returned value is indicative only
    function Pending: boolean;
      {$ifdef HASINLINE}inline;{$endif}
    /// returns how much WaitPop() threads are currently waiting
    function Waiters: integer;
    /// raw access to the associated dynamic array storage
    // - do not use to access the values, but e.g. for ItemSize/ItemClear(),
    // or change default PopEquals() comparer via Values.SetParserType()
    property Values: TDynArray
      read fValues;
  end;


type
  /// internal item definition, used by TPendingTaskList storage
  TPendingTaskListItem = record
    /// the task should be executed when TPendingTaskList.GetTimestamp reaches
    // this value
    Timestamp: Int64;
    /// the associated task, stored by representation as raw binary
    Task: RawByteString;
  end;

  /// internal list definition, used by TPendingTaskList storage
  TPendingTaskListItemDynArray = array of TPendingTaskListItem;

  /// thread-safe list of tasks, stored as RawByteString, with a timestamp
  // - you can add tasks to the internal list, to be executed after a given
  // delay, using a post/peek like algorithm
  // - execution delays are not expected to be accurate, but are best guess,
  // according to each NextPendingTask call, and GetTimestamp resolution
  TPendingTaskList = class
  protected
    fTask: TPendingTaskListItemDynArray;
    fTasks: TDynArrayLocked;
    function GetCount: integer;
    function GetTimestamp: Int64; virtual; // returns GetTickCount64 by default
  public
    /// initialize the list memory and resources
    constructor Create; reintroduce;
    /// append a task, specifying a delay in milliseconds from current time
    procedure AddTask(aMilliSecondsDelayFromNow: integer;
      const aTask: RawByteString); virtual;
    /// append several tasks, specifying a delay in milliseconds between tasks
    // - first supplied delay would be computed from the current time, then
    // it would specify how much time to wait between the next supplied task -
    // that is, aMilliSecondsDelays is not an absolute delay
    procedure AddTasks(const aMilliSecondsDelays: array of integer;
      const aTasks: array of RawByteString);
    /// retrieve the next pending task
    // - returns '' if there is no scheduled task available at the current time
    // - returns the next stack as defined corresponding to its specified delay
    function NextPendingTask: RawByteString; virtual;
    /// flush all pending tasks
    procedure Clear; virtual;
    /// access to the internal TPendingTaskListItem.Timestamp stored value
    // - corresponding to the current time
    // - default implementation is to return GetTickCount64, with a 16 ms
    // typical resolution under Windows
    property Timestamp: Int64
      read GetTimestamp;
    /// how many pending tasks are currently defined
    property Count: integer
      read GetCount;
    /// direct low-level access to the internal task list
    // - warning: this dynamic array length is the list capacity: use Count
    // property to retrieve the exact number of stored items
    // - use Safe.Lock/TryLock with a try ... finally Safe.Unlock block for
    // thread-safe access to this array
    // - items are stored in increasing Timestamp, i.e. the first item is
    // the next one which would be returned by the NextPendingTask method
    property Task: TPendingTaskListItemDynArray
      read fTask;
  end;


{ ************ Thread-Safe ILockedDocVariant Storage }

type
  /// ref-counted interface for thread-safe access to a TDocVariant document
  // - is implemented e.g. by TLockedDocVariant, for IoC/DI resolution
  // - fast and safe storage of any JSON-like object, as property/value pairs,
  // or a JSON-like array - with thread-safe concurrent read access
  ILockedDocVariant = interface
    ['{CADC2C20-3F5D-4539-9D23-275E833A86F3}']
    function GetValue(const Name: RawUtf8): Variant;
    procedure SetValue(const Name: RawUtf8; const Value: Variant);
    /// check and return a given property by name
    // - returns true and fill Value with the value associated with the supplied
    // Name, using an internal R/W lock for thread-safety
    // - returns false if the Name was not found, releasing the internal lock:
    // use ExistsOrLock() if you want to add the missing value
    function Exists(const Name: RawUtf8; out Value: Variant): boolean;
    /// check and return a given property by name
    // - returns true and fill Value with the value associated with the supplied
    // Name, using an internal R/W lock for thread-safety
    // - returns false and set the internal lock if Name does not exist:
    // caller should then release the lock via ReplaceAndUnlock() or UnLock
    function ExistsOrLock(const Name: RawUtf8; out Value: Variant): boolean;
    /// set a value by property name, and set a local copy
    // - could be used as such, for implementing a thread-safe cache:
    // ! if not cache.ExistsOrLock('prop',local) then
    // !   cache.ReplaceAndUnlock('prop',newValue,local);
    // - call of this method should have been precedeed by ExistsOrLock()
    // returning false, i.e. be executed on a locked instance
    procedure ReplaceAndUnlock(const Name: RawUtf8; const Value: Variant;
      out LocalValue: Variant);
    /// add an existing property value to the given TDocVariant document object
    // - returns true and add the Name/Value pair to Obj if Name is existing,
    // using an internal R/W lock for thread-safety
    // - returns false if Name is not existing in the stored document, and
    // lock the internal storage: caller should eventually release the lock
    // via AddNewPropAndUnlock() or UnLock
    // - could be used as such, for implementing a thread-safe cache:
    // ! if not cache.AddExistingPropOrLock('Articles',Scope) then
    // !   cache.AddNewPropAndUnlock('Articles',GetArticlesFromDB,Scope);
    // here GetArticlesFromDB would occur inside the main lock
    function AddExistingPropOrLock(const Name: RawUtf8;
      var Obj: variant): boolean;
    /// add a property value to the given TDocVariant document object and
    // to the internal stored document, then release a previous lock
    // - call of this method should have been precedeed by AddExistingPropOrLock()
    // returning false, i.e. be executed on a locked instance
    procedure AddNewPropAndUnlock(const Name: RawUtf8; const Value: variant;
      var Obj: variant);
    /// release the R/W lock after ExistsOrLock() or AddExistingPropOrLock()
    // - if you don't have any data to add with ReplaceAndUnlock() or
    // AddNewPropAndUnlock()
    procedure UnLock;
    /// add an existing property value to the given TDocVariant document object
    // - returns true and add the Name/Value pair to Obj if Name is existing
    // - returns false if Name is not existing in the stored document
    // - this method would use a R/W lock during the Name lookup, but would always
    // release the lock, even if returning false (see AddExistingPropOrLock)
    function AddExistingProp(const Name: RawUtf8; var Obj: variant): boolean;
    /// add a property value to the given TDocVariant document object
    // - this method would not expect the resource to be locked when called,
    // as with AddNewPropAndUnlock
    // - will use the internal R/W lock for thread-safety
    // - if the Name is already existing, would update/change the existing value
    // - could be used as such, for implementing a thread-safe cache:
    // ! if not cache.AddExistingProp('Articles',Scope) then
    // !   cache.AddNewProp('Articles',GetArticlesFromDB,Scope);
    // here GetArticlesFromDB would occur outside the main lock
    procedure AddNewProp(const Name: RawUtf8; const Value: variant;
      var Obj: variant);
    /// append a value to the internal TDocVariant document array
    // - you should not use this method in conjunction with other object-based
    // alternatives, like Exists/AddExistingPropOrLock or AddExistingProp
    procedure AddItem(const Value: variant);
    /// makes a thread-safe copy of the internal TDocVariant document object or array
    function Copy: variant;
    /// delete all stored properties
    procedure Clear;
    /// save the stored values as UTF-8 encoded JSON Object
    function ToJson(Format: TTextWriterJsonFormat = jsonCompact): RawUtf8;
    /// low-level access to the internal TDocVariant instance and all its features
    // - warning: the returned result is not thread-safe so you should use Safe^
    function Data: PDocVariantData;
    /// low-level access to the associated thread-safe R/W lock
    function Safe: PRWLock;
    /// the document fields would be safely accessed via this property
    // - this is the main entry point of this storage
    // - will raise an EDocVariant exception if Name does not exist at reading
    // - implementation class would make a thread-safe copy of the variant value
    property Value[const Name: RawUtf8]: Variant
      read GetValue write SetValue; default;
  end;

  /// allows thread-safe access to a TDocVariant document
  // - this class inherits from TInterfacedPersistent so you
  // could define one published property of a mormot.core.interfaces.pas
  // TInjectableObject as ILockedDocVariant so that this class may be
  // automatically injected
  // - thread-safety is using a TRWLock for safe and fast concurrent reading
  TLockedDocVariant = class(TInterfacedPersistent, ILockedDocVariant)
  protected
    fSafe: TRWLock;
    fValue: TDocVariantData;
    function GetValue(const Name: RawUtf8): Variant;
    procedure SetValue(const Name: RawUtf8; const Value: Variant);
  public
    /// initialize the thread-safe document with a fast TDocVariant
    // - i.e. call Create(true) aka Create(JSON_FAST)
    // - will be the TInterfacedPersistent default constructor,
    // called e.g. during IoC/DI resolution
    constructor Create; overload; override;
    /// initialize the thread-safe document storage from a given template
    constructor Create(options: TDocVariantModel); reintroduce; overload;
    /// initialize the thread-safe document storage with the corresponding options
    constructor Create(options: TDocVariantOptions); reintroduce; overload;
    /// check and return a given property by name
    function Exists(const Name: RawUtf8;
      out Value: Variant): boolean;
    /// check and return a given property by name before ReplaceAndUnlock
    function ExistsOrLock(const Name: RawUtf8;
      out Value: Variant): boolean;
    /// set a value by property name, and set a local copy after ExistsOrLock
    procedure ReplaceAndUnlock(const Name: RawUtf8; const Value: Variant;
      out LocalValue: Variant);
    /// add an existing property value to the given TDocVariant document object
    // or prepare for AddNewPropAndUnlock
    function AddExistingPropOrLock(const Name: RawUtf8;
      var Obj: variant): boolean;
    /// add a property value to the given TDocVariant document object and
    // to the internal stored document after AddExistingPropOrLock
    procedure AddNewPropAndUnlock(const Name: RawUtf8; const Value: variant;
      var Obj: variant);
    /// release the R/W lock after ExistsOrLock() or AddExistingPropOrLock()
    procedure UnLock;
    /// add an existing property value to the given TDocVariant document object
    // without maintaining the lock if not existing
    function AddExistingProp(const Name: RawUtf8;
      var Obj: variant): boolean;
    /// add a property value to the given TDocVariant document object
    procedure AddNewProp(const Name: RawUtf8; const Value: variant;
      var Obj: variant);
    /// append a value to the internal TDocVariant document array
    procedure AddItem(const Value: variant);
    /// makes a thread-safe copy of the internal TDocVariant document object or array
    function Copy: variant;
    /// delete all stored properties
    procedure Clear;
    /// save the stored value as UTF-8 encoded JSON Object
    // - implemented as just a wrapper around VariantSaveJson()
    function ToJson(Format: TTextWriterJsonFormat = jsonCompact): RawUtf8;
    /// low-level access to the internal TDocVariant instance and all its features
    function Data: PDocVariantData;
    /// low-level access to the associated thread-safe Read/Write lock
    function Safe: PRWLock;
    /// the document fields would be safely accessed via this property
    // - will raise an EDocVariant exception if Name does not exist
    // - result variant is returned as a copy, not as varByRef, since a copy
    // will definitively be more thread safe
    property Value[const Name: RawUtf8]: variant
      read GetValue write SetValue; default;
  end;



{ ************ Background Thread Processing }

type
  {$M+} // published properties RTTI (TThread parent class did not enable it)

  /// abstract parent of all TThread inherited classes
  // - to leverage cross-compiler and cross-version RTL differences
  // - have Start and TerminateSet methods, and Terminated/Finished properties
  TThreadAbstract = class(TThread)
  protected
    {$ifndef HASTTHREADFINISHED}
    fFinished: boolean; // Delphi 7/2007 missing flag set by DoTerminate
    {$endif HASTTHREADFINISHED}
    // this virtual method is called in the main ThreadProc() after Terminate
    // but just before Finished is set - descendants should execute
    // "inherited DoTerminate" last, preferably from a "finally" block
    // - this override will eventually call TSynLog.NotifyThreadEnded
    procedure DoTerminate; override;
  public
    {$ifdef FPCPOSIX}
    /// finalize and wait for the thread ending with no 100ms FPC RTL delay
    destructor Destroy; override;
    {$endif FPCPOSIX}
    {$ifndef HASTTHREADSTART}
    /// method to be called to start the thread
    // - Resume is deprecated in the newest RTL, since some OS - e.g. Linux -
    // do not implement this pause/resume feature; we define here this method
    // for older versions of Delphi
    procedure Start;
    {$endif HASTTHREADSTART}
    {$ifndef HASTTHREADTERMINATESET}
    /// properly terminate the thread
    // - called by reintroduced Terminate
    procedure TerminatedSet; virtual;
    /// reintroduced to call TeminatedSet
    procedure Terminate; reintroduce;
    {$endif HASTTHREADTERMINATESET}
    {$ifdef HASINLINE}
    /// method which redirects to mormot.core.os instead of sysutils on FPC
    class function GetTickCount64: Int64; reintroduce; static; inline;
    {$endif HASINLINE}
    /// callback to notify the current logger that its thread is finished
    // - method follows TOnNotifyThread signature, which can be assigned to
    // TSynBackgroundThreadAbstract.OnAfterExecute
    // - just a wrapper around TSynLog.NotifyThreadEnded
    class procedure OnThreadEnded(Sender: TThreadAbstract);
    /// defined as public since may be used to terminate the processing methods
    property Terminated;
    {$ifndef HASTTHREADFINISHED}
    /// set after DoTerminate to notify the owner it can Free this instance
    // - defined as public on FPC and since Delphi 2009
    property Finished: boolean
      read fFinished;
    {$endif HASTTHREADFINISHED}
  end;
  {$M-}

  TSynBackgroundThreadAbstract = class;
  TSynBackgroundThreadEvent = class;

  /// idle method called by TSynBackgroundThreadAbstract in the caller thread
  // during remote blocking process in a background thread
  // - typical use is to run Application.ProcessMessages, e.g. for
  // TRestClientUri.Uri() to provide a responsive UI even in case of slow
  // blocking remote access
  // - provide the time elapsed (in milliseconds) from the request start (can be
  // used e.g. to popup a temporary message to wait)
  // - is call once with ElapsedMS=0 at request start
  // - is call once with ElapsedMS=-1 at request ending
  // - see TLoginForm.OnIdleProcess and OnIdleProcessForm in mORMotUILogin.pas
  TOnIdleSynBackgroundThread = procedure(Sender: TSynBackgroundThreadAbstract;
    ElapsedMS: integer) of object;

  /// event prototype used e.g. by TSynBackgroundThreadAbstract and TSynThread callbacks
  TOnNotifyThread = procedure(Sender: TThreadAbstract) of object;

  /// state machine status of the TSynBackgroundThreadAbstract process
  TSynBackgroundThreadProcessStep = (
    flagIdle,
    flagStarted,
    flagFinished,
    flagDestroying);

  /// abstract TThread with its own execution content
  // - you should not use this class directly, but use either
  // TSynBackgroundThreadMethodAbstract / TSynBackgroundThreadEvent /
  // TSynBackgroundThreadMethod and provide a much more convenient callback
  TSynBackgroundThreadAbstract = class(TThreadAbstract)
  protected
    fProcessEvent: TSynEvent;
    fOnBeforeExecute: TOnNotifyThread;
    fOnAfterExecute: TOnNotifyThread;
    fThreadName: RawUtf8;
    fExecute: (exCreated, exRun, exFinished);
    fPendingProcessFlag: TSynBackgroundThreadProcessStep;
    fExecuteLoopPause, fProcessing: boolean;
    procedure SetExecuteLoopPause(dopause: boolean);
    /// where the main process takes place
    procedure Execute; override;
    procedure ExecuteLoop; virtual; abstract;
  public
    /// initialize the thread
    // - you could define some callbacks to nest the thread execution, e.g.
    // assigned to TRestServer.BeginCurrentThread/EndCurrentThread, or
    // at least set OnAfterExecute to TSynLogFamily.OnThreadEnded
    constructor Create(const aThreadName: RawUtf8;
      const OnBeforeExecute: TOnNotifyThread = nil;
      const OnAfterExecute: TOnNotifyThread = nil;
      CreateSuspended: boolean = false); reintroduce;
    /// properly terminate the thread by triggering the internal ProcessEvent
    // - called by reintroduced Terminate
    procedure TerminatedSet; override;
    /// finalize and wait for the thread ending
    destructor Destroy; override;
    /// wait for Execute/ExecuteLoop to be ended (i.e. fExecute<>exRun)
    // - call Sleep() in a loop until the timeout is reached
    // - used e.g. in Destroy to avoid any GPF and ensure clean finalization
    procedure WaitForNotExecuting(maxMS: integer = 500);
    /// safe version of Sleep() which won't break the thread process
    // - returns true if the thread was Terminated
    // - returns false if successfully waited up to MS milliseconds
    function SleepOrTerminated(MS: cardinal): boolean;
    /// temporary stop the execution of ExecuteLoop, until set back to false
    // - may be used e.g. by TSynBackgroundTimer to delay the process of
    // background tasks
    property Pause: boolean
      read fExecuteLoopPause write SetExecuteLoopPause;
    /// access to the low-level associated event used to notify task execution
    // to the background thread
    // - you may call ProcessEvent.SetEvent to trigger the internal process loop
    property ProcessEvent: TSynEvent
      read fProcessEvent;
  end;

  /// state machine statuses of the TSynBackgroundThreadAbstract process
  TSynBackgroundThreadProcessSteps = set of TSynBackgroundThreadProcessStep;

  /// abstract TThread able to run a method in its own execution content
  // - typical use is a background thread for processing data or remote access,
  // while the UI will be still responsive by running OnIdle event in loop: see
  // e.g. how TRestClientUri.OnIdle handle this in mormot.rest.client.pas unit
  // - you should not use this class directly, but inherit from it and override
  // the Process method, or use either TSynBackgroundThreadEvent /
  // TSynBackgroundThreadMethod and provide a much more convenient callback
  TSynBackgroundThreadMethodAbstract = class(TSynBackgroundThreadAbstract)
  protected
    fPendingProcessLock: TLightLock; // protects request state and caller lifetime
    fRunAndWaitCount: integer; // registered callers, including queued calls
    fStopping: boolean; // reject new requests without changing the active state
    fCallerThreadID: TThreadID;
    fCallerEvent: TSynEvent;
    fParam: pointer;
    fBackgroundException: Exception;
    fOnIdle: TOnIdleSynBackgroundThread;
    fOnBeforeProcess: TOnNotifyThread;
    fOnAfterProcess: TOnNotifyThread;
    procedure ExecuteLoop; override;
    function OnIdleProcessNotify(var start: Int64): Int64; // return elapsed ms
    function GetOnIdleBackgroundThreadActive: boolean;
    function GetPendingProcess: TSynBackgroundThreadProcessStep;
    procedure SetPendingProcess(State: TSynBackgroundThreadProcessStep);
    // returns  flagIdle if acquired, flagDestroying if terminated
    function AcquireThread: TSynBackgroundThreadProcessStep;
    // wait and propage any thread-local exception
    procedure WaitForFinished(start: Int64; const onmainthreadidle: TNotifyEvent);
    /// called by Execute method when fProcessParams<>nil and fEvent is notified
    procedure Process; virtual; abstract;
  public
    /// initialize the thread
    // - if aOnIdle is not set (i.e. equals nil), it will simply wait for
    // the background process to finish until RunAndWait() will return
    // - you could define some callbacks to nest the thread execution, e.g.
    // assigned to TRestServer.BeginCurrentThread/EndCurrentThread
    constructor Create(const aOnIdle: TOnIdleSynBackgroundThread;
      const aThreadName: RawUtf8; const OnBeforeExecute: TOnNotifyThread = nil;
      const OnAfterExecute: TOnNotifyThread = nil); reintroduce;
    /// stop accepting requests and wait for registered callers and the thread
    // - an acquired request completes; callers waiting to acquire return false
    // - the owner must prevent new calls before destruction starts
    // - must not be called from the worker or a RunAndWait callback
    destructor Destroy; override;
    /// launch Process abstract method asynchronously in the background thread
    // - wait until process is finished, calling OnIdle() callback in
    // the meanwhile
    // - any exception raised in background thread will be translated in the
    // caller thread
    // - returns false if self is not set, or if called from the same thread
    // as it is currently processing (to avoid race condition from OnIdle()
    // callback)
    // - also returns false if the request is rejected during destruction
    // - returns true when the background process is finished
    // - OpaqueParam will be used to specify a thread-safe content for the
    // background process
    // - this method is thread-safe, that is it will wait for any started process
    // already launch by another thread: you may call this method from any
    // thread, even if its main purpose is to be called from the main UI thread
    function RunAndWait(OpaqueParam: pointer): boolean;
    /// set a callback event to be executed in loop during remote blocking
    // process, e.g. to refresh the UI during a somewhat long request
    // - you can assign a callback to this property, calling for instance
    // Application.ProcessMessages, to execute the remote request in a
    // background thread, but let the UI still be reactive: the
    // TLoginForm.OnIdleProcess and OnIdleProcessForm methods of
    // mORMotUILogin.pas will match this property expectations
    // - if OnIdle is not set (i.e. equals nil), it will simply wait for
    // the background process to finish until RunAndWait() will return
    property OnIdle: TOnIdleSynBackgroundThread
      read fOnIdle write fOnIdle;
    /// true if the background thread is active, and OnIdle event is called
    // during process
    // - to be used e.g. to ensure no re-entrance from User Interface messages
    property OnIdleBackgroundThreadActive: boolean
      read GetOnIdleBackgroundThreadActive;
    /// optional callback event triggered in Execute before each Process
    property OnBeforeProcess: TOnNotifyThread
      read fOnBeforeProcess write fOnBeforeProcess;
    /// optional callback event triggered in Execute after each Process
    property OnAfterProcess: TOnNotifyThread
      read fOnAfterProcess write fOnAfterProcess;
  end;

  /// background process method called by TSynBackgroundThreadEvent
  // - will supply the OpaqueParam parameter as provided to RunAndWait()
  // method when the Process virtual method will be executed
  TOnProcessSynBackgroundThread = procedure(Sender: TSynBackgroundThreadEvent;
    ProcessOpaqueParam: pointer) of object;

  /// allow background thread process of a method callback
  TSynBackgroundThreadEvent = class(TSynBackgroundThreadMethodAbstract)
  protected
    fOnProcess: TOnProcessSynBackgroundThread;
    /// just call the OnProcess handler
    procedure Process; override;
  public
    /// initialize the thread
    // - if aOnIdle is not set (i.e. equals nil), it will simply wait for
    // the background process to finish until RunAndWait() will return
    constructor Create(const aOnProcess: TOnProcessSynBackgroundThread;
      const aOnIdle: TOnIdleSynBackgroundThread;
      const aThreadName: RawUtf8); reintroduce;
    /// provide a method handler to be execute in the background thread
    // - triggered by RunAndWait() method - which will wait until finished
    // - the OpaqueParam as specified to RunAndWait() will be supplied here
    property OnProcess: TOnProcessSynBackgroundThread
      read fOnProcess write fOnProcess;
  end;

  /// allow background thread process of a variable TThreadMethod callback
  TSynBackgroundThreadMethod = class(TSynBackgroundThreadMethodAbstract)
  protected
    /// just call the TThreadMethod, as supplied to RunAndWait()
    procedure Process; override;
  public
    /// run once the supplied TThreadMethod callback
    // - use this method, and not the inherited RunAndWait()
    procedure RunAndWait(Method: TThreadMethod); reintroduce;
  end;

  /// background process procedure called by TSynBackgroundThreadProcedure
  // - will supply the OpaqueParam parameter as provided to RunAndWait()
  // method when the Process virtual method will be executed
  TOnProcessSynBackgroundThreadProc = procedure(ProcessOpaqueParam: pointer);

  /// allow background thread process of a procedure callback
  TSynBackgroundThreadProcedure = class(TSynBackgroundThreadMethodAbstract)
  protected
    fOnProcess: TOnProcessSynBackgroundThreadProc;
    /// just call the OnProcess handler
    procedure Process; override;
  public
    /// initialize the thread
    // - if aOnIdle is not set (i.e. equals nil), it will simply wait for
    // the background process to finish until RunAndWait() will return
    constructor Create(aOnProcess: TOnProcessSynBackgroundThreadProc;
      const aOnIdle: TOnIdleSynBackgroundThread;
      const aThreadName: RawUtf8); reintroduce;
    /// provide a procedure handler to be execute in the background thread
    // - triggered by RunAndWait() method - which will wait until finished
    // - the OpaqueParam as specified to RunAndWait() will be supplied here
    property OnProcess: TOnProcessSynBackgroundThreadProc
      read fOnProcess write fOnProcess;
  end;


type
  TSynBackgroundThreadProcess = class;

  /// event callback executed periodically by TSynBackgroundThreadProcess
  TOnSynBackgroundThreadProcess = procedure(Sender: TSynBackgroundThreadProcess) of object;

  /// TThread able to run a method at a given periodic pace
  TSynBackgroundThreadProcess = class(TSynBackgroundThreadAbstract)
  protected
    fOnProcess: TOnSynBackgroundThreadProcess;
    fOnException: TNotifyEvent;
    fOnProcessMS: cardinal;
    fProcessingCounter: integer;
    fStats: TSynMonitorAbstract;
    procedure ExecuteLoop; override;
  public
    /// initialize the thread for a periodic task processing
    // - aOnProcess would be called when ProcessEvent.SetEvent is called or
    // aOnProcessMS milliseconds period was elapsed since last process
    // - if aOnProcessMS is 0, will wait until ProcessEvent.SetEvent is called
    // - you could define some callbacks to nest the thread execution, e.g.
    // assigned to TRestServer.BeginCurrentThread/EndCurrentThread
    constructor Create(const aThreadName: RawUtf8;
      const aOnProcess: TOnSynBackgroundThreadProcess;
      aOnProcessMS: cardinal; const aOnBeforeExecute: TOnNotifyThread = nil;
      const aOnAfterExecute: TOnNotifyThread = nil;
      aStats: TSynMonitorClass = nil;
      CreateSuspended: boolean = false); reintroduce; virtual;
    /// finalize and wait for the thread ending
    destructor Destroy; override;
    /// access to the implementation event of the periodic task
    property OnProcess: TOnSynBackgroundThreadProcess
      read fOnProcess;
    /// event callback executed when OnProcess did raise an exception
    // - supplied Sender parameter is the raised Exception instance
    property OnException: TNotifyEvent
      read fOnException write fOnException;
  published
    /// access to the delay, in milliseconds, of the periodic task processing
    property OnProcessMS: cardinal
      read fOnProcessMS write fOnProcessMS;
    /// processing statistics
    // - may be nil if aStats was nil in the class constructor
    property Stats: TSynMonitorAbstract
      read fStats;
  end;

  TSynBackgroundQueue = class;
  TSynBackgroundQueues = array of TSynBackgroundQueue;

  /// event callback executed periodically by TSynBackgroundQueue
  // - Event is a pointer to an aArrayTypeInfo item supplied to EnQueue()
  // - should return true to continue de-queing events, or false to wait for
  // the next Sender.ExecuteLoop iteration, following Sender.OnProcessMS pace
  TOnSynBackgroundQueueProcess = function(Sender: TSynBackgroundQueue;
    Event: pointer): boolean of object;

  /// event callback executed by TSynBackgroundQueue at most every second
  TOnSynBackgroundQueueIdle = procedure(Sender: TSynBackgroundQueue;
    Tix32: cardinal) of object;

  /// TThread able to run events from a RTTI queue at a given periodic pace
  TSynBackgroundQueue = class(TSynBackgroundThreadAbstract)
  protected
    fQueue: TSynQueue;
    fOnProcess: TOnSynBackgroundQueueProcess;
    fOnProcessMS, fLastIdleTix32: cardinal;
    fOnIdle: TOnSynBackgroundQueueIdle;
    fExecuteLoopValue: TBytes; // ExecuteLoop temp variable for fQueue.Pop()
    fOwner: TSynBackgroundQueue;
    fSubThreads: TSynBackgroundQueues;
    procedure ExecuteLoop; override;
    procedure SetOnProcess(const Event: TOnSynBackgroundQueueProcess);
    procedure SetOnProcessMS(ms: cardinal);
  public
    /// initialize the thread(s) and queue for a periodic task processing
    // - aArrayTypeInfo should be TypeInfo() of a dynamic array of event items
    // - you can specify aThreadCount > 1 to consume the queue in several threads
    constructor Create(const aThreadName: RawUtf8; aArrayTypeInfo: PRttiInfo;
      aOnProcessMS: cardinal; const aOnProcess: TOnSynBackgroundQueueProcess = nil;
      aThreadCount: integer = 1; aOwner: TSynBackgroundQueue = nil); reintroduce;
    /// finalize and wait for the thread ending
    destructor Destroy; override;
    /// properly terminate the thread and its associated sub-threads
    procedure TerminatedSet; override;
    /// add an event message by copying it to the internal processing queue
    // - event parameter should point to one aArrayTypeInfo item
    procedure EnQueue(Event: pointer; ExecuteNow: boolean = false);
    /// adjust OnProcessMS using NextGrow() up to MaxDelay
    // - could be called at runtime to adjust ExecuteLoop pace on errors
    procedure DelayProcess(MaxDelay: cardinal);
    /// access to the associated thread-safe queue
    property RawQueue: TSynQueue
      read fQueue;
    /// access to the associated event handler
    // - if set, will also replicate to all sub-threads sibblings if needed
    property OnProcess: TOnSynBackgroundQueueProcess
      read fOnProcess write SetOnProcess;
    /// event handler which will be called by ExecuteLoop at most every second
    property OnIdle: TOnSynBackgroundQueueIdle
      read fOnIdle write fOnIdle;
    /// access to the delay, in milliseconds, of the periodic task processing
    // - see also DelayProcess() to adjust the pace at runtime
    // - if set, will also replicate to all sub-threads sibblings if needed
    property OnProcessMS: cardinal
      read fOnProcessMS write SetOnProcessMS;
    /// true if there is currenly some event running in OnProcess/ExecuteLoop
    property Processing: boolean
      read fProcessing;
    /// true if there are some events in the internal queue
    // - have e.g. Pending=false but Processing=true if the last event is running
    function Pending: boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// access to the associated raw sub-threads with aThreadCount > 1
    property SubThreads: TSynBackgroundQueues
      read fSubThreads;
  end;

  {$ifdef HASGENERICS}
  /// TThread able to run events from a generics queue at a given periodic pace
  TBackgroundQueue<TEvent> = class(TSynBackgroundQueue)
  public
    type
      /// the callback signature called with each queued event from this thread
      // - the event is supplied as var to match TOnSynBackgroundQueueProcess
      // - should return true to continue de-queing events, or false to wait for
      // the next Sender.ExecuteLoop iteration, following Sender.OnProcessMS pace
      TOnProcess = function(Sender: TBackgroundQueue<TEvent>;
        var Event: TEvent): boolean of object;
    /// initialize the thread(s) and queue for a periodic task TEvent processing
    constructor Create(const aThreadName: RawUtf8; aOnProcessMS: cardinal;
      const aOnProcess: TOnProcess; aThreadCount: integer = 1); reintroduce;
    /// add an event message to the internal processing queue
    // - event parameter should point to one aArrayTypeInfo item
    procedure Add(const Event: TEvent; ExecuteNow: boolean = false);
      {$ifdef FPC} inline; {$endif}
    /// retrieve a thread-safe copy of all pending events
    function Save: TArray<TEvent>;
  end;
  {$endif HASGENERICS}

  TSynBackgroundTimer = class;

  /// event callback executed periodically by TSynBackgroundThreadProcess
  // - Msg is '' if there is no pending message in this task FIFO
  // - Msg is set for each pending message in this task FIFO
  // - on mORMot 1, there was a TWaitEvent parameter which is now removed
  TOnSynBackgroundTimerProcess = procedure(Sender: TSynBackgroundTimer;
    const Msg: RawUtf8) of object;

  /// used by TSynBackgroundTimer internal registration list
  TSynBackgroundTimerTask = record
    Msg: TRawUtf8DynArray;
    MsgCount, MilliSecs: integer; // not PtrInt
    OnProcess: TOnSynBackgroundTimerProcess;
    NextTix: Int64;
  end;
  PSynBackgroundTimerTask = ^TSynBackgroundTimerTask;

  /// stores TSynBackgroundTimer internal registration list
  TSynBackgroundTimerTasks = array of TSynBackgroundTimerTask;

  /// TThread able to run one or several tasks at a periodic pace in a
  // background thread
  // - as used e.g. by TRest.TimerEnable/TimerDisable methods, via the
  // inherited TRestBackgroundTimer
  // - each process can have its own FIFO of text messages
  // - if you expect to update some GUI, you should rather use a TTimer
  // component (with a period of e.g. 200ms), since TSynBackgroundTimer will
  // use its own separated thread
  TSynBackgroundTimer = class(TSynBackgroundThreadProcess)
  protected
    fSafe: TLightLock;   // enough for our tight loops - TOSLightLock not needed
    fTask: TSynBackgroundTimerTasks;
    fTaskCount: integer; // not PtrInt
    fTasks: TDynArray;
    fTodo: TSynBackgroundTimerTasks; // local storage for EverySecond()
    procedure EverySecond(Sender: TSynBackgroundThreadProcess);
    function Find(const aProcess: TMethod): PSynBackgroundTimerTask;
    function Add(const aOnProcess: TOnSynBackgroundTimerProcess;
      const aMsg: RawUtf8; aExecuteNow: boolean): boolean;
  public
    /// initialize the thread for a periodic task processing
    // - you could define some callbacks to nest the thread execution, e.g.
    // assigned to TRestServer.BeginCurrentThread/EndCurrentThread, as
    // made by TRestBackgroundTimer.Create
    constructor Create(const aThreadName: RawUtf8;
      const aOnBeforeExecute: TOnNotifyThread = nil;
      const aOnAfterExecute: TOnNotifyThread = nil;
      aStats: TSynMonitorClass = nil;
      aLogClass: TSynLogClass = nil); reintroduce; virtual;
    /// finalize and wait for the thread ending
    destructor Destroy; override;
    /// define a process method for a task running on a periodic number of seconds
    // - for background process on a mORMot service, consider using TRest
    // TimerEnable/TimerDisable methods, and its associated BackgroundTimer thread
    procedure Enable(const aOnProcess: TOnSynBackgroundTimerProcess;
      aOnProcessSecs: integer);
    /// undefine a task running on a periodic number of seconds
    // - aOnProcess should have been registered by a previous call to Enable() method
    // - returns true on success, false if the supplied task was not registered
    // - for background process on a mORMot service, consider using TRestServer
    // TimerEnable/TimerDisable methods, and their TSynBackgroundTimer thread
    function Disable(const aOnProcess: TOnSynBackgroundTimerProcess): boolean;
    /// add a message to be processed during the next execution of a task
    // - supplied message will be added to the internal FIFO list associated
    // with aOnProcess, then supplied to as aMsg parameter for each call
    // - if aExecuteNow is true, won't wait for the next aOnProcessSecs occurrence
    // - aOnProcess should have been registered by a previous call to Enable() method
    // - returns true on success, false if the supplied task was not registered
    function EnQueue(const aOnProcess: TOnSynBackgroundTimerProcess;
      const aMsg: RawUtf8; aExecuteNow: boolean = false): boolean; overload;
    /// add a message to be processed during the next execution of a task
    // - supplied message will be added to the internal FIFO list associated
    // with aOnProcess, then supplied to as aMsg parameter for each call
    // - if aExecuteNow is true, won't wait for the next aOnProcessSecs occurrence
    // - aOnProcess should have been registered by a previous call to Enable() method
    // - returns true on success, false if the supplied task was not registered
    function EnQueue(const aOnProcess: TOnSynBackgroundTimerProcess;
      const aMsgFmt: RawUtf8; const Args: array of const;
      aExecuteNow: boolean = false): boolean; overload;
    /// remove a message from the processing list
    // - supplied message will be searched in the internal FIFO list associated
    // with aOnProcess, then removed from the list if found
    // - aOnProcess should have been registered by a previous call to Enable() method
    // - returns true on success, false if the supplied message was not registered
    function DeQueue(const aOnProcess: TOnSynBackgroundTimerProcess;
      const aMsg: RawUtf8): boolean;
    /// execute a task without waiting for the next aOnProcessSecs occurrence
    // - aOnProcess should have been registered by a previous call to Enable() method
    // - returns true on success, false if the supplied task was not registered
    function ExecuteNow(const aOnProcess: TOnSynBackgroundTimerProcess): boolean;
    /// execute a task without waiting for the next aOnProcessSecs occurrence
    // - aOnProcess should not have been registered by a previous call to Enable() method
    function ExecuteOnce(const aOnProcess: TOnSynBackgroundTimerProcess): boolean;
    /// wait until no background task is processed
    procedure WaitUntilNotProcessing(timeoutsecs: integer = 10);
    /// low-level access to the internal task list - not thread safe
    property Task: TSynBackgroundTimerTasks
      read fTask;
    /// low-level access to the internal task list count - not thread safe
    property TaskCount: integer
      read fTaskCount;
    /// returns true if there is currenly some tasks processed
    property Processing: boolean
      read fProcessing;
  end;


type
  /// the current state of a TBlockingProcess instance
  TBlockingEvent = (
    evNone,
    evWaiting,
    evTimeOut,
    evRaised);

  /// a semaphore used to wait for some process to be finished
  // - used e.g. by TBlockingCallback in mormot.rest.server.pas
  // - once created, process would block via a WaitFor call, which would be
  // released when NotifyFinished is called by the process background thread
  TBlockingProcess = class(TSynEvent)
  protected
    fTimeOutMs: integer;
    fEvent: TBlockingEvent;
    fOwnedSafe: boolean;
    fSafe: PSynLocker;
    procedure ResetInternal; virtual; // override to reset associated params
  public
    /// initialize the semaphore instance
    // - specify a time out milliseconds period after which blocking execution
    // should be handled as failure (if 0 is set, default 3000 would be used)
    // - an associated mutex shall be supplied
    constructor Create(aTimeOutMs: integer; aSafe: PSynLocker);
      reintroduce; overload; virtual;
    /// initialize the semaphore instance
    // - specify a time out milliseconds period after which blocking execution
    // should be handled as failure (if 0 is set, default 3000 would be used)
    // - an associated mutex would be created and owned by this instance
    constructor Create(aTimeOutMs: integer); reintroduce; overload; virtual;
    /// finalize the instance
    destructor Destroy; override;
    /// called to wait for NotifyFinished() to be called, or trigger timeout
    // - returns the final state of the process, i.e. evRaised or evTimeOut
    function WaitFor: TBlockingEvent; reintroduce; overload; virtual;
    /// called to wait for NotifyFinished() to be called, or trigger timeout
    // - returns the final state of the process, i.e. evRaised or evTimeOut
    function WaitFor(TimeOutMS: integer): TBlockingEvent; reintroduce; overload;
    /// should be called by the background process when it is finished
    // - the caller would then let its WaitFor method return
    // - returns true on success (i.e. status was not evRaised or evTimeout)
    // - if the instance is already locked (e.g. when retrieved from
    // TBlockingProcessPool.FromCallLocked), you may set alreadyLocked=true
    function NotifyFinished(alreadyLocked: boolean = false): boolean; virtual;
    /// just a wrapper to reset the internal Event state to evNone
    // - may be used to re-use the same TBlockingProcess instance, after
    // a successful WaitFor/NotifyFinished process
    // - returns true on success (i.e. status was not evWaiting), setting
    // the current state to evNone, and the Call property to 0
    // - if there is a WaitFor currently in progress, returns false
    function Reset: boolean; virtual;
    /// just a wrapper around fSafe^.Lock
    procedure Lock;
    /// just a wrapper around fSafe^.Unlock
    procedure Unlock;
  published
    /// the current state of process
    // - use Reset method to re-use this instance after a WaitFor process
    property Event: TBlockingEvent
      read fEvent;
    /// the time out period, in ms, as defined at constructor level
    property TimeOutMs: integer
      read fTimeOutMS;
  end;

  /// used to identify each TBlockingProcessPool call
  // - allow to match a given TBlockingProcessPoolItem semaphore
  TBlockingProcessPoolCall = type integer;

  /// a semaphore used in the TBlockingProcessPool
  // - such semaphore have a Call field to identify each execution
  TBlockingProcessPoolItem = class(TBlockingProcess)
  protected
    fCall: TBlockingProcessPoolCall;
    procedure ResetInternal; override;
  published
    /// an unique identifier, when owned by a TBlockingProcessPool
    // - Reset would restore this field to its 0 default value
    property Call: TBlockingProcessPoolCall
      read fCall;
  end;

  /// class-reference type (metaclass) of a TBlockingProcess
  TBlockingProcessPoolItemClass = class of TBlockingProcessPoolItem;

  /// manage a pool of TBlockingProcessPoolItem instances
  // - each call will be identified via a TBlockingProcessPoolCall unique value
  // - to be used to emulate e.g. blocking execution from an asynchronous
  // event-driven DDD process
  // - it would also allow to re-use TEvent system resources
  TBlockingProcessPool = class(TSynPersistent)
  protected
    fClass: TBlockingProcessPoolItemClass;
    fPool: TSynObjectListLightLocked;
    fCallCounter: TBlockingProcessPoolCall; // set TBlockingProcessPoolItem.Call
  public
    /// initialize the pool, for a given implementation class
    constructor Create(aClass: TBlockingProcessPoolItemClass = nil); reintroduce;
    /// finalize the pool
    // - would also force all pending WaitFor to trigger a evTimeOut
    destructor Destroy; override;
    /// book a TBlockingProcess from the internal pool
    // - returns nil on error (e.g. the instance is destroying)
    // - or returns the blocking process instance corresponding to this call;
    // its Call property would identify the call for the asynchronous callback,
    // then after WaitFor, the Reset method should be run to release the mutex
    // for the pool
    function NewProcess(aTimeOutMs: integer): TBlockingProcessPoolItem; virtual;
    /// retrieve a TBlockingProcess from its call identifier
    // - may be used e.g. from the callback of the asynchronous process
    // to set some additional parameters to the inherited TBlockingProcess,
    // then call NotifyFinished to release the caller WaitFor
    // - if leavelocked is true, the returned instance would be locked: caller
    // should execute result.Unlock or NotifyFinished(true) after use
    function FromCall(call: TBlockingProcessPoolCall;
      locked: boolean = false): TBlockingProcessPoolItem; virtual;
  end;


{ ************ Parallel Execution in a Thread Pool }

type
  /// callback implementing some parallelized process for TSynParallelProcess
  // - if 0<=IndexStart<=IndexStop, it should execute the corresponding process
  // - this Method execution time is expected to be fair according to its indexes
  TOnSynParallelProcess = procedure(IndexStart, IndexStop: integer) of object;

  /// thread executing process for TSynParallelProcess
  TSynParallelProcessThread = class(TSynBackgroundThreadMethodAbstract)
  protected
    fMethod: TOnSynParallelProcess;
    fIndexStart, fIndexStop: integer;
    procedure Start(const Method: TOnSynParallelProcess;
      IndexStart, IndexStop: integer);
    /// executes fMethod(fIndexStart,fIndexStop)
    procedure Process; override;
  public
  end;

  /// allow parallel execution of an index-based process in a thread pool
  // - will create its own thread pool, then execute any method by spliting the
  // work over each thread, so Method execution time is expected to be fair
  TSynParallelProcess = class(TSynPersistent)
  protected
    fSafe: TOSLightLock; // only used to serialize ParallelRunAndWait()
    fThreadName: RawUtf8;
    fPool: array of TSynParallelProcessThread;
    fThreadPoolCount: integer;
    fParallelRunCount: integer;
  public
    /// initialize the thread pool
    // - you could define some callbacks to nest the thread execution, e.g.
    // assigned to TRestServer.BeginCurrentThread/EndCurrentThread
    // - up to MaxThreadPoolCount=32 threads could be setup (you may allow a
    // bigger value, but interrest of this thread pool is to have its process
    // saturating each CPU core)
    // - if ThreadPoolCount is 0, no thread would be created, and process
    // would take place in the current thread
    constructor Create(ThreadPoolCount: integer; const ThreadName: RawUtf8;
      const OnBeforeExecute: TOnNotifyThread = nil;
      const OnAfterExecute: TOnNotifyThread = nil;
      MaxThreadPoolCount: integer = 32); reintroduce; virtual;
    /// finalize the thread pool
    destructor Destroy; override;
    /// run a method in parallel, and wait for the execution to finish
    // - will split ahead Method[0..MethodCount-1] execution over the threads,
    // so the Method execution time is expected to be fair
    // - in case of any exception during process, an ESynParallel
    // exception would be raised by this method
    // - if OnMainThreadIdle is set, the current thread (which is expected to be
    // e.g. the main UI thread) won't process anything, but call this event
    // during waiting for the background threads
    procedure ParallelRunAndWait(const Method: TOnSynParallelProcess;
      MethodCount: integer; const OnMainThreadIdle: TNotifyEvent = nil);
  published
    /// how many threads have been activated
    property ParallelRunCount: integer
      read fParallelRunCount;
    /// how many threads are currently in this instance thread pool
    property ThreadPoolCount: integer
      read fThreadPoolCount;
    /// some text identifier, used to distinguish each owned thread
    property ThreadName: RawUtf8
      read fThreadName;
  end;



{ ************ Server Process Oriented Thread Pool }

type
  {$M+} // published properties RTTI even when parent class did not enable it

  /// a simple TThread with a "Terminate" event run in the thread context
  // - the TThread.OnTerminate event is run within Synchronize() so did not
  // match our expectations to be able to release the resources in the thread
  // context which created them (e.g. for COM objects, or some DB drivers)
  // - used internally by THttpServerGeneric.NotifyThreadStart() - you should
  // not have to use the protected fOnThreadTerminate event handler
  // - also define a Start method for compatibility with older versions of Delphi
  TSynThread = class(TThreadAbstract)
  protected
    fStartNotified: TObject;
    // we defined an fOnThreadTerminate event which would be run in the terminated
    // thread context (whereas TThread.OnTerminate is called in the main thread)
    // -> see THttpServerGeneric.OnHttpThreadTerminate event property
    fOnThreadTerminate: TOnNotifyThread;
    procedure DoTerminate; override;
  public
    /// initialize the thread instance, in non suspended state
    constructor Create(CreateSuspended: boolean); reintroduce; virtual;
    /// safe version of Sleep() which won't break the thread process
    // - returns true if the thread was Terminated
    // - returns false if successfully waited up to MS milliseconds
    function SleepOrTerminated(MS: cardinal): boolean;
    /// ensure fOnThreadTerminate is called only if NotifyThreadStart has been done
    property StartNotified: TObject
      read fStartNotified write fStartNotified;
  end;

  /// abstract class to implement a thread with start/stop notifications
  // - e.g. a server thread
  // - do not use this class, but rather the THttpServer, THttpApiServer
  // or TWebSocketServer (as defined in mormot.net.websock)
  TNotifiedThread = class(TSynThread)
  protected
    fProcessName: RawUtf8;
    fOnThreadStart: TOnNotifyThread;
    procedure SetOnTerminate(const Event: TOnNotifyThread); virtual;
    procedure NotifyThreadStart(Sender: TSynThread);
    procedure NotifyThreadStop(Sender: TSynThread);
  public
    /// initialize the server instance, in non suspended state
    constructor Create(CreateSuspended: boolean;
      const OnStart, OnStop: TOnNotifyThread;
      const ProcessName: RawUtf8); reintroduce; virtual;
    /// assign each thread to a single logical CPU core
    // - for instance, for a HTTP server, it may ensure better scalability with
    // short-living requests and high number of threads
    procedure SetServerThreadsAffinityPerCpu(
      const log: ISynLog; const threads: TThreadDynArray);
    /// assign each thread to a single hardware CPU socket
    // - for instance, for a HTTP server, it may ensure better scalability on
    // complex hardware with several physical CPU packages - but it is very
    // picky, so should be enabled only with proper testing on the actual HW
    procedure SetServerThreadsAffinityPerSocket(
      const log: ISynLog; const threads: TThreadDynArray);
  end;

  /// abstract class to implement a thread with logging notifications
  // - inherited classes should override the DoExecute method instead of Execute
  TLoggedThread = class(TNotifiedThread)
  protected
    fLogClass: TSynLogClass;
    fLog: TSynLog; // the logging instance within the DoExecute thread context
    fExecuteMessage: RawUtf8;
    fProcessing, fStartAfterConstruction: boolean;
    fFlag1, fFlag2: byte; // some inherited flags up to 32-bit
    procedure Execute; override;
    procedure DoExecute; virtual; abstract; // overriden for background process
  public
    /// initialize the server instance, in non suspended state
    // - this class won't set FreeAndTerminate := nil at this method level
    constructor Create(CreateSuspended: boolean;
      const OnStart, OnStop: TOnNotifyThread; Logger: TSynLogClass;
      const ProcName: RawUtf8); reintroduce; virtual;
    /// overriden to support the fStartAfterConstruction internal flag
    // - whenever fStartAfterConstruction is used, the underlying RTL thread
    // must always be created with CreateSuspended=true in Create()
    procedure AfterConstruction; override;
    /// notify the thread to be terminated, and wait for DoExecute to finish
    procedure TerminateAndWaitFinished(TimeOutMs: integer = 5000); virtual;
    /// wait for DoExecute to finish
    function WaitFinished(TimeOutMs: integer = 5000): boolean;
    /// the associated logging class
    property LogClass: TSynLogClass
      read fLogClass;
    /// internal flag set by Execute, and used e.g. by TerminateAndWaitFinished
    property Processing: boolean
      read fProcessing;
  published
    /// the name of this thread, as supplied to SetCurrentThreadName()
    property ProcessName: RawUtf8
      read fProcessName;
    /// some info at shutdown about any exception raised during DoExecute process
    property ExecuteMessage: RawUtf8
      read fExecuteMessage;
  end;

  TLoggedWorker = class;

  /// TDocVariantData background thread callback for TLoggedWorkThread.Create
  TOnLoggedWorkProcessData = procedure(const Context: TDocVariantData) of object;

  /// data structure used internally by TLoggedWorkThread/TLoggedWorker
  TLoggedWork = record
    Name: RawUtf8;
    Task: TNotifyEvent; // may be TOnLoggedWorkProcessData
    Sender: TObject;
    Data: TDocVariantData;
  end;

  /// a class able to run some complex/long process in its own background thread
  // - with proper logging and eventual ending notification
  // - a dedicated thread will be initialized and launched for the process, so
  // OnExecute() should better take some time to be worth the thread creation
  // - see TLoggedWorker for a global mechanism to handle a pool of this class
  // - note: set FreeOnTerminate := true (unless ManualWaitForAndFree is true),
  // so never call Free/Destroy to finalize, but call Terminate with proper
  // cross-dereference in any owner thread
  TLoggedWorkThread = class(TLoggedThread)
  protected
    fOwner: TLoggedWorker;
    fWork: TLoggedWork;
    fOnDone: TNotifyEvent;
    procedure DoExecute; override;
  public
    /// this constructor will directly start the thread in background
    // - with the context supplied to OnExecute() as a regular Sender: TObject
    // - OnExecuted() will eventually be run with Sender as TLoggedWorkThread
    constructor CreateOwned(Owner: TLoggedWorker; const ProcessName: RawUtf8;
      Sender: TObject; const OnExecute: TNotifyEvent;
      const OnExecuted: TNotifyEvent = nil; Suspended: boolean = false);
        overload;
    /// this constructor will directly start the thread in background
    // - with the context supplied to OnExecute() as a TDocVariantData object
    // initialized from name/value pairs from this constructor
    // - OnExecuted() will eventually be run with Sender as TLoggedWorkThread
    // - named CreateOwnedAs() to circumvent Delphi "array of const" bug
    constructor CreateOwnedAs(Owner: TLoggedWorker; const ProcessName: RawUtf8;
      const NameValuePairs: array of const; const OnExecute: TOnLoggedWorkProcessData;
      const OnExecuted: TNotifyEvent = nil; Suspended: boolean = false);
    /// this constructor will directly start the thread in background
    // - with the context as its internal TLoggedWork data structure
    constructor CreateOwned(Owner: TLoggedWorker; const Work: TLoggedWork;
      const OnExecuted: TNotifyEvent = nil; Suspended: boolean = false);
        overload;
    /// this constructor will directly start the thread in background
    // - with the context supplied to OnExecute() as a regular Sender: TObject
    constructor Create(Logger: TSynLogClass; const ProcessName: RawUtf8;
      Sender: TObject; const OnExecute: TNotifyEvent;
      Suspended: boolean = false; ManualWaitForAndFree: boolean = false);
        reintroduce; overload;
    /// this constructor will directly start the thread in background
    // - with the context supplied to OnExecute() as a regular Sender: TObject
    // - OnExecuted() will eventually be run with Sender as TLoggedWorkThread
    constructor Create(Logger: TSynLogClass; const ProcessName: RawUtf8;
      Sender: TObject; const OnExecute, OnExecuted: TNotifyEvent;
      Suspended: boolean = false; ManualWaitForAndFree: boolean = false);
        reintroduce; overload;
    /// this constructor will directly start the thread in background
    // - with the context as its internal TLoggedWork data structure
    constructor Create(Logger: TSynLogClass; const Work: TLoggedWork;
      const OnExecuted: TNotifyEvent = nil; Suspended: boolean = false;
      ManualWaitForAndFree: boolean = false);
        reintroduce; overload;
    /// this constructor will directly start the thread in background
    // - with the context supplied to OnExecute() as a TDocVariantData object
    // initialized from name/value pairs from this constructor
    // - OnExecuted() will eventually be run with Sender as TLoggedWorkThread
    // - named CreateAs() to circumvent Delphi "array of const" bug
    constructor CreateAs(Logger: TSynLogClass; const ProcessName: RawUtf8;
      const NameValuePairs: array of const; const OnExecute: TOnLoggedWorkProcessData;
      const OnExecuted: TNotifyEvent = nil; Suspended: boolean = false);
  end;

  /// execute tasks in a pool of runtime-adjusted TLoggedWorkThread
  // - as used e.g. by TSynTestCase.Run/RunWait methods
  // - in respect to TSynThreadPool, threads will be created and released on need
  // - tasks should better take at least some dozen milliseconds to leverage the
  // cost of creating a thread by the Operating System
  TLoggedWorker = class(TObjectLightLock)
  protected
    fRunning: integer;
    fMaxRunning: integer;
    fPending: array of TLoggedWork; // pending Run() if ForcedThreaded
    fIdle: TSynEvent; // notify WaitFor() when fRunning reaches 0
    fSynLog: TSynLogClass;
    fTerminated: boolean;
    fOnBeforeEachTask, fOnAfterEachTask: TNotifyEvent;
    procedure RunOne(const Work: TLoggedWork; ForcedThread: boolean);
    // called from TLoggedWorkThread when its task has finished: run pending
    procedure RunDone(Sender: TObject); virtual;
  public
    /// initialize the task threading process
    // - default aMaxThread=0 will use CpuThreads = SystemInfo.dwNumberOfProcessors
    constructor Create(aSynLog: TSynLogClass; aMaxThread: integer = 0); reintroduce;
    /// finalize this instance, aborting and waiting for closure if needed
    destructor Destroy; override;
    /// execute a task method, possibly in a dedicated TLoggedWorkThread
    // - OnTask() should take some time running, to be worth a thread execution
    // - default ForcedThread=false ensure TLoggedWorker.Running <= MaxRunning
    // or would just block and execute OnTask(Sender) in the current (main) thread
    // - ForcedThread=true will put OnTask(Sender) in an internal queue if
    // TLoggedWorker.Running > MaxRunning and never use the current (main) thread
    procedure Run(const OnTask: TNotifyEvent; Sender: TObject;
      const TaskName: RawUtf8; ForcedThread: boolean = false); overload;
    /// execute a task method, possibly in a dedicated TLoggedWorkThread
    // - overloaded method using a TDocVariantData-oriented task
    procedure Run(const OnTask: TOnLoggedWorkProcessData;
      const NameValuePairs: array of const; const TaskName: RawUtf8;
      ForcedThread: boolean = false); overload;
    /// wait for background thread started by Run() to finish
    // - returns true on success, false on timeout
    // - only one thread should call RunWait() at a time
    // - can optionally call CheckSynchronize() if needed
    function RunWait(TimeoutSec: integer = 60; CallSynchronize: boolean = false): boolean;
    /// check if Running > 0
    function Waiting: boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// abort any pending task in internal queue
    procedure Terminate(AndWait: boolean = false);
    /// callback executed before each internal task is processed in its thread
    property OnBeforeEachTask: TNotifyEvent
      read fOnBeforeEachTask write fOnBeforeEachTask;
    /// callback executed after each internal task is processed in its thread
    property OnAfterEachTask: TNotifyEvent
      read fOnAfterEachTask write fOnAfterEachTask;
  published
    /// how many TLoggedWorkThread are currently running
    property Running: integer
      read fRunning;
    /// up to how many TLoggedWorkThread could be used
    // - default to CpuThreads if 0 is kept at Create()
    // - lwtForceThreadMaybeQueued would use an internal queue
    property MaxRunning: integer
      read fMaxRunning;
  end;

  TSynThreadPool = class;

  /// defines the work threads used by TSynThreadPool
  TSynThreadPoolWorkThread = class(TSynThread)
  protected
    fOwner: TSynThreadPool;
    fThreadNumber: integer;
    {$ifndef USE_THREADWINIOCP}
    fProcessingContext: pointer; // protected by fOwner.fSafe.Lock
    fEvent: TSynEvent;
    {$endif USE_THREADWINIOCP}
    procedure NotifyThreadStart(Sender: TSynThread);
  public
    /// initialize the thread
    constructor Create(Owner: TSynThreadPool); reintroduce;
    /// finalize the thread
    destructor Destroy; override;
    /// will loop for any pending task, and execute fOwner.Task()
    procedure Execute; override;
    /// the associated thread pool
    property Owner: TSynThreadPool
      read fOwner;
  end;

  TSynThreadPoolWorkThreads = array of TSynThreadPoolWorkThread;

  /// a simple Thread Pool, used e.g. for fast handling HTTP/1.0 requests
  // - implemented over I/O Completion Ports under Windows, or a classical
  // Event-driven approach under Linux/POSIX
  TSynThreadPool = class
  protected
    fPendingContextCount: integer;
    fPendingTasks: integer;
    fWaiters: integer;
    {$ifdef USE_THREADWINIOCP}
    fRequestQueue: THandle;   // IOCP has its own internal queue
    {$else}
    fPendingSafe: TLightLock; // single 32-bit field is enough
    fPendingFirst, fPendingLast: integer; // O(1) FIFO in fPendingContext[]
    fPendingContext: TPointerDynArray;
    {$endif USE_THREADWINIOCP}
    fWorkThreadCount: integer;
    fRunningThreads: integer;
    fExceptionsCount: integer;
    fContentionAbortDelay: integer;
    fWorkThread: TSynThreadPoolWorkThreads;
    fOnThreadTerminate: TOnNotifyThread;
    fOnThreadStart: TOnNotifyThread;
    fContentionTime: Int64;
    fContentionAbortCount: cardinal;
    fContentionCount: cardinal;
    fName, fPoolName: RawUtf8;
    fTerminated: boolean;
    {$ifndef USE_THREADWINIOCP}
    fQueuePendingContext: boolean;
    function GetPendingContextCount: integer;
    function PopPendingContext(aCaller: TSynThreadPoolWorkThread): pointer;
    function QueueLength: integer; virtual; // assumed stable while running
    {$endif USE_THREADWINIOCP}
    /// end thread on IO error
    function NeedStopOnIOError: boolean; virtual;
    /// process to be executed after notification
    procedure Task(aCaller: TSynThreadPoolWorkThread;
      aContext: pointer); virtual; abstract;
    /// finalize a queue item on Terminate - e.g. call Free/Dispose on aContext
    procedure TaskAbort(aContext: pointer); virtual;
    procedure TaskAllDone; virtual;
    procedure TaskDone;
    procedure DoTask(aCaller: TSynThreadPoolWorkThread; aContext: pointer);
    procedure DoTaskAbort(aContext: pointer);
  public
    /// initialize a thread pool with the supplied number of threads
    // - abstract Task() virtual method will be called by one of the threads
    // - up to 256 threads can be associated to a Thread Pool
    // - on Windows, can optionaly accept aOverlapHandle - a handle previously
    // opened using Windows Overlapped I/O (IOCP)
    // - on POSIX, aQueuePendingContext=true will store the pending context into
    // an internal queue, so that Push() returns true until the queue is full
    {$ifdef USE_THREADWINIOCP}
    constructor Create(NumberOfThreads: integer = 32;
      aOverlapHandle: THandle = INVALID_HANDLE_VALUE; const aName: RawUtf8 = '');
    {$else}
    constructor Create(NumberOfThreads: integer = 32;
      aQueuePendingContext: boolean = false; const aName: RawUtf8 = '');
    {$endif USE_THREADWINIOCP}
    /// shut down the Thread pool, releasing all associated threads
    destructor Destroy; override;
    /// let a task (specified as a pointer) be processed by the Thread Pool
    // - returns false if there is no idle thread available in the pool and
    // Create(aQueuePendingContext=false) was used (caller should retry later);
    // if aQueuePendingContext was true in Create, or IOCP is used, the supplied
    // context will be added to an internal list and handled when possible
    // - if aWaitOnContention is default false, returns immediately when the
    // queue is full; set aWaitOnContention=true to wait up to
    // ContentionAbortDelay ms and retry to queue the task
    function Push(aContext: pointer; aWaitOnContention: boolean = false): boolean;
    /// wait for PendingTasks to reach 0, i.e. all Push() be executed and done
    // - by design, this class accept multiple concurrent WaitFor() threads
    function WaitFor(TimeOutMS: cardinal): boolean;
    {$ifndef USE_THREADWINIOCP}
    /// may be called after Push() returned false to see if queue was actually full
    // - returns false if QueuePendingContext is false
    function QueueIsFull: boolean;
    /// if the pool should maintain an internal queue when all threads are busy
    // - supplied as Create constructor parameter
    property QueuePendingContext: boolean
      read fQueuePendingContext;
    {$endif USE_THREADWINIOCP}
    /// low-level access to the threads defined in this thread pool
    property WorkThread: TSynThreadPoolWorkThreads
      read fWorkThread;
  published
    /// how many threads are available in the pool
    // - maps Create() parameter, i.e. 32 by default
    property WorkThreadCount: integer
      read fWorkThreadCount;
    /// how many threads are currently processing tasks in this thread pool
    // - is in the range 0..WorkThreadCount
    property RunningThreads: integer
      read fRunningThreads;
    /// how many tasks were rejected due to thread pool contention
    // - if this number is high, consider setting a higher number of threads,
    // or profile and tune the Task method
    property ContentionAbortCount: cardinal
      read fContentionAbortCount;
    /// milliseconds delay to reject a connection due to contention
    // - default is 5000, i.e. 5 seconds wait for some room to be available
    // in the IOCP or aQueuePendingContext internal list
    // - during this delay, no new connection is available (i.e. Accept is not
    // called), so that a load balancer could detect the contention and switch
    // to another instance in the pool, or a direct client may eventually have
    // its connection rejected, so won't start sending data
    property ContentionAbortDelay: integer
      read fContentionAbortDelay write fContentionAbortDelay;
    /// total milliseconds spent waiting for an available slot in the queue
    // - contention won't fail immediately, but will retry until ContentionAbortDelay
    // - any high number here requires code refactoring of the Task method
    property ContentionTime: Int64
      read fContentionTime;
    /// how many times the pool waited for an available slot in the queue
    // - contention won't fail immediately, but will retry until ContentionAbortDelay
    // - any high number here may better increase the threads count
    // - use this property and ContentionTime to compute the average contention time
    property ContentionCount: cardinal
      read fContentionCount;
    /// how many input tasks are currently waiting to be affected to threads
    property PendingContextCount: integer
      {$ifdef USE_THREADWINIOCP} read fPendingContextCount;
      {$else} read GetPendingContextCount; {$endif}
    /// how many input tasks are currently pending or executing in threads
    property PendingTasks: integer
      read fPendingTasks;
  end;

type
  /// abstract executable task for TSynThreadTasks
  // - inherit from this class and define any input/output parameters as fields
  // - instances passed to TSynThreadTasks.Add() become owned by the thread pool
  TSynThreadTask = class(TSynPersistent)
  protected
    /// execute this task in one TSynThreadTasks worker thread
    procedure DoExecute(aCaller: TSynThreadPoolWorkThread); virtual; abstract;
  end;

  /// TSynThreadTasks.Add() task instance redirecting to a TNotifyEvent
  TSynThreadEventTask = class(TSynThreadTask)
  protected
    procedure DoExecute(aCaller: TSynThreadPoolWorkThread); override;
  public
    Sender: TObject;
    Worker: TNotifyEvent;
    Tag: PtrUInt;
    /// prepare this TNotifyEvent execution instanc in TSynThreadTasks queue
    constructor Create(aSender: TObject; const aWorker: TNotifyEvent;
      aTag: PtrUInt = 0); reintroduce;
  end;

  /// execute TSynThreadTask instances in a persistent thread pool
  // - Add() takes ownership of the supplied task instance
  // - tasks are executed by the persistent TSynThreadPool worker threads
  TSynThreadTasks = class(TSynThreadPool)
  protected
    procedure Task(aCaller: TSynThreadPoolWorkThread;
      aContext: pointer); override;
    procedure TaskAbort(aContext: pointer); override;
  public
    /// create a persistent pool able to execute TSynThreadTask instances
    constructor Create(NumberOfThreads: integer = 32;
      const aName: RawUtf8 = ''); reintroduce;
    /// add one owned task to the execution queue
    // - always takes ownership of aTask, even when returning false
    function Add(aTask: TSynThreadTask;
      aWaitOnContention: boolean = true): boolean; overload;
    /// add one or severl owned TNotifyEvent task(s) to the execution queue
    function Add(Sender: TObject; const Worker: TNotifyEvent;
      Count: integer = 1; Tag: PtrUInt = 0): integer; overload;
  end;

  {$M-}


const
  // allow up to 256 * 2MB = 512MB of RAM for the TSynThreadPoolWorkThread stack
  THREADPOOL_MAXTHREADS = 256;

/// adjust the number of threads to the actual system it runs on
// - e.g. Windows ARM PRISM has troubles with multiple threads, so we limit to 4
procedure ThreadCountAdjust(var aThreadPoolCount: integer);


{ ************* TPipeStream Read/Write synchronization between two threads }

type
  /// allow to customize TPipeStream behavior
  // - psoWritePartial for Write() to return without blocking on partial sending
  // - psoWriteNonBlocking for Write() to return 0 bytes on full buffer
  // - psoWritePosition for Position to return the Write() number of bytes
  // instead of the Read() number of bytes by default
  // - psoReadNonBlocking for Read() to return 0 bytes on empty buffer
  // - psoReadCheckSynchronize for Read() to detect the main thread and call
  // CheckSynchronize which is slower but allow VCL/LCL UI responsiveness
  // - by default, Read() or Write() after Abort would return -1 unless
  // psoReadErrorRaiseException or psoWriteErrorRaiseException are set
  // - psoCheckThread will ensure Read() and Write() are always called from
  // the very same thread - may be useful to debug some unexpected behavior
  TPipeStreamOption = (
    psoWritePartial,
    psoWriteNonBlocking,
    psoWritePosition,
    psoReadNonBlocking,
    psoReadCheckSynchronize,
    psoReadErrorRaiseException,
    psoWriteErrorRaiseException,
    psoCheckThread);
  /// define TPipeStream optional behavior
  TPipeStreamOptions = set of TPipeStreamOption;

  /// abstract TStream which transmits its Write() method into its Read()
  // - used e.g. to efficiently synchronize/pipe data between two threads,
  // as exactly one producer/Write thread and one consumer/Read thread
  // - purpose is to replace e.g. a TFileStream with some asynchronous source
  // of data, e.g. a HTTP request made in its background thread
  // - descendants supply their own notification/waiting mechanism
  TPipeStreamAbstract = class(TStreamWithNoSeek)
  protected
    fLock: TLightLock;  // protects MoveFast + ResetNotify
    fOptions: TPipeStreamOptions;
    fFinished: boolean;
    fBuffer: PAnsiChar; // =nil after Close
    fBufferSize, fPending: integer;
    fReadPos, fWritePos: integer;
    fReadTimeout, fWriteTimeout: cardinal;
    fOnClose: TNotifyEvent;
    fCallingThread: array[{wr=}boolean] of TThreadID;
    // wr=false for the reader, wr=true for the writer
    // called outside fLock on readiness transitions or Abort; should not raise
    procedure Notify(wr: boolean); virtual; abstract;
    // called within fLock before checking/consuming the available data/space
    procedure ResetNotify(wr: boolean); virtual;
    // called outside fLock; default false means no blocking wait
    function WaitNotify(wr: boolean): boolean; virtual;
    procedure CheckCallingThread(wr: boolean);
    function DoClose(wr: boolean): integer;
    function GetSize: Int64; override;
    procedure DoTerminate; virtual; // called once from Abort/Destroy
  public
    /// initialize this TStream and its internal buffer
    constructor Create(aBufSize: cardinal = 65536); reintroduce;
    /// finalize this instance and its buffer
    // - both producer/consumer threads should not use this instance from now on
    // - descendants must call Abort before releasing notification resources
    destructor Destroy; override;
    /// abort/close any blocking Read/Write process
    // - as eventually called by Destroy - so you should not have to call this
    // method, unless you want to break both Read() and Write() blocking methods
    // - will force Read() and Write() to return -1 from now on or raise exception
    procedure Abort; virtual;
    /// signal successful end of writing without discarding buffered data
    // - call from the producer after its last Write()
    // - non-blocking Read() returns STREAM_READ_EOF once drained
    // - blocking Read() returns 0 once drained
    procedure Finish;
    /// read up to Count bytes waiting for data sent on Write()
    // - this method may block when the internal buffer is empty (Pending = 0)
    // - may return less than Count bytes if there is some data in the buffer
    // - return 0 if no data is available in non-blocking mode or on timeout
    // - return STREAM_READ_EOF after Finish in non-blocking mode
    // - return -1 or raise exception after Abort
    // - by default, TPipeStream.Position/Size reflect the total number of bytes
    // from Read(), unless the psoWritePosition option is set
    function Read(var Buffer; Count: Longint): Longint; override;
    /// send Count bytes to the corresponding Read() on the other side of pipe
    // - may block when the internal buffer is full, until Count bytes are sent
    // - may write less than Count bytes in non-blocking mode, on timeout,
    // or if psoWritePartial has been set
    // - return -1 or raise exception after Abort or Finish
    function Write(const Buffer; Count: Longint): Longint; override;
    /// check if Abort has been called and pipe process was stopped
    function Closed: boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// informative value about data waiting for Read() - not thread-safe by design
    property Pending: integer
      read fPending;
    /// informative value about the internal buffer size as supplied to Create()
    property Capacity: integer
      read fBufferSize;
    /// Read() optional timeout in milliseconds
    // - convenient e.g. when used in conjunction with sockets
    property ReadTimeout: cardinal
      read fReadTimeout write fReadTimeout;
    /// Write() optional timeout in milliseconds
    // - convenient e.g. when used in conjunction with sockets
    property WriteTimeout: cardinal
      read fWriteTimeout write fWriteTimeout;
    /// customize the instance behavior
    property Options: TPipeStreamOptions
      read fOptions write fOptions;
    /// internal metadata field which will be returned as TPipeStream.Size
    // - convenient e.g. when the eventual/final resource size is known
    // - equals -1 by default, i.e. if Size value should follow current Position
    property ExpectedSize: Int64
      read fSize write fSize;
    /// called by Destroy/Abort e.g. to force shutdown of the running threads
    property OnClose: TNotifyEvent
      read fOnClose write fOnClose;
  end;

  /// a pipe with TSynEvent-based blocking Read/Write synchronization
  // - preserves the historical TPipeStream behavior, including timeouts
  TPipeStream = class(TPipeStreamAbstract)
  protected
    fCanRead: TSynEvent;
    fCanWrite: TSynEvent;
    procedure Notify(wr: boolean); override;
    procedure ResetNotify(wr: boolean); override;
    function WaitNotify(wr: boolean): boolean; override;
  public
    /// initialize this TStream and its internal buffer
    constructor Create(aBufSize: cardinal = 65536); reintroduce;
    /// finalize this instance and its buffer
    destructor Destroy; override;
  end;

  /// abstract TPipeStream class holding a Thread for background Write() process
  TBackgroundPipeStream = class(TPipeStream)
  protected
    fThread: TLoggedThread;
  public
    /// initialize this instance with an associated TLoggedThread
    // - the supplied Thread instance will be owned and freed with this TStream
    constructor Create(aThread: TLoggedThread; aExpectedSize: Int64 = -1;
      aBufSize: cardinal = 65536); reintroduce; overload;
    /// initialize this instance executing a method in a TLoggedWorkThread
    constructor Create(Logger: TSynLogClass; const ProcessName: RawUtf8;
      Sender: TObject; const OnExecute: TNotifyEvent); reintroduce; overload;
    /// call Thread.Terminate and finalize this TStream instance
    destructor Destroy; override;
    /// raw access to the associated background Thread
    property Thread: TLoggedThread
      read fThread;
  end;


implementation


{$ifdef FPC} // already part of mormot.defines.inc but seems needed with -O2
  {$WARN 5093 off} // function result variable of a managed uninitialized 1
{$endif FPC}


{ ************* TThreads thread-safe wrapper }

{ TThreads }

procedure TThreads.Add(t: TThread);
begin
  Safe.Lock;
  try
    PtrArrayAdd(List, t);
  finally
    Safe.UnLock;
  end;
end;

procedure TThreads.Terminated(t: TThread);
begin
  if t <> nil then
    PtrArrayDelete(List, t, Safe);
end;

procedure TThreads.Terminate;
var
  i: PtrInt;
begin
  Safe.Lock;
  try
    for i := 0 to length(List) - 1 do
      List[i].Terminate;
  finally
    Safe.UnLock;
  end;
end;

procedure TThreads.TerminateAndWait(secs: integer; sender: TObject;
  logclass: TSynLogClass);
var
  tix, endtix, lasttix: cardinal;
  log: ISynLog;
begin
  if List = nil then
    exit;
  if logclass <> nil then
    logclass.EnterLocal(log, sender, 'Shutdown');
  Terminate;
  if secs <= 0 then
    exit;
  lasttix := GetTickSec;
  endtix := lasttix + cardinal(secs); // never wait forever
  repeat
    SleepHiRes(10);
    if List = nil then
      exit; // all thread did call Terminated()
    tix := GetTickSec;
    if Assigned(log) and
       (lasttix <> tix) then
      log.Log(sllTrace, 'TerminateAndWait: threads=#', [length(List)], sender);
    lasttix := tix;
  until tix > endtix;
end;


{ ************ IAutoFree and IAutoLocker Reference-Counted Process }

{ TAutoFree }

constructor TAutoFree.Create(var localVariable; obj: TObject);
begin
  fObject := obj;
  TObject(localVariable) := obj;
end;

constructor TAutoFree.Create(const varObjPairs: array of pointer);
var
  n, i: PtrInt;
begin
  n := length(varObjPairs);
  if (n = 0) or
     (n and 1 = 1) then
    exit;
  n := n shr 1;
  if n = 0 then
    exit;
  if n = 1 then
  begin
    fObject := varObjPairs[1];
    PPointer(varObjPairs[0])^ := fObject;
    exit;
  end;
  SetLength(fObjectList, n);
  for i := 0 to n - 1 do
  begin
    fObjectList[i] := varObjPairs[i * 2 + 1];
    PPointer(varObjPairs[i * 2])^ := fObjectList[i];
  end;
end;

procedure TAutoFree.ForMethod;
begin
  // do-nothing method to circumvent the Delphi 10.4 IAutoFree early release
end;

class function TAutoFree.One(var localVariable; obj: TObject): IAutoFree;
begin
  result := Create(localVariable,obj);
  {$ifdef ISDELPHI104}
  result.ForMethod;
  {$endif ISDELPHI104}
end;

class function TAutoFree.Several(const varObjPairs: array of pointer): IAutoFree;
begin
  result := Create(varObjPairs);
  // inlining is not possible on Delphi -> Delphi 10.4 caller should run ForMethod :(
end;

procedure TAutoFree.Another(var localVariable; obj: TObject);
var
  n: PtrInt;
begin
  n := length(fObjectList);
  SetLength(fObjectList, n + 1);
  fObjectList[n] := obj;
  TObject(localVariable) := obj;
end;

destructor TAutoFree.Destroy;
var
  i: PtrInt;
begin
  if fObjectList <> nil then
    for i := length(fObjectList) - 1 downto 0 do // release FILO
      fObjectList[i].Free;
  fObject.Free;
  inherited;
end;


{ TAutoLocker }

constructor TAutoLocker.Create;
begin
  fSafe.Init;
end;

destructor TAutoLocker.Destroy;
begin
  fSafe.Done;
  inherited Destroy;
end;

function TAutoLocker.ProtectMethod: IUnknown;
begin
  result := TAutoLock.Create(@fSafe);
end;

procedure TAutoLocker.Enter;
begin
  fSafe.Lock;
end;

procedure TAutoLocker.Leave;
begin
  fSafe.UnLock;
end;

function TAutoLocker.Safe: PSynLocker;
begin
  result := @fSafe;
end;


{ ************ Thread-Safe TSynQueue and TPendingTaskList }

{ TSynQueue }

constructor TSynQueue.Create(aArrayTypeInfo: PRttiInfo; const aName: RawUtf8;
  aKind: TRttiParserType; aCaseInsensitive: boolean);
begin
  inherited Create(aName);
  fFirst := -1;
  fLast := -2;
  fValues.Init(aArrayTypeInfo, fValueVar, @fCount);
  if aKind = ptNone then
    aKind := fValues.Info.ArrayFirstFieldSort; // compare by first field
  if aKind <> ptNone then
    fValues.Compare := DynArraySortOne(aKind, aCaseInsensitive); // may be nil
  if Assigned(OsWaitOnValue) and
     Assigned(OsWakeAllOnValue) and
     Assigned(OsWakeOnValue) then
    fWaitPopSequence := 1; // <> 0 to trigger OS futex usage
end;

{$ifdef HASGENERICS}
class function TSynQueue.New<TEvent>(const aName: RawUtf8;
  aKind: TRttiParserType; aCaseInsensitive: boolean): TSynQueue;
begin
  result := TSynQueue.Create(TypeInfo(TArray<TEvent>), aName, aKind, aCaseInsensitive);
end;
{$endif HASGENERICS}

destructor TSynQueue.Destroy;
begin
  WaitPopFinalize;
  // waiters takes fSafe, so zero means the last unregister has unlocked
  while Waiters <> 0 do
    SleepHiRes(1);
  Clear; // also take the write lock before freeing the queue storage
  inherited Destroy;
end;

procedure TSynQueue.Clear;
begin
  fSafe.WriteLock;
  try
    fValues.Clear;
    fFirst := -1;
    fLast := -2;
  finally
    fSafe.WriteUnLock;
  end;
end;

function TSynQueue.ReadOnlyLockedCount: integer;
var
  f, l: integer;
begin
  f := fFirst;
  l := fLast;
  if f < 0 then
    result := 0
  else if f <= l then
    result := l - f + 1
  else
    result := fCount - f + l + 1;
end;

function TSynQueue.Count: integer;
begin
  result := 0;
  if (self = nil) or
     (fFirst < 0) then
    exit;
  fSafe.ReadOnlyLock;
  try
    result := ReadOnlyLockedCount;
  finally
    fSafe.ReadOnlyUnLock;
  end;
end;

function TSynQueue.Capacity: integer;
begin
  if self = nil then
    result := 0
  else
    result := fValues.Capacity;
end;

function TSynQueue.Pending: boolean;
begin
  // some false positive are by design allowed in heavily multi-threaded context
  result := (self <> nil) and
            (fFirst >= 0);
end;

function TSynQueue.Waiters: integer;
begin
  fSafe.ReadOnlyLock;
  try
    result := fWaitPopCounter;
  finally
    fSafe.ReadOnlyUnLock;
  end;
end;

procedure TSynQueue.Push(const aValue);
var
  wake: boolean;
begin
  wake := false;
  fSafe.WriteLock;
  try
    if fFirst < 0 then
    begin
      fFirst := 0; // start from the bottom of the void queue
      fLast := 0;
      if fCount = 0 then
        fValues.Count := 64;
    end
    else if fFirst <= fLast then
    begin
      // stored in-order
      inc(fLast);
      if fLast = fCount then
        InternalGrow;
    end
    else
    begin
      inc(fLast);
      if fLast = fFirst then
      begin
        // collision -> arrange
        fValues.AddArray(fValueVar, 0, fLast); // move 0..fLast to the end
        fLast := fCount;
        InternalGrow;
      end;
    end;
    fValues.ItemCopyFrom(@aValue, fLast);
    if (fWaitPopCounter <> 0) and   // some waiters to wake
       (fWaitPopSequence <> 0) then // OS futex available
    begin
      inc(fWaitPopSequence);
      if fWaitPopSequence = 0 then
        inc(fWaitPopSequence); // paranoid 32-bit overflow
      wake := true;
    end;
  finally
    fSafe.WriteUnLock;
  end;
  if wake then
    OsWakeOnValue(@fWaitPopSequence); // outside of WriteLock
end;

procedure TSynQueue.InternalGrow;
var
  cap: integer;
begin
  cap := fValues.Capacity;
  if fFirst > cap - fCount then
    // use leading space if worth it
    fLast := 0
  else
  // append at the end
  if fCount = cap then
    // reallocation needed
    fValues.Count := cap + cap shr 3 + 64
  else
    // fill trailing memory as much as possible
    fCount := cap;
end;

function TSynQueue.LockedNextPtr: pointer;
begin // slightly faster than TDynArray.ItemPtr()
  result := fValueVar + PtrUInt(fFirst) * PtrUInt(fValues.Info.Cache.ItemSize);
end;

function TSynQueue.Peek(out aValue): boolean;
begin
  if (self <> nil) and
     (fFirst >= 0) then
  begin
    fSafe.ReadOnlyLock;
    {$ifdef HASFASTTRYFINALLY}
    try
    {$else}
    begin
    {$endif HASFASTTRYFINALLY}
      result := fFirst >= 0;
      if result then
        fValues.ItemCopyAt(fFirst, @aValue);
    {$ifdef HASFASTTRYFINALLY}
    finally
    {$endif HASFASTTRYFINALLY}
      fSafe.ReadOnlyUnLock;
    end;
  end
  else
    result := false;
end;

function TSynQueue.PeekCompare(aAnother: pointer; aCompare: TDynArraySortCompare): integer;
begin
  result := 0;
  if self = nil then
    exit;
  result := 1;
  if aAnother = nil then
    exit; // aCompare(fFirst, aAnother = nil) = +1
  result := -1;
  if fFirst < 0 then
    exit; // aCompare(fFirst = nil, aAnother) = -1
  if not Assigned(aCompare) then
    aCompare := fValues.Compare;
  if not Assigned(aCompare) then
    aCompare := @SortDynArrayByte;
  fSafe.ReadOnlyLock;
  {$ifdef HASFASTTRYFINALLY}
  try
  {$else}
  begin
  {$endif HASFASTTRYFINALLY}
    if fFirst >= 0 then
      result := aCompare(LockedNextPtr^, aAnother^);
  {$ifdef HASFASTTRYFINALLY}
  finally
  {$endif HASFASTTRYFINALLY}
    fSafe.ReadOnlyUnLock;
  end;
end;

procedure TSynQueue.InternalPop(aValue: pointer);
begin
  // caller should have made fSafe.WriteLock + ensured fFirst >= 0
  fValues.ItemMoveTo(fFirst, aValue);
  if fFirst = fLast then
  begin
    fFirst := -1; // reset whole store (keeping current capacity)
    fLast := -2;
  end
  else
  begin
    inc(fFirst);
    if fFirst = fCount then
      // will retrieve from leading items
      fFirst := 0;
  end;
end;

function TSynQueue.Pop(out aValue): boolean;
begin
  result := false;
  if (self = nil) or
     (fFirst < 0) then
    exit;
  fSafe.WriteLock;
  {$ifdef HASFASTTRYFINALLY}
  try
  {$else}
  begin
  {$endif HASFASTTRYFINALLY}
    if fFirst >= 0 then
    begin
      InternalPop(@aValue);
      result := true;
    end;
  {$ifdef HASFASTTRYFINALLY}
  finally
  {$endif HASFASTTRYFINALLY}
    fSafe.WriteUnLock;
  end;
end;

function TSynQueue.PopEquals(aAnother: pointer; out aValue;
  aCompare: TDynArraySortCompare): boolean;
begin
  result := false;
  if (self = nil) or
     (fFirst < 0) or
     (aAnother = nil) then
    exit;
  if not Assigned(aCompare) then
    aCompare := fValues.Compare;
  if not Assigned(aCompare) then
    exit;
  fSafe.ReadOnlyLock; // since we have to compare again, ReadOnlyLock is enough
  {$ifdef HASFASTTRYFINALLY}
  try
  {$else}
  begin
  {$endif HASFASTTRYFINALLY}
    result := (fFirst >= 0) and
              (aCompare(LockedNextPtr^, aAnother^) = 0);
  {$ifdef HASFASTTRYFINALLY}
  finally
  {$endif HASFASTTRYFINALLY}
    fSafe.ReadOnlyUnLock;
  end;
  if not result then
    exit;
  fSafe.WriteLock; // upgrade to write, but need to compare again
  try
    result := (fFirst >= 0) and
              (aCompare(LockedNextPtr^, aAnother^) = 0);
    if result then
      InternalPop(@aValue);
  finally
    fSafe.WriteUnLock;
  end;
end;

function FoundInQueue(p, v: PAnsiChar; cmp: TDynArraySortCompare; i, n, s: PtrUInt): boolean;
begin
  if n > 0 then
  begin
    result := true;
    inc(p, i * s);
    repeat
      if cmp(p^, v^) = 0 then
        exit;
      inc(p, s);
      dec(n);
    until n = 0;
  end;
  result := false;
end;

function TSynQueue.Contains(aAnother: pointer; aCompare: TDynArraySortCompare): boolean;
begin
  result := false;
  if fFirst < 0 then
    exit;
  if not Assigned(aCompare) then
    aCompare := fValues.Compare;
  if not Assigned(aCompare) then
    exit;
  fSafe.ReadOnlyLock;
  try
    result := true;
    if fFirst >= 0 then
      if fFirst <= fLast then
      begin
        if FoundInQueue(fValueVar, aAnother, aCompare,
             fFirst, fLast - fFirst + 1, fValues.Info.Cache.ItemSize) then
          exit;
      end
      else if FoundInQueue(fValueVar, aAnother, aCompare,
                fFirst, fCount - fFirst, fValues.Info.Cache.ItemSize) or
              FoundInQueue(fValueVar, aAnother, aCompare,
                0, fLast + 1, fValues.Info.Cache.ItemSize) then
          exit;
      result := false;
  finally
    fSafe.ReadOnlyUnLock;
  end;
end;

function TSynQueue.InternalDestroying(incPopCounter: integer): boolean;
begin
  fSafe.WriteLock;
  try
    result := wpfDestroying in fWaitPopFlags;
    if (incPopCounter < 0) or // always unregister
       not result then        // but not register if destroying
      inc(fWaitPopCounter, incPopCounter);
  finally
    fSafe.WriteUnLock;
  end;
end;

type
  TSynQueueWaitState = record
    queue: TSynQueue;
    onidle: TThreadMethod;
    starttix, endtix, nowtix: Int64;
    seq: cardinal;
  end;

function InternalWaitDone(var state: TSynQueueWaitState): boolean;
begin
  result := true;
  state.nowtix := mormot.core.os.GetTickCount64;
  if (wpfDestroying in state.queue.fWaitPopFlags) or
     (state.nowtix > state.endtix) then
    exit;
  if Assigned(state.onidle) then
  begin
    SleepHiRes(1); // SleepStep() may wait up to 250 ms which is not responsive
    state.onidle;  // e.g. Application.ProcessMessages
  end
  else if state.seq <> 0 then  // we can use the fast OS futex
    OsWaitOnValue(@state.queue.fWaitPopSequence, state.seq,
      cardinal(state.endtix - state.nowtix))
  else
    SleepStep(state.starttix); // regular cross-platform spinning
  result := (wpfDestroying in state.queue.fWaitPopFlags) or // no need to lock
            (mormot.core.os.GetTickCount64 > state.endtix); // always timeout
end;

function TSynQueue.WaitPop(aTimeoutMS: integer; const aWhenIdle: TThreadMethod;
  out aValue; aCompared: pointer; aCompare: TDynArraySortCompare): boolean;
var
  state: TSynQueueWaitState;
begin
  result := false;
  if not InternalDestroying(+1) then
  try
    state.queue := self;
    state.onidle := aWhenIdle;
    state.starttix := mormot.core.os.GetTickCount64;
    state.endtix := state.starttix + aTimeoutMS;
    if Assigned(aCompared) then
    begin
      state.seq := 0; // no futex
      repeat
        result := PopEquals(aCompared, aValue, aCompare);
      until result or
            InternalWaitDone(state)
    end
    else
      repeat
        state.seq := fWaitPopSequence; // should be captured before the Pop()
        result := Pop(aValue);
      until result or
            InternalWaitDone(state);
  finally
    InternalDestroying(-1);
  end;
end;

function TSynQueue.WaitPeekLocked(aTimeoutMS: integer;
  const aWhenIdle: TThreadMethod): pointer;
var
  state: TSynQueueWaitState;
begin
  result := nil;
  if not InternalDestroying(+1) then
  try
    state.queue := self;
    state.onidle := aWhenIdle;
    state.starttix := mormot.core.os.GetTickCount64;
    state.endtix := state.starttix + aTimeoutMS;
    state.seq := 0; // Peek() is not true waiter -> no futex
    repeat
      if fFirst >= 0 then
      begin
        fSafe.ReadWriteLock;
        try
          if fFirst >= 0 then
            result := LockedNextPtr;
        finally
          if result = nil then
            fSafe.ReadWriteUnLock;
        end;
      end;
    until (result <> nil) or // keep ReadWriteLock if found
          InternalWaitDone(state);
  finally
    InternalDestroying(-1);
  end;
end;

procedure TSynQueue.WaitPopFinalize(aTimeoutMS: integer);
var
  starttix, endtix: Int64; // never wait forever
begin
  fSafe.WriteLock;
  try
    include(fWaitPopFlags, wpfDestroying);
    if fWaitPopCounter = 0 then
      exit;
    if fWaitPopSequence <> 0 then
      inc(fWaitPopSequence); // force trigger all waiters
  finally
    fSafe.WriteUnLock;
  end;
  if fWaitPopSequence <> 0 then
    OsWakeAllOnValue(@fWaitPopSequence);
  starttix := mormot.core.os.GetTickCount64;
  endtix := starttix + aTimeoutMS;
  repeat
    SleepStep(starttix);
  until (mormot.core.os.GetTickCount64 > endtix) or
        (Waiters = 0);
end;

function TSynQueue.WaitPopReset: boolean;
begin
  fSafe.WriteLock;
  try
    result := (wpfDestroying in fWaitPopFlags) and
              (fWaitPopCounter = 0);
    if result then
      exclude(fWaitPopFlags, wpfDestroying);
  finally
    fSafe.WriteUnLock;
  end;
end;

procedure TSynQueue.Save(out aDynArrayValues; aDynArray: PDynArray);
var
  n: integer;
  DA: TDynArray;
begin
  DA.Init(fValues.Info.Info, aDynArrayValues, @n);
  fSafe.ReadOnlyLock;
  try
    DA.Capacity := ReadOnlyLockedCount; // pre-allocate whole array
    if fFirst >= 0 then
      if fFirst <= fLast then
        DA.AddArray(fValueVar, fFirst, fLast - fFirst + 1)
      else
      begin
        DA.AddArray(fValueVar, fFirst, fCount - fFirst);
        DA.AddArray(fValueVar, 0, fLast + 1);
      end;
  finally
    fSafe.ReadOnlyUnLock;
  end;
  if aDynArray <> nil then
    aDynArray^.Init(fValues.Info.Info, aDynArrayValues);
end;

procedure TSynQueue.LoadFromReader;
var
  n, siz: integer;
begin
  fSafe.WriteLock;
  try
    Clear;
    inherited LoadFromReader;
    n := fReader.VarUInt32;
    if n = 0 then
      exit;
    fFirst := 0;
    fLast := n - 1;
    fValues.Count := NextGrow(n); // allocate with some spare
    siz := fValues.Info.Cache.ItemSize * n;
    BinaryLoadSeveral(fValues.Value^, fReader^,
      fValues.Info.Cache.ItemInfoManaged, n, siz);
    if fWaitPopSequence <> 0 then
      fWaitPopSequence := 1; // reset to force trigger all waiters
  finally
    fSafe.WriteUnLock;
  end;
  if fWaitPopSequence <> 0 then
    OsWakeAllOnValue(@fWaitPopSequence);
end;

procedure TSynQueue.SaveToWriter(aWriter: TBufferWriter);
var
  n: integer;
  info: PRttiInfo;

  procedure WriteItems(start, stop: PtrInt);
  begin
    stop := stop - start + 1; // = count
    if stop > 0 then
      BinarySaveSeveral(fValues.ItemPtr(start), aWriter, info, stop,
        stop * fValues.Info.Cache.ItemSize);
  end;

begin
  fSafe.ReadOnlyLock;
  try
    inherited SaveToWriter(aWriter);
    n := ReadOnlyLockedCount;
    aWriter.WriteVarUInt32(n);
    if n = 0 then
      exit;
    info := fValues.Info.Cache.ItemInfoManaged;
    if fFirst <= fLast then
      WriteItems(fFirst, fLast)
    else
    begin
      WriteItems(fFirst, fCount - 1);
      WriteItems(0, fLast);
    end;
  finally
    fSafe.ReadOnlyUnLock;
  end;
end;


{ TPendingTaskList }

constructor TPendingTaskList.Create;
begin
  inherited Create;
  fTasks.DynArray.InitSpecific(TypeInfo(TPendingTaskListItemDynArray), fTask,
    ptInt64, @fTasks.Count); // sorted by Timestamp
end;

function TPendingTaskList.GetTimestamp: Int64;
begin
  result := mormot.core.os.GetTickCount64;
end;

procedure TPendingTaskList.AddTask(aMilliSecondsDelayFromNow: integer;
  const aTask: RawByteString);
var
  item: TPendingTaskListItem;
  ndx: integer;
begin
  item.Timestamp := GetTimestamp + aMilliSecondsDelayFromNow;
  item.Task := aTask;
  fTasks.Safe.WriteLock;
  try
    if fTasks.DynArray.FastLocateSorted(item, ndx) then
      inc(ndx); // always insert just after any existing timestamp
    fTasks.DynArray.FastAddSorted(ndx, item);
  finally
    fTasks.Safe.WriteUnLock;
  end;
end;

procedure TPendingTaskList.AddTasks(const aMilliSecondsDelays: array of integer;
  const aTasks: array of RawByteString);
var
  item: TPendingTaskListItem;
  i: PtrInt;
  ndx: integer;
begin
  if length(aTasks) <> length(aMilliSecondsDelays) then
    exit;
  item.Timestamp := GetTimestamp;
  fTasks.Safe.WriteLock;
  try
    for i := 0 to high(aTasks) do
    begin
      inc(item.Timestamp, aMilliSecondsDelays[i]); // delays between tasks
      item.Task := aTasks[i];
      if fTasks.DynArray.FastLocateSorted(item, ndx) then
        inc(ndx); // always insert just after any existing timestamp
      fTasks.DynArray.FastAddSorted(ndx, item);
    end;
  finally
    fTasks.Safe.WriteUnLock;
  end;
end;

function TPendingTaskList.GetCount: integer;
begin
  if self = nil then
    result := 0
  else
    result := fTasks.Count;
end;

function TPendingTaskList.NextPendingTask: RawByteString;
var
  tix: Int64;
begin
  FastAssignNew(result);
  if (self = nil) or
     (fTasks.Count = 0) then
    exit;
  tix := GetTimestamp;
  fTasks.Safe.WriteLock;
  try
    if fTasks.Count > 0 then
      if tix >= fTask[0].Timestamp then
      begin
        result := fTask[0].Task;
        fTasks.DynArray.FastDeleteSorted(0);
      end;
  finally
    fTasks.Safe.WriteUnLock;
  end;
end;

procedure TPendingTaskList.Clear;
begin
  if (self = nil) or
     (fTasks.Count = 0) then
    exit;
  fTasks.Safe.WriteLock;
  try
    fTasks.DynArray.Clear;
  finally
    fTasks.Safe.WriteUnLock;
  end;
end;


{ ************ Thread-Safe ILockedDocVariant Storage }

{ TLockedDocVariant }

constructor TLockedDocVariant.Create;
begin
  fValue.InitFast;
end;

constructor TLockedDocVariant.Create(options: TDocVariantModel);
begin
  fValue.Init(options);
end;

constructor TLockedDocVariant.Create(options: TDocVariantOptions);
begin
  fValue.Init(options);
end;

function TLockedDocVariant.Exists(const Name: RawUtf8;
  out Value: Variant): boolean;
var
  i: PtrInt;
begin
  fSafe.ReadOnlyLock;
  try
    i := fValue.GetValueIndex(Name);
    if i < 0 then
      result := false
    else
    begin
      Value := fValue.Values[i];
      result := true;
    end;
  finally
    fSafe.ReadOnlyUnLock;
  end;
end;

function TLockedDocVariant.ExistsOrLock(const Name: RawUtf8;
  out Value: Variant): boolean;
var
  i: PtrInt;
begin
  result := true;
  fSafe.ReadWriteLock; // upgradable
  try
    i := fValue.GetValueIndex(Name);
    if i < 0 then
      result := false
    else
      Value := fValue.Values[i];
  finally
    if result then
      fSafe.ReadWriteUnLock
    else
      fSafe.WriteLock; // upgrade for ReplaceAndUnlock()
  end;
end;

procedure TLockedDocVariant.ReplaceAndUnlock(
  const Name: RawUtf8; const Value: Variant; out LocalValue: Variant);
begin
  // caller made fSafe.WriteLock
  try
    fValue.AddOrUpdateValue(Name, Value); // = locked SetValue()
    LocalValue := Value;
  finally
    fSafe.WriteUnlock;
    fSafe.ReadWriteUnLock; // need both
  end;
end;

function TLockedDocVariant.AddExistingPropOrLock(const Name: RawUtf8;
  var Obj: variant): boolean;
var
  i: PtrInt;
begin
  result := true;
  fSafe.ReadWriteLock; // upgradable
  try
    i := fValue.GetValueIndex(Name);
    if i < 0 then
      result := false // Name is not yet existing
    else
      _ObjAddProps([Name, fValue.Values[i]], Obj);
  finally
    if result then
      fSafe.ReadWriteUnLock
    else
      fSafe.WriteLock; // upgrade for AddNewPropAndUnlock()
  end;
end;

procedure TLockedDocVariant.AddNewPropAndUnlock(const Name: RawUtf8;
  const Value: variant; var Obj: variant);
begin
  // caller made fSafe.WriteLock
  try
    fValue.AddOrUpdateValue(Name, Value); // = locked SetValue()
    _ObjAddProps([Name, Value], Obj);
  finally
    fSafe.WriteUnlock;
    fSafe.ReadWriteUnLock; // need both
  end;
end;

procedure TLockedDocVariant.UnLock;
begin
  if not fSafe.IsLocked then
    ESynThread.RaiseU('Unexpected TLockedDocVariant.UnLock');
  fSafe.WriteUnlock;
  fSafe.ReadWriteUnLock; // need both
end;

function TLockedDocVariant.AddExistingProp(const Name: RawUtf8;
  var Obj: variant): boolean;
var
  i: PtrInt;
begin
  result := true;
  fSafe.ReadOnlyLock;
  try
    i := fValue.GetValueIndex(Name);
    if i < 0 then
      result := false
    else
      _ObjAddProps([Name, fValue.Values[i]], Obj);
  finally
    fSafe.ReadOnlyUnLock;
  end;
end;

procedure TLockedDocVariant.AddNewProp(const Name: RawUtf8;
  const Value: variant; var Obj: variant);
begin
  fSafe.WriteLock;
  try
    fValue.AddOrUpdateValue(Name, Value); // = locked SetValue()
    _ObjAddProps([Name, Value], Obj);
  finally
    fSafe.WriteUnlock;
  end;
end;

function TLockedDocVariant.GetValue(const Name: RawUtf8): Variant;
begin
  fSafe.ReadOnlyLock;
  try
    fValue.RetrieveValueOrRaiseException(pointer(Name), length(Name),
      fValue.IsCaseSensitive, result{%H-}, false);
  finally
    fSafe.ReadOnlyUnLock;
  end;
end;

procedure TLockedDocVariant.SetValue(const Name: RawUtf8;
  const Value: Variant);
begin
  fSafe.WriteLock;
  try
    fValue.AddOrUpdateValue(Name, Value);
  finally
    fSafe.WriteUnLock;
  end;
end;

procedure TLockedDocVariant.AddItem(const Value: variant);
begin
  fSafe.WriteLock;
  try
    fValue.AddItem(Value);
  finally
    fSafe.WriteUnLock;
  end;
end;

function TLockedDocVariant.Data: PDocVariantData;
begin
  result := @fValue;
end;

function TLockedDocVariant.Copy: variant;
begin
  VarClear(result{%H-});
  fSafe.ReadOnlyLock;
  try
    TDocVariantData(result).InitCopy(variant(fValue), JSON_FAST);
  finally
    fSafe.ReadOnlyUnLock;
  end;
end;

procedure TLockedDocVariant.Clear;
begin
  fSafe.WriteLock;
  try
    fValue.Reset;
  finally
    fSafe.WriteUnLock;
  end;
end;

function TLockedDocVariant.ToJson(Format: TTextWriterJsonFormat): RawUtf8;
var
  tmp: RawUtf8;
begin
  fSafe.ReadOnlyLock;
  try
    DocVariantType.ToJson(@fValue, tmp);
  finally
    fSafe.ReadOnlyUnLock;
  end;
  if Format <> jsonCompact then
    JsonBufferReformat(pointer(tmp), result, Format)
  else
    result := tmp;
end;

function TLockedDocVariant.Safe: PRWLock;
begin
  result := @fSafe;
end;



{ ************ Background Thread Processing }


{ TRestThreadAbstract }

{$ifndef HASTTHREADSTART}

procedure TThreadAbstract.Start;
begin
  Resume;
end;

{$endif HASTTHREADSTART}

{$ifndef HASTTHREADTERMINATESET}

procedure TThreadAbstract.Terminate;
begin
  inherited Terminate; // FTerminated := true
  TerminatedSet;
end;

procedure TThreadAbstract.TerminatedSet;
begin
end;

{$endif HASTTHREADTERMINATESET}

{$ifdef HASINLINE}
class function TThreadAbstract.GetTickCount64: Int64;
begin
  result := mormot.core.os.GetTickCount64;
end;
{$endif HASINLINE}

class procedure TThreadAbstract.OnThreadEnded(Sender: TThreadAbstract);
begin
  TSynLog.NotifyThreadEnded;
end;

procedure TThreadAbstract.DoTerminate;
begin
  try
    try
      inherited DoTerminate; // Synchronize() over OnTerminate property
    finally
      {$ifndef HASTTHREADFINISHED}
      fFinished := true; // set Delphi 7/2007 missing flag
      {$endif HASTTHREADFINISHED}
      TSynLog.NotifyThreadEnded; // eventual call at the very end of the thread
    end;
  except
    // never propagate any exception to the main ThreadProc()
  end;
end;

{$ifdef FPCPOSIX}
destructor TThreadAbstract.Destroy;
var
  endtix: Int64;
begin
  // avoid the 100 ms WaitFor in TThread.SysDestroy of FPC unix RTL
  if not Suspended and
     not Finished and
     (GetCurrentThreadId = MainThreadID) then
  begin
    Terminate;
    endtix := mormot.core.os.GetTickCount64 + 100; // never wait forever
    repeat
      CheckSynchronize(0);
      SleepHiRes(0); // fpnanosleep 10us
    until Finished or
          (mormot.core.os.GetTickCount64 > endtix);
  end;
  inherited Destroy;
end;
{$endif FPCPOSIX}


{ TSynBackgroundThreadAbstract }

constructor TSynBackgroundThreadAbstract.Create(const aThreadName: RawUtf8;
  const OnBeforeExecute: TOnNotifyThread; const OnAfterExecute: TOnNotifyThread;
  CreateSuspended: boolean);
begin
  fProcessEvent := TSynEvent.Create;
  fThreadName := aThreadName;
  fOnBeforeExecute := OnBeforeExecute;
  fOnAfterExecute := OnAfterExecute;
  inherited Create(CreateSuspended
    {$ifdef FPC}, 512 * 1024{$endif}); // StackSize=512KB (instead of FPC 4MB)
end;

procedure TSynBackgroundThreadAbstract.TerminatedSet;
begin
  fProcessEvent.SetEvent; // ExecuteLoop should handle Terminated flag
end;

procedure TSynBackgroundThreadAbstract.WaitForNotExecuting(maxMS: integer);
var
  endtix: Int64;
begin
  if fExecute = exRun then
  begin
    endtix := mormot.core.os.GetTickCount64 + maxMS;
    repeat
      SleepHiRes(1); // wait for Execute to finish
    until (fExecute <> exRun) or
          (mormot.core.os.GetTickCount64 >= endtix);
  end;
end;

function TSynBackgroundThreadAbstract.SleepOrTerminated(MS: cardinal): boolean;
begin
  result := SleepHiRes(MS, PBoolean(@Terminated)^);
end;

destructor TSynBackgroundThreadAbstract.Destroy;
begin
  if fExecute = exRun then
  begin
    Terminate;
    WaitForNotExecuting(100);
  end;
  inherited Destroy;
  FreeAndNilSafe(fProcessEvent);
end;

procedure TSynBackgroundThreadAbstract.SetExecuteLoopPause(dopause: boolean);
begin
  if Terminated or
     (dopause = fExecuteLoopPause) or
     (fExecute = exFinished) then
    exit;
  fExecuteLoopPause := dopause;
  fProcessEvent.SetEvent; // notify Execute main loop
end;

var
  thrd_num: integer;

procedure TSynBackgroundThreadAbstract.Execute;
begin
  try
    if fThreadName = '' then
      SetCurrentThreadName('%(%)', [self, InterlockedIncrement(thrd_num)])
    else
      SetCurrentThreadName('%', [fThreadName]);
    if Assigned(fOnBeforeExecute) then
      fOnBeforeExecute(self);
    try
      fExecute := exRun;
      while not Terminated do
        if fExecuteLoopPause then
          fProcessEvent.WaitFor(100)
        else
          ExecuteLoop;
    finally
      if Assigned(fOnAfterExecute) then
        fOnAfterExecute(self);
    end;
  finally
    fExecute := exFinished;
  end;
end;


{ TSynBackgroundThreadMethodAbstract }

constructor TSynBackgroundThreadMethodAbstract.Create(
  const aOnIdle: TOnIdleSynBackgroundThread; const aThreadName: RawUtf8;
  const OnBeforeExecute, OnAfterExecute: TOnNotifyThread);
begin
  fOnIdle := aOnIdle; // cross-platform may run Execute as soon as Create is called
  fCallerEvent := TSynEvent.Create;
  inherited Create(aThreadName, OnBeforeExecute, OnAfterExecute);
end;

destructor TSynBackgroundThreadMethodAbstract.Destroy;
var
  idle: boolean;
begin
  fPendingProcessLock.Lock;
  fStopping := true;
  SetExecuteLoopPause(false); // let an already accepted request complete
  fPendingProcessLock.UnLock;
  repeat
    fPendingProcessLock.Lock;
    idle := (fRunAndWaitCount = 0) and
            (fPendingProcessFlag = flagIdle); // also used by TSynParallelProcess
    if idle then
      fPendingProcessFlag := flagDestroying;
    fPendingProcessLock.UnLock;
    if idle then
      break;
    if GetCurrentThreadId = MainThreadID then
      CheckSynchronize(0);
    SleepHiRes(1);
  until false;
  Terminate; // wake the worker only after the accepted request has completed
  inherited Destroy; // join before releasing the caller event
  FreeAndNilSafe(fCallerEvent);
end;

function TSynBackgroundThreadMethodAbstract.GetPendingProcess:
  TSynBackgroundThreadProcessStep;
begin
  fPendingProcessLock.Lock;
  result := fPendingProcessFlag;
  fPendingProcessLock.UnLock;
end;

procedure TSynBackgroundThreadMethodAbstract.SetPendingProcess(
  State: TSynBackgroundThreadProcessStep);
begin
  fPendingProcessLock.Lock;
  fPendingProcessFlag := State;
  fPendingProcessLock.UnLock;
end;

procedure TSynBackgroundThreadMethodAbstract.ExecuteLoop;
var
  E: TObject;
begin
  fProcessEvent.WaitForEver;
  case GetPendingProcess of
    flagDestroying:
      begin
        fCallerEvent.SetEvent; // abort caller thread process
        Terminate; // forces Execute loop ending
        exit;
      end;
    flagStarted:
      if not Terminated then
        if fExecuteLoopPause then // pause -> try again later
          fProcessEvent.SetEvent
        else
        try
          fBackgroundException := nil;
          try
            if Assigned(fOnBeforeProcess) then
              fOnBeforeProcess(self);
            try
              Process;
            finally
              if Assigned(fOnAfterProcess) then
                fOnAfterProcess(self);
            end;
          except
            E := AcquireExceptionObject; // won't be released
            if E.InheritsFrom(Exception) then
              fBackgroundException := Exception(E)
            else
              ReleaseExceptionObject; // avoid leak (inlikely)
          end;
        finally
          SetPendingProcess(flagFinished);
          fCallerEvent.SetEvent;
        end;
  end;
end;

function TSynBackgroundThreadMethodAbstract.
  AcquireThread: TSynBackgroundThreadProcessStep;
begin
  fPendingProcessLock.Lock;
  if fStopping then
    result := flagDestroying
  else
    result := fPendingProcessFlag;
  if result = flagIdle then
  begin
    // we just acquired the thread! congrats!
    fPendingProcessFlag := flagStarted; // atomic set "started" flag
    fCallerThreadID := ThreadID;
  end;
  fPendingProcessLock.UnLock;
end;

function TSynBackgroundThreadMethodAbstract.OnIdleProcessNotify(
  var start: Int64): Int64;
begin
  result := mormot.core.os.GetTickCount64;
  if start = 0 then
    result := start;
  dec(result, start);
  if Assigned(fOnIdle) then
    fOnIdle(self, result);
end;

procedure TSynBackgroundThreadMethodAbstract.WaitForFinished(start: Int64;
  const onmainthreadidle: TNotifyEvent);
var
  E: Exception;
begin
  if (self = nil) or
     not (fPendingProcessFlag in [flagStarted, flagFinished]) then
    exit; // nothing to wait for
  try
    if Assigned(onmainthreadidle) then
      repeat
        fCallerEvent.WaitFor(100);
        if fPendingProcessFlag = flagFinished then
          break;
        onmainthreadidle(self)
      until false
    else
    {$ifdef OSWINDOWS} // do process the OnIdle only if UI
    if Assigned(fOnIdle) then
      repeat
        fCallerEvent.WaitFor(100);
        if fPendingProcessFlag = flagFinished then
          break;
        OnIdleProcessNotify(start);
      until false
    else
    {$endif OSWINDOWS}
      // loop to ignore any (spurious) wake-up until the process is actually done
      // - e.g. Delphi POSIX TEvent does not filter pthread_cond spurious wakeups
      repeat
        fCallerEvent.WaitForEver;
      until fPendingProcessFlag <> flagStarted;
    if fPendingProcessFlag <> flagFinished then
      ESynThread.RaiseUtf8('%.WaitForFinished: flag=% exec=% terminated=%',
        [self, ord(fPendingProcessFlag), ord(fExecute), ord(Terminated)]);
    if fBackgroundException <> nil then
    begin
      E := fBackgroundException;
      fBackgroundException := nil;
      raise E; // raise background exception in the calling scope
    end;
  finally
    fParam := nil;
    fCallerThreadID := TThreadID(0);
    FreeAndNilSafe(fBackgroundException);
    SetPendingProcess(flagIdle);
    if Assigned(fOnIdle) then
      fOnIdle(self, -1); // notify finished
  end;
end;

function TSynBackgroundThreadMethodAbstract.RunAndWait(OpaqueParam: pointer): boolean;
var
  start: Int64;
  ms: integer;
  ThreadID: TThreadID;
begin
  result := false;
  if self = nil then
    exit;
  fPendingProcessLock.Lock;
  if fStopping then
  begin
    fPendingProcessLock.UnLock;
    exit;
  end;
  inc(fRunAndWaitCount);
  fPendingProcessLock.UnLock;
  try
    ThreadID := GetCurrentThreadId;
    if ThreadID = fCallerThreadID then
      // avoid endless loop when waiting in same thread (e.g. UI + OnIdle)
      exit;
    // 1. wait for any previous request to be finished (should not happen often)
    if Assigned(fOnIdle) then
      fOnIdle(self, 0); // notify started
    ms := 0;
    start := 0;
    while true do
      case AcquireThread of
        flagDestroying:
          exit;
        flagIdle:
          break; // we acquired the background thread
      else
        begin
          SleepHiRes(ms);
          ms := ms xor 1; // 0,1,0,1,0,1... SleepDelay() does not scale here
          if ms = 0 then
            OnIdleProcessNotify(start);
        end;
      end;
    // 2. process execution in the background thread
    fParam := OpaqueParam;
    fProcessEvent.SetEvent; // notify background thread for next pending process
    WaitForFinished(start, nil); // wait for flagFinished, then set flagIdle
    result := true;
  finally
    fPendingProcessLock.Lock;
    dec(fRunAndWaitCount);
    fPendingProcessLock.UnLock; // last access to self, including OnIdle callbacks
  end;
end;

function TSynBackgroundThreadMethodAbstract.GetOnIdleBackgroundThreadActive: boolean;
begin
  result := (self <> nil) and
            Assigned(fOnIdle) and
            (fPendingProcessFlag <> flagIdle);
end;


{ TSynBackgroundThreadEvent }

constructor TSynBackgroundThreadEvent.Create(
  const aOnProcess: TOnProcessSynBackgroundThread;
  const aOnIdle: TOnIdleSynBackgroundThread; const aThreadName: RawUtf8);
begin
  inherited Create(aOnIdle, aThreadName);
  fOnProcess := aOnProcess;
end;

procedure TSynBackgroundThreadEvent.Process;
begin
  if not Assigned(fOnProcess) then
    ESynThread.RaiseUtf8('Invalid %.RunAndWait() call', [self]);
  fOnProcess(self, fParam);
end;


{ TSynBackgroundThreadMethod }

procedure TSynBackgroundThreadMethod.Process;
var
  Method: ^TThreadMethod;
begin
  if fParam = nil then
    ESynThread.RaiseUtf8('Invalid %.RunAndWait() call', [self]);
  Method := fParam;
  Method^();
end;

procedure TSynBackgroundThreadMethod.RunAndWait(Method: TThreadMethod);
var
  Met: TMethod absolute Method;
begin
  inherited RunAndWait(@Met);
end;


{ TSynBackgroundThreadProcedure }

constructor TSynBackgroundThreadProcedure.Create(
  aOnProcess: TOnProcessSynBackgroundThreadProc;
  const aOnIdle: TOnIdleSynBackgroundThread; const aThreadName: RawUtf8);
begin
  inherited Create(aOnIdle, aThreadName);
  fOnProcess := aOnProcess;
end;

procedure TSynBackgroundThreadProcedure.Process;
begin
  if not Assigned(fOnProcess) then
    ESynThread.RaiseUtf8('Invalid %.RunAndWait() call', [self]);
  fOnProcess(fParam);
end;


{ TSynBackgroundThreadProcess }

constructor TSynBackgroundThreadProcess.Create(const aThreadName: RawUtf8;
  const aOnProcess: TOnSynBackgroundThreadProcess; aOnProcessMS: cardinal;
  const aOnBeforeExecute, aOnAfterExecute: TOnNotifyThread;
  aStats: TSynMonitorClass; CreateSuspended: boolean);
begin
  if not Assigned(aOnProcess) then
    ESynThread.RaiseUtf8('%.Create(aOnProcess=nil)', [self]);
  if aStats <> nil then
    fStats := aStats.Create(aThreadName);
  fOnProcess := aOnProcess;
  fOnProcessMS := aOnProcessMS;
  if fOnProcessMS = 0 then
    fOnProcessMS := INFINITE; // wait until ProcessEvent.SetEvent or Terminated
  inherited Create(aThreadName, aOnBeforeExecute, aOnAfterExecute, CreateSuspended);
end;

destructor TSynBackgroundThreadProcess.Destroy;
begin
  if fExecute = exRun then
  begin
    Terminate;
    fProcessEvent.SetEvent;     // release WaitFor() ASAP
    WaitForNotExecuting(10000); // expect the background task to be finished
  end;
  inherited Destroy;
  fStats.Free;
end;

procedure TSynBackgroundThreadProcess.ExecuteLoop;
begin
  fProcessEvent.WaitFor(fOnProcessMS);
  if Terminated then
    exit;
  if fExecuteLoopPause then // pause -> try again later
    fProcessEvent.SetEvent
  else
  try
    if fStats <> nil then
      fStats.ProcessStartTask;
    try
      fOnProcess(self);
    finally
      if fStats <> nil then
        fStats.ProcessEnd;
    end;
  except
    on E: Exception do
    begin
      if fStats <> nil then
        fStats.ProcessErrorRaised(E);
      if Assigned(fOnException) then
        fOnException(E);
    end;
  end;
end;


{ TSynBackgroundQueue }

constructor TSynBackgroundQueue.Create(const aThreadName: RawUtf8;
  aArrayTypeInfo: PRttiInfo; aOnProcessMS: cardinal;
  const aOnProcess: TOnSynBackgroundQueueProcess; aThreadCount: integer;
  aOwner: TSynBackgroundQueue);
var
  i: PtrInt;
begin
  fOwner := aOwner;
  if fOwner <> nil then
    fQueue := fOwner.fQueue // single shared queue, owned by the main thread
  else
    fQueue := TSynQueue.Create(aArrayTypeInfo, aThreadName);
  fOnProcess := aOnProcess;
  fOnProcessMS := aOnProcessMS;
  SetLength(fExecuteLoopValue, fQueue.Values.ItemSize); // temp fQueue.Pop()
  if aThreadCount > 1 then
  begin
    if aOwner <> nil then // paranoid
      ESynThread.RaiseUtf8('%.Create with aThreadCount=% and aOwner=%',
        [self, aThreadCount, aOwner]);
    ThreadCountAdjust(aThreadCount); // e.g. WinARM PRISM
    inherited Create(Join(['1', aThreadName]));
    SetLength(fSubThreads, aThreadCount - 1);
    for i := 0 to aThreadCount - 2 do
      fSubThreads[i] := TSynBackgroundQueue.Create(Make([i + 2, aThreadName]),
        aArrayTypeInfo, aOnProcessMS, aOnProcess, 1, {owner=}self);
  end
  else
    inherited Create(aThreadName);
end;

destructor TSynBackgroundQueue.Destroy;
begin
  inherited Destroy; // calls Terminate + WaitForNotExecuting()
  fQueue.Values.ItemClear(pointer(fExecuteLoopValue)); // eventual cleaning
  if fOwner = nil then
    fQueue.Free; // owned by the main thread
  fQueue := nil;
end;

procedure TSynBackgroundQueue.TerminatedSet;
var
  i: PtrInt;
begin
  if fSubThreads <> nil then    // propagate once
  begin
    for i := 0 to high(fSubThreads) do
      fSubThreads[i].Terminate; // trigger each ProcessEvent
    fSubThreads := nil;         // don't access any more to avoid GPF
  end;
  inherited TerminatedSet;
end;

procedure TSynBackgroundQueue.ExecuteLoop;
var
  tix32: cardinal;
begin
  // follow the proper execution period
  fProcessEvent.WaitFor(fOnProcessMS);
  if Terminated or
     not Assigned(fOnProcess) then
    exit;
  // process all pending events
  if fQueue.Pending then
  begin
    fProcessing := true;
    while fQueue.Pop(pointer(fExecuteLoopValue)^) do // next pending event
      try
        if not fOnProcess(self, pointer(fExecuteLoopValue)) or
           Terminated then
          break; // callback=false -> don't Pop() any more until next loop
      except
        break;   // wait a little bit before retry
      end;
    fProcessing := false;
  end;
  // process OnIdle optional callback
  if Terminated or
     not Assigned(fOnIdle) then
    exit;
  tix32 := GetTickSec;
  if tix32 = fLastIdleTix32 then // at most once per second - may be less often
    exit;
  fLastIdleTix32 := tix32;
  fOnIdle(self, tix32);
end;

procedure TSynBackgroundQueue.EnQueue(Event: pointer; ExecuteNow: boolean);
begin
  fQueue.Push(Event^);
  if ExecuteNow then
    fProcessEvent.SetEvent;
end;

procedure TSynBackgroundQueue.DelayProcess(MaxDelay: cardinal);
var
  ms: cardinal;
begin
  if self = nil then
    exit;
  ms := fOnProcessMS;
  inc(ms, ms shl 2);    // increase by 25% each time
  if ms > MaxDelay then
    ms := MaxDelay;     // branchless cmovc on FPC
  if ms <> fOnProcessMS then
    SetOnProcessMS(ms); // replicate to all sub-threads sibblings if needed
end;

function TSynBackgroundQueue.Pending: boolean;
begin
  result := (self <> nil) and
            (fQueue.Pending);
end;

procedure TSynBackgroundQueue.SetOnProcess(const Event: TOnSynBackgroundQueueProcess);
var
  i: PtrInt;
  main: TSynBackgroundQueue;
begin
  main := fOwner;
  if main = nil then
    main := self;
  main.fOnProcess := Event;
  for i := 0 to length(main.fSubThreads) - 1 do
    main.fSubThreads[i].fOnProcess := Event;
end;

procedure TSynBackgroundQueue.SetOnProcessMS(ms: cardinal);
var
  i: PtrInt;
  main: TSynBackgroundQueue;
begin
  main := fOwner;
  if main = nil then
    main := self;
  main.fOnProcessMS := ms;
  for i := 0 to length(main.fSubThreads) - 1 do
    main.fSubThreads[i].fOnProcessMS := ms;
end;


{$ifdef HASGENERICS}

{ TBackgroundQueue<T> }

constructor TBackgroundQueue<TEvent>.Create(const aThreadName: RawUtf8;
  aOnProcessMS: cardinal; const aOnProcess: TOnProcess; aThreadCount: integer);
begin
  inherited Create(aThreadName, TypeInfo(TArray<TEvent>), aOnProcessMS,
    TOnSynBackgroundQueueProcess(aOnProcess), aThreadCount);
end;

procedure TBackgroundQueue<TEvent>.Add(const Event: TEvent; ExecuteNow: boolean);
begin
  EnQueue(@Event, ExecuteNow);
end;

function TBackgroundQueue<TEvent>.Save: TArray<TEvent>;
begin
  fQueue.Save(result);
end;

{$endif HASGENERICS}


{ TSynBackgroundTimer }

constructor TSynBackgroundTimer.Create(const aThreadName: RawUtf8;
  const aOnBeforeExecute, aOnAfterExecute: TOnNotifyThread;
  aStats: TSynMonitorClass; aLogClass: TSynLogClass);
begin
  fTasks.Init(TypeInfo(TSynBackgroundTimerTasks), fTask, @fTaskCount);
  inherited Create(
    aThreadName, EverySecond, 1000, aOnBeforeExecute, aOnAfterExecute, aStats);
end;

destructor TSynBackgroundTimer.Destroy;
begin
  if (ProcessSystemUseTimer <> nil) and
     (ProcessSystemUseTimer^ = self) then
    ProcessSystemUseTimer^ := nil; // free ownership for another background timer
  inherited Destroy;
end;

procedure TSynBackgroundTimer.EverySecond(Sender: TSynBackgroundThreadProcess);
var
  tix: Int64;
  i: integer;
  t, todo: PSynBackgroundTimerTask;
begin
  if (fTask = nil) or
     Terminated then
    exit;
  tix := mormot.core.os.GetTickCount64; // retrieve once outside lock
  fProcessing := true;
  LockedInc32(@fProcessingCounter);
  try
    i := 0;
    todo := nil;
    fSafe.Lock; // very quick, just enough to copy to fTodo[]
    try
      t := pointer(fTask);
      while i < fTaskCount do
      begin
        if tix >= t^.NextTix then
        begin
          // threadsafe move of this triggerred task into our local todo list
          if todo = nil then
          begin
            if length(fTodo) < fTaskCount then // no need to resize often
              SetLength(fTodo, NextGrow(fTaskCount));
            todo := pointer(fTodo);
          end;
          todo^ := t^;
          inc(todo);
          if t^.MilliSecs < 0 then
          begin
            // Secs=-1 from ExecuteOnce() -> delete
            fTasks.Delete(i); // is likely to be the last -> no move
            t := @fTask[i];   // t may have moved to another location
            continue;         // no inc(i)
          end;
          // schedule for next occurence - should match Enable() logic below
          t^.NextTix := tix + t^.MilliSecs;
          t^.Msg := nil;
          t^.MsgCount := 0; // reset
        end;
        inc(i);
        inc(t);
      end;
    finally
      fSafe.UnLock;
    end;
    if todo = nil then
      exit;
    // execute the pending tasks out of the main fSafe lock
    t := pointer(fTodo);
    repeat
      if t^.MsgCount <> 0 then
      begin
        for i := 0 to t^.MsgCount - 1 do
          try
            t^.OnProcess(self, t^.Msg[i]);
          except // any exception is just ignored
          end;
        t^.Msg := nil; // release memory ASAP
      end
      else
        try
          t^.OnProcess(self, '');
        except
        end;
      inc(t);
    until t = todo;
  finally
    fProcessing := InterlockedDecrement(fProcessingCounter) <> 0;
  end;
end;

function TSynBackgroundTimer.Find(const aProcess: TMethod): PSynBackgroundTimerTask;
var
  n: integer;
begin
  // caller should have made fTasks.Safe.*Lock
  n := fTaskCount;
  if (n > 0) and
     Assigned(aProcess.Code) then
  begin
    result := pointer(fTask);
    repeat
      if (TMethod(result^.OnProcess).Code = aProcess.Code) and
         (TMethod(result^.OnProcess).Data = aProcess.Data) then
        exit;
      inc(result);
      dec(n);
    until n = 0;
  end;
  result := nil;
end;

const
  TIXPRECISION = 32; // GetTickCount64 resolution (for aOnProcessSecs=1)
  NO_MSG: RawUtf8 = '-nomsg-'; // hidden place holder for ExecuteNow()

procedure TSynBackgroundTimer.Enable(
  const aOnProcess: TOnSynBackgroundTimerProcess; aOnProcessSecs: integer);
var
  new: TSynBackgroundTimerTask;
  found: PSynBackgroundTimerTask;
begin
  if (self = nil) or
     Terminated or
     (not Assigned(aOnProcess)) then
    exit;
  if aOnProcessSecs = 0 then
  begin
    Disable(aOnProcess);
    exit;
  end;
  new.MsgCount  := 0;
  new.OnProcess := aOnProcess;
  new.MilliSecs := aOnProcessSecs * 1000 - TIXPRECISION; // may be -1032 from -1
  new.NextTix   := mormot.core.os.GetTickCount64 + new.MilliSecs;
  fSafe.Lock;
  try
    found := Find(TMethod(aOnProcess));
    if found <> nil then
      found^ := new
    else
      fTasks.Add(new);
  finally
    fSafe.UnLock;
  end;
end;

procedure TSynBackgroundTimer.WaitUntilNotProcessing(timeoutsecs: integer);
begin
  SleepHiRes(timeoutsecs * MilliSecsPerSec, fProcessing, {terminatedvalue=}false);
end;

function TSynBackgroundTimer.ExecuteNow(
  const aOnProcess: TOnSynBackgroundTimerProcess): boolean;
begin
  result := Add(aOnProcess, NO_MSG, true);
end;

function TSynBackgroundTimer.ExecuteOnce(
  const aOnProcess: TOnSynBackgroundTimerProcess): boolean;
begin
  result := Assigned(aOnProcess) and
            Assigned(self);
  if not result then
    exit;
  Enable(aOnProcess, {Secs=}-1);
  Add(aOnProcess, 'Once', true);
end;

function TSynBackgroundTimer.EnQueue(
  const aOnProcess: TOnSynBackgroundTimerProcess;
  const aMsg: RawUtf8; aExecuteNow: boolean): boolean;
begin
  result := Add(aOnProcess, aMsg, aExecuteNow);
end;

function TSynBackgroundTimer.EnQueue(
  const aOnProcess: TOnSynBackgroundTimerProcess; const aMsgFmt: RawUtf8;
  const Args: array of const; aExecuteNow: boolean): boolean;
var
  txt: RawUtf8;
begin
  FormatUtf8(aMsgFmt, Args, txt);
  result := Add(aOnProcess, txt, aExecuteNow);
end;

function TSynBackgroundTimer.Add(
  const aOnProcess: TOnSynBackgroundTimerProcess; const aMsg: RawUtf8;
  aExecuteNow: boolean): boolean;
var
  t: PSynBackgroundTimerTask;
begin
  result := false;
  if (self = nil) or
     Terminated then
    exit;
  fSafe.Lock;
  try
    t := Find(TMethod(aOnProcess));
    if t = nil then
      exit;
    if pointer(aMsg) <> pointer(NO_MSG) then // ExecuteNow() expects no Msg
      AddRawUtf8(t^.Msg, t^.MsgCount, aMsg);
    if aExecuteNow then
      t^.NextTix := 0;
    result := true;
  finally
    fSafe.UnLock;
  end;
  if aExecuteNow then
    fProcessEvent.SetEvent; // trigger outside of the lock to keep it short
end;

function TSynBackgroundTimer.DeQueue(
  const aOnProcess: TOnSynBackgroundTimerProcess; const aMsg: RawUtf8): boolean;
var
  t: PSynBackgroundTimerTask;
  i: integer;
begin
  result := false;
  if (self = nil) or
     Terminated then
    exit;
  fSafe.Lock;
  try
    t := Find(TMethod(aOnProcess));
    if t = nil then
      exit;
    i := FindRawUtf8(pointer(t^.Msg), aMsg, t^.MsgCount, {casesens=}true);
    result := DeleteRawUtf8(t^.Msg, t^.MsgCount, i);
  finally
    fSafe.UnLock;
  end;
end;

function TSynBackgroundTimer.Disable(
  const aOnProcess: TOnSynBackgroundTimerProcess): boolean;
var
  t: PSynBackgroundTimerTask;
begin
  result := false;
  if (self = nil) or
     Terminated then
    exit;
  fSafe.Lock;
  try
    t := Find(TMethod(aOnProcess));
    if t = nil then
      exit;
    fTasks.Delete((PtrUInt(t) - PtrUInt(fTask)) div SizeOf(t^));
    result := true;
  finally
    fSafe.UnLock;
  end;
end;



{ TBlockingProcess }

constructor TBlockingProcess.Create(aTimeOutMs: integer; aSafe: PSynLocker);
begin
  inherited Create; // TSynEvent.Create
  if aTimeOutMs <= 0 then
    fTimeOutMs := 3000
  else // never wait for ever
    fTimeOutMs := aTimeOutMs;
  fSafe := aSafe;
end;

constructor TBlockingProcess.Create(aTimeOutMs: integer);
begin
  fOwnedSafe := true;
  Create(aTimeOutMs, NewSynLocker);
end;

destructor TBlockingProcess.Destroy;
begin
  inherited Destroy; // TSynEvent
  if fOwnedSafe then
    fSafe^.DoneAndFreeMem;
end;

function TBlockingProcess.WaitFor: TBlockingEvent;
begin
  fSafe^.Lock;
  try
    result := fEvent;
    if fEvent in [evRaised, evTimeOut] then
      exit;
    fEvent := evWaiting;
  finally
    fSafe^.UnLock;
  end;
  inherited WaitFor(fTimeOutMs); // TSynEvent
  fSafe^.Lock;
  try
    if fEvent <> evRaised then
      fEvent := evTimeOut;
    result := fEvent;
  finally
    fSafe^.UnLock;
  end;
end;

function TBlockingProcess.WaitFor(TimeOutMS: integer): TBlockingEvent;
begin
  if TimeOutMS <= 0 then
    fTimeOutMs := 3000 // never wait for ever
  else
    fTimeOutMs := TimeOutMS;
  result := WaitFor;
end;

function TBlockingProcess.NotifyFinished(alreadyLocked: boolean): boolean;
begin
  result := false;
  if not alreadyLocked then
    fSafe^.Lock;
  try
    if fEvent in [evRaised, evTimeOut] then
      exit; // ignore if already notified
    fEvent := evRaised;
    result := true;
  finally
    fSafe^.UnLock;
  end;
  SetEvent; // notify caller to unlock "WaitFor" method outside of fSafe^.Lock
end;

procedure TBlockingProcess.ResetInternal;
begin
  ResetEvent; // non-blocking TSynEvent method
  fEvent := evNone;
end;

function TBlockingProcess.Reset: boolean;
begin
  fSafe^.Lock;
  try
    result := fEvent <> evWaiting;
    if result then
      ResetInternal;
  finally
    fSafe^.UnLock;
  end;
end;

procedure TBlockingProcess.Lock;
begin
  fSafe^.Lock;
end;

procedure TBlockingProcess.Unlock;
begin
  fSafe^.Unlock;
end;


{ TBlockingProcessPoolItem }

procedure TBlockingProcessPoolItem.ResetInternal;
begin
  inherited ResetInternal; // set fEvent := evNone
  fCall := 0;
end;


{ TBlockingProcessPool }

constructor TBlockingProcessPool.Create(aClass: TBlockingProcessPoolItemClass);
begin
  inherited Create; // may have been overriden
  if aClass = nil then
    fClass := TBlockingProcessPoolItem
  else
    fClass := aClass;
  fPool := TSynObjectListLightLocked.Create;
end;

const
  CALL_DESTROYING = -1;

destructor TBlockingProcessPool.Destroy;
var
  i: PtrInt;
  someWaiting: boolean;
begin
  fCallCounter := CALL_DESTROYING;
  someWaiting := false;
  fPool.Safe.WriteLock;
  try
    for i := 0 to fPool.Count - 1 do
      with TBlockingProcessPoolItem(fPool.List[i]) do
        if Event = evWaiting then
        begin
          SetEvent; // release WaitFor (with evTimeOut)
          someWaiting := true;
        end;
  finally
    fPool.Safe.WriteUnLock;
  end;
  if someWaiting then
    SleepHiRes(10); // propagate the pending evTimeOut to the WaitFor threads
  fPool.Free;
  inherited;
end;

function TBlockingProcessPool.NewProcess(aTimeOutMs: integer): TBlockingProcessPoolItem;
var
  i: integer;
  p: ^TBlockingProcessPoolItem;
begin
  result := nil;
  if fCallCounter = CALL_DESTROYING then
    exit;
  if aTimeOutMs <= 0 then
    aTimeOutMs := 3000; // never wait for ever
  fPool.Safe.WriteLock;
  try
    p := pointer(fPool.List);
    for i := 1 to fPool.Count do
      if p^.Call = 0 then
      begin
        result := p^; // found a non-used entry
        result.fTimeOutMs := aTimeOutMs;
        break;
      end
      else
        inc(p);
    if result = nil then
    begin
      result := fClass.Create(aTimeOutMs);
      fPool.Add(result);
    end;
    inc(fCallCounter); // 1,2,3,...
    result.fCall := fCallCounter;
  finally
    fPool.Safe.WriteUnLock;
  end;
end;

function TBlockingProcessPool.FromCall(call: TBlockingProcessPoolCall;
  locked: boolean): TBlockingProcessPoolItem;
var
  i: integer;
  p: ^TBlockingProcessPoolItem;
begin
  result := nil;
  if (fCallCounter = CALL_DESTROYING) or
     (call <= 0) then
    exit;
  fPool.Safe.ReadLock;
  p := pointer(fPool.List);
  for i := 1 to fPool.Count do
    if p^.Call = call then
    begin
      result := p^;
      fPool.Safe.ReadUnLock; // result.Lock may be blocking
      if locked then
        result.Lock;
      exit;
    end
    else
      inc(p);
  fPool.Safe.ReadUnLock;
end;


{ ************ Parallel Execution in a Thread Pool }

{ TSynParallelProcessThread }

procedure TSynParallelProcessThread.Start(
  const Method: TOnSynParallelProcess; IndexStart, IndexStop: integer);
begin
  fMethod := Method;
  fIndexStart := IndexStart;
  fIndexStop := IndexStop;
  fProcessEvent.SetEvent; // notify execution
end;

procedure TSynParallelProcessThread.Process;
begin
  if not Assigned(fMethod) then
    exit;
  fMethod(fIndexStart, fIndexStop);
  fMethod := nil;
end;


{ TSynParallelProcess }

constructor TSynParallelProcess.Create(ThreadPoolCount: integer;
  const ThreadName: RawUtf8; const OnBeforeExecute, OnAfterExecute: TOnNotifyThread;
  MaxThreadPoolCount: integer);
var
  i: PtrInt;
begin
  fSafe.Init; // mandatory for TOSLightLock on BSD
  if ThreadPoolCount < 0 then
    ESynThread.RaiseUtf8('%.Create(%,%)',
      [Self, ThreadPoolCount, ThreadName]);
  if ThreadPoolCount > MaxThreadPoolCount then
    ThreadPoolCount := MaxThreadPoolCount;
  fThreadPoolCount := ThreadPoolCount;
  fThreadName := ThreadName;
  SetLength(fPool, fThreadPoolCount);
  for i := 0 to fThreadPoolCount - 1 do
    fPool[i] := TSynParallelProcessThread.Create(nil,
      FormatUtf8('%#%/%', [fThreadName, i + 1, fThreadPoolCount]),
      OnBeforeExecute, OnAfterExecute);
end;

destructor TSynParallelProcess.Destroy;
begin
  ObjArrayClear(fPool);
  inherited Destroy;
  fSafe.Done;
end;

procedure TSynParallelProcess.ParallelRunAndWait(const Method: TOnSynParallelProcess;
  MethodCount: integer; const OnMainThreadIdle: TNotifyEvent);
var
  use, t: PtrInt;
  n, perthread: integer;
  error: RawUtf8;
begin
  if (MethodCount <= 0) or
     (not Assigned(Method)) then
    exit;
  if not Assigned(OnMainThreadIdle) then
    if (self = nil) or
       (MethodCount = 1) or
       (fThreadPoolCount = 0) then
    begin
      Method(0, MethodCount - 1); // no need (or impossible) to use background thread
      exit;
    end;
  use := MethodCount;
  t := fThreadPoolCount;
  if not Assigned(OnMainThreadIdle) then
    inc(t); // include current thread
  if use > t then
    use := t;
  fSafe.Lock; // paranoid: serialize ParallelRunAndWait() calls
  try
    // start secondary threads
    perthread := cardinal(MethodCount) div cardinal(use);
    if perthread = 0 then
      use := 1;
    n := 0;
    for t := 0 to use - 2 do
    begin
      repeat
        case fPool[t].AcquireThread of
          flagDestroying:
            // should not happen
            ESynThread.RaiseUtf8('%.ParallelRunAndWait [%] destroying',
              [self, fPool[t].fThreadName]);
          flagIdle:
            // acquired (should always be the case)
            break;
        end;
        SleepHiRes(1);
        if Assigned(OnMainThreadIdle) then
          OnMainThreadIdle(self);
      until false;
      fPool[t].Start(Method, n, n + perthread - 1);
      inc(n, perthread);
      inc(fParallelRunCount);
    end;
    // run remaining items in the current/last thread
    if n < MethodCount then
    begin
      if Assigned(OnMainThreadIdle) then
      begin
        fPool[use - 1].Start(Method, n, MethodCount - 1);
        inc(use); // also wait for the last thread
      end
      else
        Method(n, MethodCount - 1);
      inc(fParallelRunCount);
    end;
  finally
    // wait for the process to finish
    for t := 0 to use - 2 do
    try
      fPool[t].WaitForFinished(0, OnMainThreadIdle);
    except
      on E: Exception do
        // gather all errors from background thread
        error := FormatUtf8('% % on thread % [%]',
          [{%H-}error, E, fPool[t].fThreadName, E.Message]);
    end;
    fSafe.UnLock;
    if error <> '' then
      ESynThread.RaiseUtf8('%.ParallelRunAndWait: %', [self, error]);
  end;
end;


{ ************ Server Process Oriented Thread Pool }

{ TSynThread }

constructor TSynThread.Create(CreateSuspended: boolean);
begin
  {$ifdef FPC}
  inherited Create(CreateSuspended, 512 * 1024); // DefaultSizeStack=512KB
  {$else}
  inherited Create(CreateSuspended);
  {$endif FPC}
end;

function TSynThread.SleepOrTerminated(MS: cardinal): boolean;
var
  endtix: Int64;
  step, remaining: integer;
begin
  result := true; // notify Terminated
  if Terminated then
    exit;
  if MS < 32 then
  begin
    // smaller than OS timer resolution (at least under Windows)
    SleepHiRes(MS);
    if Terminated then
      exit;
  end
  else
  begin
    step := 0;
    endtix := mormot.core.os.GetTickCount64 + MS;
    repeat
      if step < 200 then
        inc(step, 10); // steps = 10..200 = up to total 2100 ms
      SleepHiRes(step);
      if Terminated then
        exit;
      remaining := endtix - mormot.core.os.GetTickCount64;
      if remaining < step then
        step := remaining;
    until remaining <= 0;
  end;
  result := false; // MS timeout
end;

procedure TSynThread.DoTerminate;
begin
  if Assigned(fStartNotified) and
     Assigned(fOnThreadTerminate) then
  try
    fStartNotified := nil;
    fOnThreadTerminate(self);
  except
    // hardened: a closing thread should not jeopardize the whole executable
  end;
  inherited DoTerminate; // Synchronize(OnTerminate) + TSynLog.NotifyThreadEnded
end;


{ TNotifiedThread }

constructor TNotifiedThread.Create(CreateSuspended: boolean;
  const OnStart, OnStop: TOnNotifyThread; const ProcessName: RawUtf8);
begin
  fProcessName := ProcessName;
  fOnThreadStart := OnStart;
  SetOnTerminate(OnStop);
  inherited Create(CreateSuspended);
end;

procedure TNotifiedThread.NotifyThreadStart(Sender: TSynThread);
begin
  if Sender = nil then
    ESynThread.RaiseUtf8('%.NotifyThreadStart(nil)', [self]);
  if Assigned(fOnThreadStart) and
     (not Assigned(Sender.StartNotified)) then
  begin
    fOnThreadStart(Sender);
    Sender.StartNotified := self;
  end;
end;

procedure TNotifiedThread.SetOnTerminate(const Event: TOnNotifyThread);
begin
  fOnThreadTerminate := Event;
end;

procedure TNotifiedThread.NotifyThreadStop(Sender: TSynThread);
begin
  if Assigned(fOnThreadTerminate) then
    fOnThreadTerminate(Sender);
end;

procedure TNotifiedThread.SetServerThreadsAffinityPerCpu(
  const log: ISynLog; const threads: TThreadDynArray);
var
  rnd, i: PtrInt;
begin
  rnd := CpuThreads; // fast sched_getaffinity syscall on Linux
  if (threads = nil) or
     (rnd <= 1) then
    exit;
  if Assigned(log) then
    log.Log(sllTrace, 'Create: SetThreadCpuAffinity of % threads over % cores',
      [length(threads), rnd], self);
  SetThreadCpuAffinity(self, 0);
  for i := 1 to length(threads) do
    SetThreadCpuAffinity(threads[i - 1], i mod rnd);
end;

procedure TNotifiedThread.SetServerThreadsAffinityPerSocket(
  const log: ISynLog; const threads: TThreadDynArray);
var
  sock, persock, i, socks: cardinal;
  ok: boolean;
begin
  socks := CpuSockets; // retrieve once the Linux/Android function result
  if (threads = nil) or
     (socks <= 1) then
    exit;
  // with multiple CPU sockets, group threads by closest HW socket
  persock := cardinal(length(threads)) div socks;
  if Assigned(log) then
    log.Log(sllTrace, 'Create: CpuSockets=% persock=%', [socks, persock], self);
  sock := 0;
  SetThreadSocketAffinity(self, sock); // AW with R0 and lower R# threads
  for i := 0 to high(threads) do
  begin
    ok := SetThreadSocketAffinity(threads[i], sock);
    if Assigned(log) then
      log.Log(sllTrace, 'Create: SetThreadSocketAffinity(#%,%)=%',
        [i, sock, BOOL_STR[ok]], self);
    if (sock < socks - 1) and
       (i mod persock = 0) then
      inc(sock); // e.g. 0,0,0,0,1,1,1,1,1 for 9 threads and 2 sockets
  end;
end;


{ TLoggedThread }

constructor TLoggedThread.Create(CreateSuspended: boolean;
  const OnStart, OnStop: TOnNotifyThread;
  Logger: TSynLogClass; const ProcName: RawUtf8);
begin
  if Logger = nil then
    Logger := TSynLog;
  fLogClass := Logger;
  inherited Create(CreateSuspended, OnStart, OnStop, ProcName);
end;

procedure TLoggedThread.AfterConstruction;
begin
  inherited AfterConstruction;
  if fStartAfterConstruction then
    Start;
end;

procedure TLoggedThread.Execute;
var
  ilog: ISynLog;
begin
  fProcessing := true;
  fLog := nil;
  try
    SetCurrentThreadName(fProcessName);
    NotifyThreadStart(self);
    if fLogClass <> nil then
    begin
      fLogClass.EnterLocal(ilog, 'Execute %', [fProcessName], self);
      if Assigned(ilog) then
        fLog := ilog.Instance;
    end;
    DoExecute;
  except
    // ignore any exception during processing method
    on E: Exception do
      if fLog <> nil then
      try
        // any exception would break and release the thread
        FormatUtf8('% [%]', [E, E.Message], fExecuteMessage);
        fLog.Log(sllDebug, 'Execute aborted by %', [E], self);
      except
      end;
  end;
  fProcessing := false;
  fLog := nil; // won't be usable outside of this TThread.Execute
end;

function TLoggedThread.WaitFinished(TimeOutMs: integer): boolean;
begin
  result := false;
  if self = nil then
    exit;
  result := not fProcessing;
  if result then
    exit;
  if TimeOutMs < 0 then
    TimeOutMs := 10; // avoid integer -> cardinal sign overflow
  SleepHiRes(TimeOutMs, fProcessing, {terminated=}false);
  fLogClass.Add.Log(sllTrace,
    'WaitFinished(%): processing=%', [TimeOutMS, fProcessing], self);
  result := not fProcessing;
end;

procedure TLoggedThread.TerminateAndWaitFinished(TimeOutMs: integer);
begin
  if not fProcessing then
    exit;
  Terminate;
  WaitFinished(TimeOutMs);
end;


{ TLoggedWorkThread }

procedure DoWork(const One: TLoggedWork; Owner: TLoggedWorker);
begin
  if Assigned(Owner) and
     Assigned(Owner.fOnBeforeEachTask) then
    Owner.fOnBeforeEachTask(One.Sender);
  if One.Data.VarType = 0 then
    One.Task(One.Sender)
  else
    TOnLoggedWorkProcessData(One.Task)(One.Data);
  if Assigned(Owner) and
     Assigned(Owner.fOnAfterEachTask) then
    Owner.fOnAfterEachTask(One.Sender);
end;

procedure SetWork(var Work: TLoggedWork; const Task: TNotifyEvent;
  Sender: TObject; const Name: RawUtf8); overload;
  {$ifdef HASINLINE} inline; {$endif}
begin
  Work.Name := Name;
  Work.Task := Task;
  Work.Sender := Sender;
  TSynVarData(Work.Data).VType := 0;
end;

procedure SetWork(var Work: TLoggedWork; const Task: TOnLoggedWorkProcessData;
  const NameValuePairs: array of const; const Name: RawUtf8); overload;
  {$ifdef FPC} inline; {$endif}
begin
  Work.Name := Name;
  Work.Task := TNotifyEvent(Task);
  Work.Sender := nil;
  Work.Data.InitObject(NameValuePairs, mFastFloat);
end;

procedure TLoggedWorkThread.DoExecute;
begin
  try
    DoWork(fWork, fOwner);
  finally
    if Assigned(fOnDone) then
      fOnDone(self);
  end;
end;

constructor TLoggedWorkThread.Create(Logger: TSynLogClass; const Work: TLoggedWork;
  const OnExecuted: TNotifyEvent; Suspended, ManualWaitForAndFree: boolean);
begin
  fWork := Work;
  fOnDone := OnExecuted;
  FreeOnTerminate := not ManualWaitForAndFree;
  inherited Create(Suspended, nil, nil, Logger, Work.Name);
end;

constructor TLoggedWorkThread.Create(Logger: TSynLogClass;
  const ProcessName: RawUtf8; Sender: TObject;
  const OnExecute: TNotifyEvent; Suspended, ManualWaitForAndFree: boolean);
begin
  SetWork(fWork, OnExecute, Sender, ProcessName);
  Create(Logger, fWork, fOnDone, Suspended, ManualWaitForAndFree);
end;

constructor TLoggedWorkThread.Create(Logger: TSynLogClass;
  const ProcessName: RawUtf8; Sender: TObject;
  const OnExecute, OnExecuted: TNotifyEvent; Suspended, ManualWaitForAndFree: boolean);
begin
  SetWork(fWork, OnExecute, Sender, ProcessName);
  Create(Logger, fWork, OnExecuted, Suspended, ManualWaitForAndFree);
end;

constructor TLoggedWorkThread.CreateAs(Logger: TSynLogClass;
  const ProcessName: RawUtf8; const NameValuePairs: array of const;
  const OnExecute: TOnLoggedWorkProcessData; const OnExecuted: TNotifyEvent;
  Suspended: boolean);
begin
  SetWork(fWork, OnExecute, NameValuePairs, ProcessName);
  Create(Logger, fWork, OnExecuted, Suspended);
end;

constructor TLoggedWorkThread.CreateOwned(Owner: TLoggedWorker; const Work: TLoggedWork;
  const OnExecuted: TNotifyEvent; Suspended: boolean);
begin
  fOwner := Owner;
  Create(Owner.fSynLog, Work, OnExecuted, Suspended);
end;

constructor TLoggedWorkThread.CreateOwned(Owner: TLoggedWorker;
  const ProcessName: RawUtf8; Sender: TObject;
  const OnExecute, OnExecuted: TNotifyEvent; Suspended: boolean);
begin
  fOwner := Owner;
  Create(Owner.fSynLog, ProcessName, Sender, OnExecute, OnExecuted, Suspended);
end;

constructor TLoggedWorkThread.CreateOwnedAs(Owner: TLoggedWorker;
  const ProcessName: RawUtf8; const NameValuePairs: array of const;
  const OnExecute: TOnLoggedWorkProcessData; const OnExecuted: TNotifyEvent;
  Suspended: boolean);
begin
  fOwner := Owner;
  CreateAs(Owner.fSynLog, ProcessName, NameValuePairs, OnExecute, OnExecuted, Suspended);
end;


{ TLoggedWorker }

constructor TLoggedWorker.Create(aSynLog: TSynLogClass; aMaxThread: integer);
begin
  fSynLog := aSynLog;
  if aMaxThread = 0 then
    aMaxThread := CpuThreads; // = SystemInfo.dwNumberOfProcessors logical count
  fMaxRunning := aMaxThread;
  fIdle := TSynEvent.Create;
end;

destructor TLoggedWorker.Destroy;
begin
  Terminate({andwait=}true);
  fIdle.Free;
  inherited Destroy;
end;

procedure TLoggedWorker.Terminate(AndWait: boolean);
begin
  if (self = nil) or
     fTerminated then
    exit;
  fTerminated := true; // notify RunDone to abort
  if AndWait and
     (fRunning <> 0) then
    RunWait(60, {synchro=}true);
end;

procedure TLoggedWorker.RunOne(const Work: TLoggedWork; ForcedThread: boolean);
var
  n: PtrInt;
begin
  if not Assigned(Work.Task) then
    exit;
  fSafe.Lock;
  try
    if fRunning < fMaxRunning then
    begin
      // enough CPU cores to run a new thread now
      if fRunning = 0 then
        fIdle.ResetEvent;
      inc(fRunning);
      try
        TLoggedWorkThread.CreateOwned(self, Work, RunDone);
      except
        // keep fRunning/fIdle consistent if thread creation failed
        dec(fRunning);
        if fRunning = 0 then
          fIdle.SetEvent;
        raise;
      end;
      exit;
    end
    else if ForcedThread then
    begin
      // caller requires to run in a background thread: enqueue task
      n := length(fPending);
      SetLength(fPending, n + 1);
      fPending[n] := Work;
      exit;
    end;
  finally
    fSafe.UnLock;
  end;
  // ForcedThread=false and not enough CPU power: run now (outside lock)
  DoWork(Work, self);
end;

procedure TLoggedWorker.Run(const OnTask: TNotifyEvent; Sender: TObject;
  const TaskName: RawUtf8; ForcedThread: boolean);
var
  w: TLoggedWork;
begin
  if not Assigned(OnTask) then
    exit;
  SetWork(w, OnTask, Sender, TaskName);
  RunOne(w, ForcedThread);
end;

procedure TLoggedWorker.Run(const OnTask: TOnLoggedWorkProcessData;
  const NameValuePairs: array of const; const TaskName: RawUtf8;
  ForcedThread: boolean);
var
  w: TLoggedWork;
begin
  if not Assigned(OnTask) then
    exit;
  SetWork(w, OnTask, NameValuePairs, TaskName);
  RunOne(w, ForcedThread);
end;

procedure TLoggedWorker.RunDone(Sender: TObject);
var
  last: PtrInt;
  log: ISynLog;
  next: TLoggedWork; // local copy on stack, outside of the lock
begin
  // called from TLoggedWorkThread.DoExecute when a task is finished
  repeat
    // thread-safe check for any pending task
    fSafe.Lock;
    try
      if (fPending = nil) or
         fTerminated then
      begin
        dec(fRunning); // no pending task: decrease global counter under fSafe
        if fRunning = 0 then
          fIdle.SetEvent;
        exit;
      end;
      // pop last pending task
      last := PDALen(PAnsiChar(fPending) - _DALEN)^ + (_DAOFF - 1); // = high()
      next := fPending[last];
      SetLength(fPending, last);
    finally
      fSafe.UnLock;
    end;
    // run next pending task in this TLoggedWorkThread (outside the lock)
    if next.Name <> '' then
      SetCurrentThreadName(next.Name);
    if fSynLog <> nil then
      fSynLog.EnterLocal(log, 'RunDone: next task [%]', [next.Name], self);
    try
      DoWork(next, self);
    except
      on E: Exception do
        if Assigned(log) then
          log.Log(sllDebug, 'RunDone: intercepted %', [PClass(E)^], self);
    end;
  until false; // consume all pending tasks
end;

function TLoggedWorker.RunWait(TimeoutSec: integer; CallSynchronize: boolean): boolean;
var
  ms: cardinal;
begin
  result := true;
  if (self = nil) or
     (fRunning = 0) then
    exit;
  if TimeoutSec = 0 then // TimeoutSec=0 has always meant to wait forever
    ms := INFINITE
  else if cardinal(TimeoutSec) >= INFINITE div MilliSecsPerSec then
    ms := INFINITE - 1
  else
    ms := cardinal(TimeoutSec) * MilliSecsPerSec;
  CallSynchronize := CallSynchronize and
                     (GetCurrentThreadID = MainThreadID);
  result := fIdle.WaitForSafe(ms, {DisableSafe=}not CallSynchronize);
end;

function TLoggedWorker.Waiting: boolean;
begin
  result := (self <> nil) and
            (fRunning <> 0);
end;


{ TSynThreadPool }

{.$define THREADPOOL_DEBUGLOG} // to help debugging e.g. THttpServer

{$ifdef USE_THREADWINIOCP}
constructor TSynThreadPool.Create(NumberOfThreads: integer;
  aOverlapHandle: THandle; const aName: RawUtf8);
{$else}
constructor TSynThreadPool.Create(NumberOfThreads: integer;
  aQueuePendingContext: boolean; const aName: RawUtf8);
{$endif USE_THREADWINIOCP}
var
  i: PtrInt;
begin
  if NumberOfThreads = 0 then
    NumberOfThreads := 1
  else if cardinal(NumberOfThreads) > THREADPOOL_MAXTHREADS then
    NumberOfThreads := THREADPOOL_MAXTHREADS;
  fName := aName;
  if fName = '' then
    fName := StringReplaceAll(StringReplaceAll(ToText(ClassType),
      'Pool', ''), 'Thread', '');
  if fPoolName = '' then
    fPoolName := 'pool';
  // create IO completion port to queue the HTTP requests
  {$ifdef USE_THREADWINIOCP}
  fRequestQueue := IocpCreate(aOverlapHandle, 0, nil, NumberOfThreads);
  if fRequestQueue = INVALID_HANDLE_VALUE then
    fRequestQueue := 0;
  if fRequestQueue = 0 then
    exit;
  {$else}
  fQueuePendingContext := aQueuePendingContext;
  {$endif USE_THREADWINIOCP}
  // now create the worker threads
  fWorkThreadCount := NumberOfThreads;
  SetLength(fWorkThread, fWorkThreadCount);
  for i := 0 to fWorkThreadCount - 1 do
    fWorkThread[i] := TSynThreadPoolWorkThread.Create(Self);
end;

destructor TSynThreadPool.Destroy;
var
  i: PtrInt;
  endtix: cardinal;
begin
  try
    {$ifdef USE_THREADWINIOCP}
    fTerminated := true; // fWorkThread[].Execute will check this flag
    // notify the threads we are shutting down
    for i := 0 to fWorkThreadCount * 2 do // *2 = better safe than sorry
      IocpPostQueuedStatus(fRequestQueue, 0, nil, {ctxt=}nil);
      // TaskAbort() is done in Execute when fTerminated = true
    {$else}
    fPendingSafe.Lock;   // ensure Terminated is notified cleanly
    fTerminated := true; // fWorkThread[].Execute will check this flag
    fPendingSafe.UnLock;
    // notify the threads we are shutting down using the event
    for i := 0 to fWorkThreadCount - 1 do
      fWorkThread[i].fEvent.SetEvent;
    // cleanup now any pending task (e.g. THttpServerSocket instance)
    i := fPendingFirst;
    while fPendingContextCount > 0 do
    begin
      DoTaskAbort(fPendingContext[i]); // with try..except
      inc(i);
      if i = length(fPendingContext) then
        i := 0;
      dec(fPendingContextCount);
    end;
    {$endif USE_THREADWINIOCP}
    // wait for threads to finish, with 30 seconds TimeOut
    endtix := GetTickSec + 30;
    while (fRunningThreads > 0) and
          (GetTickSec < endtix) do
      SleepHiRes(5);
    for i := 0 to fWorkThreadCount - 1 do
    begin
      {$ifdef THREADPOOL_DEBUGLOG}
      TSynLog.Add.Log(sllTrace, 'fWorkThread[%].Free as %',
        [i, fWorkThread[i].fThreadNumber]);
      {$endif THREADPOOL_DEBUGLOG}
      fWorkThread[i].Free;
    end;
  finally
    {$ifdef USE_THREADWINIOCP}
    CloseHandle(fRequestQueue);
    {$endif USE_THREADWINIOCP}
  end;
  inherited Destroy;
end;

function TSynThreadPool.Push(aContext: pointer; aWaitOnContention: boolean): boolean;

{$ifdef USE_THREADWINIOCP}

  function Enqueue: boolean;
  begin
    // IOCP has its own queue
    LockedInc32(@fPendingContextCount);
    LockedInc32(@fPendingTasks);
    result := IocpPostQueuedStatus(fRequestQueue, 0, nil, aContext);
    if result then
      exit;
    LockedDec32(@fPendingContextCount);
    TaskDone;
  end;

{$else}

  function Enqueue: boolean;
  var
    n: integer;
    found: TSynThreadPoolWorkThread;
    thread: ^TSynThreadPoolWorkThread;
  begin
    result := false;                 // queue is full
    fPendingSafe.Lock;
    if fTerminated then
    begin
      fPendingSafe.UnLock;           // avoid any race at shutdown
      exit;
    end;
    thread := pointer(fWorkThread);
    for n := 1 to fWorkThreadCount do
      if thread^.fProcessingContext = nil then
      begin
        LockedInc32(@fPendingTasks); // atomic with DoTask/DoTaskAbort
        found := thread^;
        found.fProcessingContext := aContext;
        fPendingSafe.UnLock;
        found.fEvent.SetEvent;       // notify outside of the fSafe lock
        result := true;              // found one available thread
        exit;
      end
      else
        inc(thread);
    if fQueuePendingContext and
       (fPendingContextCount + fWorkThreadCount <= QueueLength) then
    begin
      // not too many connection limit reached (see QueueIsFull)
      if fPendingContext = nil then
        SetLength(fPendingContext, QueueLength); // allocate once when needed
      fPendingContext[fPendingLast] := aContext;
      inc(fPendingLast);
      if fPendingLast = length(fPendingContext) then
        fPendingLast := 0;
      inc(fPendingContextCount);
      LockedInc32(@fPendingTasks);   // atomic with DoTask/DoTaskAbort
      result := true;                // added in pending queue
    end;
    fPendingSafe.UnLock;
  end;

{$endif USE_THREADWINIOCP}

var
  tix, starttix, endtix: Int64;
begin
  result := false;
  if (self = nil) or
     fTerminated then
    exit;
  result := Enqueue;
  if result then
    exit;
  inc(fContentionCount);
  if (fContentionAbortDelay > 0) and
     aWaitOnContention then
  begin
    tix := mormot.core.os.GetTickCount64;
    starttix := tix;
    endtix := tix + fContentionAbortDelay; // default 5 sec
    repeat
      // during this delay, no new connection is ACCEPTed
      if tix - starttix < 50 then // wait for an available slot in the queue
        SleepHiRes(1)
      else
        SleepHiRes(10);
      tix := mormot.core.os.GetTickCount64;
      if fTerminated then
        exit;
      if Enqueue then
      begin
        result := true; // thread pool acquired or queued the client sock
        break;
      end;
    until fTerminated or
          (tix > endtix);
    inc(fContentionTime, tix - starttix);
  end;
  if not result then
    inc(fContentionAbortCount);
end;

{$ifndef USE_THREADWINIOCP}

function TSynThreadPool.GetPendingContextCount: integer;
begin
  if (self = nil) or
     fTerminated or
     (fPendingContext = nil) then
    result := 0
  else
    result := fPendingContextCount;
end;

function TSynThreadPool.QueueIsFull: boolean;
begin
  result := fQueuePendingContext and
            (GetPendingContextCount + fWorkThreadCount > QueueLength);
end;

function TSynThreadPool.PopPendingContext(aCaller: TSynThreadPoolWorkThread): pointer;
begin
  result := nil;
  if self = nil then
    exit;
  fPendingSafe.Lock;
  {$ifdef HASFASTTRYFINALLY}
  try
  {$else}
  begin
  {$endif HASFASTTRYFINALLY}
    if (fPendingContextCount > 0) and
       not fTerminated then
    begin
      // O(1) retrieve the next task from the FIFO queue
      result := fPendingContext[fPendingFirst];
      inc(fPendingFirst);
      if fPendingFirst = length(fPendingContext) then
        fPendingFirst := 0;
      dec(fPendingContextCount);
      if fPendingContextCount = 0 then
      begin
        fPendingFirst := 0;
        fPendingLast := 0;
      end;
    end
    else
      // clear the calling thread status within fPendingSafe
      aCaller.fProcessingContext := nil;
  {$ifdef HASFASTTRYFINALLY}
  finally
  {$endif HASFASTTRYFINALLY}
    fPendingSafe.UnLock;
  end;
end;

function TSynThreadPool.QueueLength: integer;
begin
  result := 10000; // lazy high value
end;

{$endif USE_THREADWINIOCP}

function TSynThreadPool.WaitFor(TimeOutMS: cardinal): boolean;
var
  pending: cardinal;
  endtix, nowtix: Int64;
begin
  result := true;
  if fPendingTasks = 0 then
    exit;
  if Assigned(OsWaitOnValue) then
    LockedInc32(@fWaiters);
  try
    endtix := 0;
    if TimeOutMS <> INFINITE then
      endtix := mormot.core.os.GetTickCount64 + TimeOutMS;
    repeat
      pending := cardinal(fPendingTasks);
      if pending = 0 then
        exit;
      if endtix <> 0 then
      begin
        nowtix := mormot.core.os.GetTickCount64;
        if nowtix >= endtix then
          break;
        TimeOutMS := cardinal(endtix - nowtix);
      end;
      if Assigned(OsWaitOnValue) then // use blocking futex
        OsWaitOnValue(PCardinal(@fPendingTasks), pending, TimeOutMS)
      else
        SleepHiRes(1);
    until false;
    result := false;
  finally
    if Assigned(OsWaitOnValue) then
      LockedDec32(@fWaiters);
  end;
end;

function TSynThreadPool.NeedStopOnIOError: boolean;
begin
  result := true;
end;

procedure TSynThreadPool.TaskAbort(aContext: pointer);
begin
end;

procedure TSynThreadPool.TaskAllDone;
begin
end;

procedure TSynThreadPool.TaskDone;
begin
  if InterlockedDecrement(fPendingTasks) = 0 then
    try
      if fWaiters <> 0 then
        if Assigned(OsWakeAllOnValue) then
          OsWakeAllOnValue(PCardinal(@fPendingTasks));
      TaskAllDone; // virtual method
    except
    end;
end;

procedure TSynThreadPool.DoTask(aCaller: TSynThreadPoolWorkThread; aContext: pointer);
begin
  if self = nil then
    exit;
  try
    Task(aCaller, aContext);
  except
    on Exception do  // intercept any exception and let the thread continue
      inc(fExceptionsCount);
  end;
  TaskDone;
end;

procedure TSynThreadPool.DoTaskAbort(aContext: pointer);
begin
  if self = nil then
    exit;
  try
    if aContext <> nil then
      TaskAbort(aContext);
  except
  end;
  TaskDone;
end;


{ TSynThreadPoolWorkThread }

constructor TSynThreadPoolWorkThread.Create(Owner: TSynThreadPool);
begin
  fOwner := Owner; // ensure it is set ASAP: on Linux, Execute raises immediately
  fOnThreadTerminate := Owner.fOnThreadTerminate;
  {$ifndef USE_THREADWINIOCP}
  fEvent := TSynEvent.Create;
  {$endif USE_THREADWINIOCP}
  inherited Create({suspended=}false);
end;

destructor TSynThreadPoolWorkThread.Destroy;
begin
  inherited Destroy;
  {$ifndef USE_THREADWINIOCP}
  fEvent.Free;
  {$endif USE_THREADWINIOCP}
end;

procedure TSynThreadPoolWorkThread.Execute;
var
  ctxt: {$ifdef THREADPOOL_DEBUGLOG} TObject {$else} pointer {$endif};
  {$ifdef USE_THREADWINIOCP}
  dum1: cardinal; // those variables are not used by our queue
  dum2: pointer;
  {$else}
  stop: boolean;
  {$endif USE_THREADWINIOCP}
begin
  if fOwner <> nil then
  try
    fThreadNumber := InterlockedIncrement(fOwner.fRunningThreads);
    NotifyThreadStart(self);
    {$ifdef USE_THREADWINIOCP}
    // main loop, waiting for the next task(s) to process from IOCP
    ctxt := nil;
    repeat
      {$ifdef THREADPOOL_DEBUGLOG}
      TSynLog.Add.Log(sllTrace, 'Thread #% IOCP waiting', [fThreadNumber]);
      {$endif THREADPOOL_DEBUGLOG}
      if not IocpGetQueuedStatus(fOwner.fRequestQueue, dum1, dum2,
           pointer(ctxt), INFINITE) then // blocking during normal process
        if fOwner.NeedStopOnIOError then
          break
      {$ifdef THREADPOOL_DEBUGLOG}
        else
          TSynLog.Add.Log(sllTrace, 'Thread #% IOCP failed', [fThreadNumber]);
      TSynLog.Add.Log(sllTrace, 'Received ctxt=% in thread #%', [ctxt, fThreadNumber])
      {$endif THREADPOOL_DEBUGLOG};
      if fOwner.fTerminated then
        break;
      if ctxt = nil then
        continue;
      {$ifdef THREADPOOL_DEBUGLOG}
      TSynLog.Add.Log(sllTrace, 'Thread #% before DoTask(%)', [fThreadNumber, ctxt]);
      {$endif THREADPOOL_DEBUGLOG}
      fOwner.DoTask(self, ctxt);
      {$ifdef THREADPOOL_DEBUGLOG}
      TSynLog.Add.Log(sllTrace, 'Thread #% after DoTask(%)', [fThreadNumber, ctxt]);
      {$endif THREADPOOL_DEBUGLOG}
      InterlockedDecrement(fOwner.fPendingContextCount);
      ctxt := nil;
    until fOwner.fTerminated or
          Terminated;
    {$ifdef THREADPOOL_DEBUGLOG}
    TSynLog.Add.Log(sllTrace, 'After main loop in thread #%', [fThreadNumber]);
    {$endif THREADPOOL_DEBUGLOG}
    // this thread is finished: pending tasks cleanup
    repeat
      if ctxt = nil then
        break; // reached the TSynThreadPool.Destroy "nil" events in the queue
      {$ifdef THREADPOOL_DEBUGLOG}
      TSynLog.Add.Log(sllTrace, 'Task Abort in thread #%', [fThreadNumber]);
      {$endif THREADPOOL_DEBUGLOG}
      fOwner.DoTaskAbort(ctxt); // e.g. free the THttpServerSocket instances
      InterlockedDecrement(fOwner.fPendingContextCount); // always dec
    until not IocpGetQueuedStatus(fOwner.fRequestQueue, dum1, dum2, pointer(ctxt), {ms=}1);
    {$ifdef THREADPOOL_DEBUGLOG}
    TSynLog.Add.Log(sllTrace, 'Ended thread #%', [fThreadNumber]);
    {$endif THREADPOOL_DEBUGLOG}
    {$else}
    // main loop, waiting for the next task(s) notified from this thread event
    repeat
      fEvent.WaitForEver;
      fOwner.fPendingSafe.Lock;
      ctxt := fProcessingContext;
      stop := fOwner.fTerminated or
              Terminated;
      fOwner.fPendingSafe.UnLock;
      if stop then
        fOwner.DoTaskAbort(ctxt)
      else
        while ctxt <> nil do
        begin
          fOwner.DoTask(self, ctxt);
          ctxt := fOwner.PopPendingContext(self); // unqueue any pending context
        end;
    until fOwner.fTerminated or
          Terminated;
    // TaskAbort(fPendingContext[]) is done in fOwner's TSynThreadPool.Destroy
    {$endif USE_THREADWINIOCP}
  finally
    LockedDec32(@fOwner.fRunningThreads);
  end;
end;

procedure TSynThreadPoolWorkThread.NotifyThreadStart(Sender: TSynThread);
begin
  if Sender = nil then
    ESynThread.RaiseUtf8('%.NotifyThreadStart(nil)', [self]);
  if Assigned(fOwner.fOnThreadStart) and
     (not Assigned(Sender.fStartNotified)) then
  begin
    fOwner.fOnThreadStart(Sender);
    Sender.fStartNotified := self;
  end;
  if CurrentThreadNameShort^[0] = #0 then
    SetCurrentThreadName('%%-%', [fOwner.fPoolName, fThreadNumber, fOwner.fName]);
end;


{ TSynThreadEventTask }

procedure TSynThreadEventTask.DoExecute(aCaller: TSynThreadPoolWorkThread);
begin
  if Assigned(Worker) then
    Worker(Sender);
end;

constructor TSynThreadEventTask.Create(aSender: TObject;
  const aWorker: TNotifyEvent; aTag: PtrUInt);
begin
  inherited Create;
  Sender := aSender;
  Worker := aWorker;
  Tag := aTag;
end;


{ TSynThreadTasks }

constructor TSynThreadTasks.Create(NumberOfThreads: integer;
  const aName: RawUtf8);
begin
  {$ifdef USE_THREADWINIOCP}
  inherited Create(NumberOfThreads, INVALID_HANDLE_VALUE, aName);
  {$else}
  inherited Create(NumberOfThreads, {queuependingcontext=}true, aName);
  {$endif USE_THREADWINIOCP}
end;

procedure TSynThreadTasks.Task(aCaller: TSynThreadPoolWorkThread;
  aContext: pointer);
var
  task: TSynThreadTask;
begin
  task := aContext;
  try
    task.DoExecute(aCaller);
  finally
    task.Free;
  end;
end;

procedure TSynThreadTasks.TaskAbort(aContext: pointer);
begin
  TObject(aContext).Free;
end;

function TSynThreadTasks.Add(aTask: TSynThreadTask;
  aWaitOnContention: boolean): boolean;
begin
  result := false;
  if aTask = nil then
    exit;
  result := inherited Push(aTask, aWaitOnContention);
  if not result then
    aTask.Free;
end;

function TSynThreadTasks.Add(Sender: TObject; const Worker: TNotifyEvent;
  Count: integer; Tag: PtrUInt): integer;
begin
  result := 0;
  while Count > 0 do
  begin
    if not Add(TSynThreadEventTask.Create(Sender, Worker, Tag)) then
      exit;
    inc(result);
    dec(Count);
  end;
end;

procedure ThreadCountAdjust(var aThreadPoolCount: integer);
begin
  {$ifdef OSWINDOWS}
  if wsFavorFewThreads in WindowsSpecs then
    if aThreadPoolCount > 4 then
      aThreadPoolCount := 4; // Windows PRISM does not like too many threads
  {$endif OSWINDOWS}
end;


{ ************* TPipeStream Read/Write synchronization between two threads }

{ TPipeStreamAbstract }

constructor TPipeStreamAbstract.Create(aBufSize: cardinal);
begin
  inherited Create;
  fBufferSize := NextPowerOfTwo(aBufSize); // for efficient "and size-1" modulo
  fReadTimeout := INFINITE;
  fWriteTimeout := INFINITE;
  fSize := -1; // eventual Size metadata is disabled by default
  GetMem(fBuffer, fBufferSize);
end;

destructor TPipeStreamAbstract.Destroy;
begin
  if fBuffer <> nil then
    Abort; // a descendant may have already called it
  inherited Destroy;
end;

procedure TPipeStreamAbstract.Abort;
begin
  fLock.Lock;
  try
    if fBuffer = nil then
      exit; // already closed: don't notify again (e.g. inherited Destroy)
    DoTerminate;
    FreeMem(fBuffer);
    fBuffer := nil; // mark as closed
  finally
    fLock.UnLock;
  end;
  Notify(false); // release both Read() and Write() methods
  Notify(true);
end;

procedure TPipeStreamAbstract.Finish;
begin
  fLock.Lock;
  try
    if Closed or
       fFinished then
      exit;
    fFinished := true;
  finally
    fLock.UnLock;
  end;
  Notify(false);
end;

procedure TPipeStreamAbstract.ResetNotify(wr: boolean);
begin
  // no event to reset in a non-blocking descendant
end;

function TPipeStreamAbstract.WaitNotify(wr: boolean): boolean;
begin
  result := false; // no blocking wait by default
end;

procedure TPipeStreamAbstract.DoTerminate;
begin
  if Assigned(fOnClose) then
  try
    fOnClose(self);  // may e.g. notify the threads
  except
    fOnClose := nil; // trap any exception in user code and disable it
  end;
end;

const
  _RW: array[boolean] of TShort7 = ('Read', 'Write');

procedure TPipeStreamAbstract.CheckCallingThread(wr: boolean);
var
  tid: TThreadID;
begin
  tid := GetCurrentThreadId;
  if fCallingThread[wr] <> tid then
    if PtrUInt(fCallingThread[wr]) = 0 then
      fCallingThread[wr] := tid // set at first call
    else
      ESynThread.RaiseUtf8('%.% called from wrong thread', [self, _RW[wr]]);
end;

function TPipeStreamAbstract.Closed: boolean;
begin
  result := fBuffer = nil;
end;

function TPipeStreamAbstract.DoClose(wr: boolean): integer;
begin
  if not fFinished and
     (fSize >= 0) and
     (fPosition = fSize) then
    result := 0   // return 0 if reached ExpectedSize (final Abort)
  else
    result := -1; // by default Read() and Write() return -1 after Abort
  if wr then
  begin
    if not (psoWriteErrorRaiseException in fOptions) then
      exit;
  end else if not (psoReadErrorRaiseException in fOptions) then
    exit;
  ESynThread.RaiseUtf8('%.% called after Abort or Finish', [self, _RW[wr]]);
end;

function TPipeStreamAbstract.Read(var Buffer; Count: Longint): Longint;
var
  tail: integer;
  wakewriter: boolean;
begin
  if Closed then
  begin
    result := DoClose({wr=}false);
    exit;
  end;
  result := 0;
  if Count <= 0 then
    exit;
  if psoCheckThread in fOptions then
    CheckCallingThread({wr=}false);
  repeat
    wakewriter := false;
    fLock.Lock;
    try
      if Closed then
      begin
        result := DoClose(false);
        exit;
      end;
      if fPending = 0 then
        if fFinished then
        begin
          if psoReadNonBlocking in fOptions then
            result := STREAM_READ_EOF;
          exit;
        end
        else if (fSize >= 0) and
                (fPosition >= fSize) then
          break; // reached expected size
      ResetNotify(false);
      if fPending > 0 then
      begin
        wakewriter := fPending = fBufferSize; // Write() blocks on full buffer
        result := MinPtrInt(Count, fPending);
        tail := fBufferSize - fReadPos;
        MoveFast(fBuffer[fReadPos], Buffer, MinPtrInt(result, tail));
        if result > tail then
          MoveFast(fBuffer[0], PAnsiChar(@Buffer)[tail], result - tail);
        fReadPos := (fReadPos + result) and (fBufferSize - 1); // fast modulo
        dec(fPending, result);
        if not (psoWritePosition in fOptions) then
          inc(fPosition, result);
        exit; // quickly return partial Read() without blocking
      end;
    finally
      fLock.UnLock;
      if wakewriter then
        Notify(true); // trigger to fill some more from Write()
    end;
    if Closed then
    begin
      result := DoClose(false);
      exit;
    end;
  until (psoReadNonBlocking in fOptions) or
        not WaitNotify(false);
  result := 0; // emulate to return 0 on timeout or non-blocking
end;

function TPipeStreamAbstract.Write(const Buffer; Count: Longint): Longint;
var
  avail, towrite, tail: integer;
  wakereader: boolean;
  P: PAnsiChar;
begin
  if Closed then
  begin
    result := DoClose({wr=}true);
    exit;
  end;
  result := 0;  // return the number of written bytes on success
  if Count <= 0 then
    exit;
  if psoCheckThread in fOptions then
    CheckCallingThread({wr=}true);
  P := @Buffer;
  repeat
    fLock.Lock;
    try
      if Closed or
         fFinished then
      begin
        result := DoClose(true);
        exit;
      end;
      ResetNotify(true);
      wakereader := fPending = 0; // Read() blocks on empty buffer
      avail := fBufferSize - fPending;
      if avail > 0 then
      begin
        towrite := MinPtrInt(Count - result, avail);
        tail := fBufferSize - fWritePos;
        MoveFast(P[0], fBuffer[fWritePos], MinPtrInt(towrite, tail));
        if towrite > tail then
          MoveFast(P[tail], fBuffer[0], towrite - tail);
        fWritePos := (fWritePos + towrite) and (fBufferSize - 1); // fast modulo
        inc(P, towrite);
        inc(fPending, towrite);
        inc(result, towrite);
        if psoWritePosition in fOptions then
          inc(fPosition, towrite);
      end;
    finally
      fLock.UnLock;
    end;
    if wakereader then
      Notify(false); // trigger to consume some more from Read()
    if Closed then
    begin
      result := DoClose(true);
      exit;
    end;
  until (result = Count) or // blocks until all Count bytes have been written
        (psoWriteNonBlocking in fOptions) or
        ((result <> 0) and
         (psoWritePartial in fOptions)) or    // optional partial Write()
        not WaitNotify(true); // partial Write() on timeout
end;

function TPipeStreamAbstract.GetSize: Int64;
begin
  result := fSize; // custom ExpectedSize meta-data value
  if result < 0 then
    result := fPosition;
end;


{ TPipeStream }

constructor TPipeStream.Create(aBufSize: cardinal);
begin
  inherited Create(aBufSize);
  fCanRead := TSynEvent.Create;
  fCanWrite := TSynEvent.Create;
  fCanWrite.SetEvent; // initially empty => writable
end;

destructor TPipeStream.Destroy;
begin
  Abort; // notify before destroying the events
  fCanRead.Free;
  fCanWrite.Free;
  inherited Destroy;
end;

procedure TPipeStream.Notify(wr: boolean);
var
  event: TSynEvent;
begin
  if wr then
    event := fCanWrite
  else
    event := fCanRead;
  if event <> nil then // constructor may fail before allocate both
    event.SetEvent;
end;

procedure TPipeStream.ResetNotify(wr: boolean);
begin
  if wr then
    fCanWrite.ResetEvent
  else
    fCanRead.ResetEvent;
end;

function TPipeStream.WaitNotify(wr: boolean): boolean;
begin
  if wr then
    result := fCanWrite.WaitFor(fWriteTimeout)
  else
    result := fCanRead.WaitForSafe(fReadTimeout,
      not(psoReadCheckSynchronize in fOptions));
end;


{ TBackgroundPipeStream }

constructor TBackgroundPipeStream.Create(aThread: TLoggedThread;
  aExpectedSize: Int64; aBufSize: cardinal);
begin
  inherited Create(aBufSize);
  fThread := aThread;
  if aExpectedSize >= 0 then
    ExpectedSize := aExpectedSize;
end;

constructor TBackgroundPipeStream.Create(Logger: TSynLogClass;
  const ProcessName: RawUtf8; Sender: TObject; const OnExecute: TNotifyEvent);
begin
  Create(TLoggedWorkThread.Create(Logger, ProcessName, Sender, OnExecute,
    {suspended=}false, {manualwaitandfree=}true));
end;

destructor TBackgroundPipeStream.Destroy;
begin
  if fThread <> nil then
    fThread.Terminate; // notify thread termination flag first
  Abort;               // release any blocking Read() or Write()
  if fThread <> nil then
  begin
    fThread.TerminateAndWaitFinished;
    fThread.Free;      // ensure actual OS thread termination
    fThread := nil;
  end;
  inherited Destroy;   // safe to release the pipe synchronization events
end;


end.

