/// Interface-based SOA Process Types and Classes for Server-Side
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.soa.server;

{
  *****************************************************************************

   Server-Side Interface-based Service Oriented Architecture (SOA) Process
    - TInjectableObjectRest Service Implementation Parent Class
    - TServiceFactoryServer Service Provider
    - TServiceContainerServer Services Holder
    - Asynchronous REST Synchronisation Classes

  *****************************************************************************
}

interface

{$I ..\mormot.defines.inc}

uses
  sysutils,
  classes,
  variants,
  mormot.core.base,
  mormot.core.os,
  mormot.core.buffers,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.datetime,
  mormot.core.variants,
  mormot.core.data,
  mormot.core.perf,
  mormot.core.rtti,
  mormot.core.json,
  mormot.core.log,
  mormot.core.threads,
  mormot.core.interfaces,
  mormot.db.core,
  mormot.orm.base,
  mormot.orm.core,
  mormot.orm.rest,
  mormot.soa.core,
  mormot.soa.client,
  mormot.rest.core,
  mormot.rest.client,
  mormot.rest.server;



{ ***************** TInjectableObjectRest Service Implementation Parent Class }

type
  TServiceFactoryServer = class;

  /// service implementation class, with direct access on the associated
  // TServiceFactoryServer/TRestServer instances
  // - allow dependency injection aka SOLID DI/IoC by the framework using
  // inherited TInjectableObject.Resolve() methods
  // - allows direct access to the underlying ORM using its Server method
  // - this class will allow Server instance access outside the scope of
  // remote SOA execution, e.g. when a DI is performed on server side: it
  // is therefore a better alternative to ServiceRunningContext.Factory,
  // ServiceRunningContext.Factory.RestServer or ServiceRunningContext.Request.Server
  TInjectableObjectRest = class(TInjectableObject)
  protected
    fFactory: TServiceFactoryServer;
    fServer: TRestServer;
  public
    /// initialize an instance, defining associated dependencies
    // - the resolver may be e.g. a TServiceContainer
    // - once the DI/IoC is defined, will call the AutoResolve() protected method
    // - as called by  TServiceFactoryServer.CreateInstance
    constructor CreateWithResolverAndRest(aResolver: TInterfaceResolver;
      aFactory: TServiceFactoryServer; aServer: TRestServer;
      aRaiseEServiceExceptionIfNotFound: boolean = true); virtual;
    /// access to the associated interface factory
    // - this property will be injected by TServiceFactoryServer.CreateInstance,
    // so may be nil if the instance was created outside the SOA context
    property Factory: TServiceFactoryServer
      read fFactory;
    /// access of the associated REST Server, e.g. to its ORM methods
    // - slightly faster than Factory.RestServer
    // - this value will be injected by TServiceFactoryServer.CreateInstance,
    // so may be nil if the instance was created outside the SOA context
    property Server: TRestServer
      read fServer;
  end;

  /// class-reference type (metaclass) of a TInjectableObjectRest type
  TInjectableObjectRestClass = class of TInjectableObjectRest;


{ ***************** TServiceFactoryServer Service Provider }

  /// server-side service provider uses this to store one internal instance
  // - used by TServiceFactoryServer in sicClientDriven, sicPerSession,
  // sicPerUser or sicPerGroup mode
  TServiceFactoryServerInstance = record
    /// the internal Instance ID, as remotely sent in "id":1
    InstanceID: TID;
    /// Ctxt.TickCount64 shr 10 set during the last access of this instance
    LastAccessTix10: cardinal;
    /// the associated client session ID
    Session: cardinal;
    /// the implementation instance itself
    Instance: TInterfacedObject;
  end;
  PServiceFactoryServerInstance = ^TServiceFactoryServerInstance;

  /// server-side service provider uses this to store its internal instances
  // - used by TServiceFactoryServer in sicClientDriven, sicPerSession,
  // sicPerUser or sicPerGroup mode
  TServiceFactoryServerInstanceDynArray = array of TServiceFactoryServerInstance;

  /// callback called before any interface-method service execution to allow
  // its execution
  // - see Ctxt.Service, Ctxt.ServiceMethodIndex and Ctxt.ServiceParameters
  // to identify the executed method context
  // - Method parameter will help identify easily the corresponding method, and
  // will contain in fact PServiceMethod(Ctxt.ServiceMethod)^
  // - should return TRUE if the method can be executed
  // - should return FALSE if the method should not be executed, and set the
  // corresponding error to the supplied context e.g.
  // ! Ctxt.Error('Unauthorized method',HTTP_NOTALLOWED);
  // - i.e. called by TRestServerUriContext.InternalExecuteSoaByInterface
  TOnServiceCanExecute = function(Ctxt: TRestServerUriContext;
    const Method: TInterfaceMethod): boolean of object;

  /// callbacked used by TServiceFactoryServer.RunOnAllInstances method
  TOnServiceFactoryServerOne = function(Sender: TServiceFactoryServer;
    var Instance: TServiceFactoryServerInstance; var Opaque): integer of object;

  /// a service provider implemented on the server side
  // - each registered interface has its own TServiceFactoryServer instance,
  // available as one TServiceContainerServer item from TRest.Services property
  // - will handle the implementation class instances of a given interface
  // - by default, all methods are allowed to execution: you can call AllowAll,
  // DenyAll, Allow or Deny in order to specify your exact security policy
  TServiceFactoryServer = class(TServiceFactoryServerAbstract)
  protected
    fRestServer: TRestServer; // just a transtyped fResolver value
    fInstance: TServiceFactoryServerInstanceDynArray;
    fInstances: TDynArrayLocked;
    fInstanceCurrentID: TID;
    fInstanceCounter: cardinal;
    fInstanceTimeOut: cardinal;
    fInstanceDeprecatedTix10, fInstanceGCDeprecatedTix10: cardinal;
    fInstanceGC: TSynObjectListLocked; // release refcnt>1 in separated lock
    fStats: TSynMonitorInputOutputObjArray;
    fImplementationClass: TInterfacedClass;
    fImplementationClassKind: (
      ickBlank, ickPersistent, ickInjectable, ickInjectableRest,
      ickFromInjectedResolver, ickFake);
    fCanLog: boolean;
    fImplementationClassInterfaceEntry: PInterfaceEntry;
    fSharedInterface: IInterface;
    fBackgroundThread: TSynBackgroundThreadMethod;
    fOnMethodExecute: TOnServiceCanExecute;
    fOnExecute: TInterfaceMethodExecuteEventDynArray;
    fExecuteLock: TOSLock;
    fExecuteCached: TInterfaceMethodExecuteCachedDynArray;
    procedure SetServiceLogByIndex(const aMethods: TInterfaceFactoryMethodBits;
      const aLogRest: IRestOrm; aLogClass: TOrmServiceLogClass);
    procedure SetTimeoutSecInt(value: cardinal);
    function GetTimeoutSec: cardinal;
    function GetStat(const aMethod: RawUtf8): TSynMonitorInputOutput;
    function GetStats(
      Ctxt: TRestServerUriContext; MethodIndex: PtrInt): TSynMonitorInputOutput;
    function GetInstanceGCCount: integer;
    procedure InstanceFree(Obj: TInterfacedObject);
    procedure InstanceFreeOrGC(Obj: TInterfacedObject);
    function DoInstanceGC(Tix10: cardinal; Final: boolean = false): PtrInt;
    function DoInstanceGCSession(aSessionID: cardinal): integer;
    /// called by ExecuteMethod to append input/output params to Sender.TempTextWriter
    procedure OnLogRestExecuteMethod(Sender: TInterfaceMethodExecuteRaw;
      Step: TInterfaceMethodExecuteEventStep);
    /// this method will create an implementation instance
    // - reference count will be set to one, in order to allow safe passing
    // of the instance into an interface, if AndIncreaseRefCount is TRUE
    // - will handle TInterfacedPersistent and TInjectableObject
    // as expected, if necessary
    function CreateInstance(AndIncreaseRefCount: boolean): TInterfacedObject;
    /// low-level method called from client CacheFlush/_ping_ URI
    function RenewSession(tix10, id: cardinal): integer;
    /// low-level method called when session is finished
    function CloseSession(aSessionID: cardinal): integer;
  public
    /// initialize the service provider on the server side
    // - expect an direct server-side implementation class, which may inherit
    // from plain TInterfacedClass, TInterfacedPersistent if you
    // need an overridden constructor, or TInjectableObject to support DI/IoC
    // - for sicClientDriven, sicPerSession, sicPerUser or sicPerGroup modes,
    // a time out (in seconds) can be defined (default is 30 minutes) - if the
    // specified aTimeOutSec is 0, interface will be forced in sicSingle mode
    // - you should usualy have to call the TRestServer.ServiceRegister()
    // method instead of calling this constructor directly
    constructor Create(aRestServer: TRestServer; aInterface: PRttiInfo;
      aInstanceCreation: TServiceInstanceImplementation;
      aImplementationClass: TInterfacedClass; const aContractExpected: RawUtf8;
      aTimeOutSec: cardinal; aSharedInstance: TInterfacedObject); reintroduce;
    /// release all used memory
    // - e.g. any internal TServiceFactoryServerInstance instances (any shared
    // instance, and all still living instances in sicClientDriven mode)
    destructor Destroy; override;

    /// you can define here an event to allow/deny execution of any method
    // of this service, at runtime
    property OnMethodExecute: TOnServiceCanExecute
      read fOnMethodExecute write fOnMethodExecute;
    /// allow to hook the methods execution
    // - several events could be registered, and will be called directly
    // before and after method execution
    // - if optInterceptInputOutput is defined in Options, then Sender.Input/Output
    // fields will contain the execution data context when Hook is called
    // - see OnMethodExecute if you want to implement security features
    procedure AddInterceptor(const Hook: TOnInterfaceMethodExecute);

    /// retrieve an instance of this interface from the server side
    // - sicShared mode will retrieve the shared instance
    // - sicPerThread mode will retrieve the instance corresponding to the
    // current running thread
    // - all other kind of instance creation will behave the same as sicSingle
    // when accessed directly from this method, i.e. from server side: in fact,
    // on the server side, there is no notion of client, session, user nor group
    // - if ServiceRunningContext.Factory is nil (i.e. if there is no other
    // service context currently associated), this method will also update
    // ServiceRunningContext.Factory, so that the implementation method will be able
    // to access the associated TRestServer instance if needed
    function Get(out Obj): boolean; override;
    /// retrieve the published signature of this interface
    // - is always available on TServiceFactoryServer, but TServiceFactoryClient
    // will be able to retrieve it only if TServiceContainerServer.PublishSignature
    // is set to TRUE (which is not the default setting, for security reasons)
    function RetrieveSignature: RawUtf8; override;
    /// call a given method of this service provider
    // - here Ctxt.ServiceMethod points to the corresponding fInterface.Methods[]
    // (i.e. excluding _free_/_contract_/_signature_ pseudo-methods)
    // - Ctxt.ServiceMethodIndex=0=ord(imFree) will free/release
    // the corresponding aInstanceID - as called  e.g. from
    // $ {"method":"_free_", "params":[], "id":1234}
    // - Ctxt.ServiceParameters is e.g. '[1,2]' i.e. a true JSON array, which
    // will contain the incoming parameters in the same exact order than the
    // corresponding implemented interface method
    // - Ctxt.ID is an optional number, to be used in case of sicClientDriven
    // kind of Instance creation to identify the corresponding client session
    // - returns 200/HTTP_SUCCESS on success, or an HTTP error status, with an
    // optional error message in aErrorMsg
    // - on success, Ctxt.Call.OutBody shall contain a serialized JSON object
    // with one nested result property, which may be a JSON array, containing
    // all "var" or "out" parameters values, and then the method main result -
    // for instance, ExecuteMethod(..,'[1,2]') over ICalculator.Add will return:
    // $ {"result":[3],"id":0}
    // the returned "id" number is the Instance identifier to be used for any later
    // sicClientDriven remote call - or just 0 in case of sicSingle or sicShared
    procedure ExecuteMethod(Ctxt: TRestServerUriContext);
    /// call the supplied aEvent callback for all class instances implementing
    // this service
    // - aEvent should be quick because it is executed with a ReadOnlyLock
    function RunOnAllInstances(const aEvent: TOnServiceFactoryServerOne;
      var aOpaque): integer;
    /// low-level get an implementation Inst.Instance for the given Inst.InstanceID
    // - is called by ExecuteMethod() in sicClientDriven mode
    // - returns -1 on error, or aMethodIndex for successful execution,
    // e.g. 0 after {"method":"_free_".. call
    // - otherwise, fill Inst.Instance with the matching implementation (or nil)
    // - if Hold is set, Hold^ will own a reference to the returned instance,
    // assigned within the fInstances lock: a concurrent "_free_", timeout or
    // session GC would then defer the actual release to the next DoInstanceGC
    function RetrieveInstance(Ctxt: TRestServerUriContext;
      var Inst: TServiceFactoryServerInstance; aMethodIndex, aSession: integer;
      Hold: PInterface = nil): integer;
    /// define the the instance life time-out, in seconds
    function SetTimeoutSec(value: cardinal): TServiceFactoryServerAbstract; override;
    /// log method execution information to a TOrmServiceLog table
    function SetServiceLog(const aMethod: array of RawUtf8;
      const aLogRest: IRestOrm;
      aLogClass: TOrmServiceLogClass = nil): TServiceFactoryServerAbstract; override;

    /// the associated TRestServer instance
    property RestServer: TRestServer
      read fRestServer;
    /// direct access to per-method detailed process statistics
    // - this Stats[] array follows Interface.Methods[] order
    // - see Stat[] property to retrieve information about a method by name
    property Stats: TSynMonitorInputOutputObjArray
      read fStats;
    /// retrieve detailed statistics about a method use
    // - will return a reference to the actual item in Stats[]: caller should
    // not free the returned instance
    property Stat[const aMethod: RawUtf8]: TSynMonitorInputOutput
      read GetStat;
  published
    /// the class type used to implement this interface
    property ImplementationClass: TInterfacedClass
      read fImplementationClass;
    /// the instance life time-out, in seconds
    // - for sicClientDriven, sicPerSession, sicPerUser or sicPerGroup modes
    // - raise an exception for other kind of execution
    // - you can also use the SetTimeOutSec() fluent function instead
    property TimeoutSec: cardinal
      read GetTimeoutSec write SetTimeoutSecInt;
    /// how many instances are currently hosted by this interface
    property InstanceCount: integer
      read fInstances.Count;
    /// how many instances have been created for this interface since startup
    property InstanceCounter: cardinal
      read fInstanceCounter;
    /// how many deprecated instances are currently pending for this interface
    // - is usually 0, unless some pending references are used elsewhere on
    // server side (please ensure your code release interfaces ASAP)
    property InstanceGCCount: integer
      read GetInstanceGCCount;
  end;

var
  /// global mutex used by optExecGlobalLocked and optFreeGlobalLocked
  GlobalInterfaceExecuteMethod: TOSLock;


{ ***************** TServiceContainerServer Services Holder }

type
  /// service definition for master/slave replication notifications subscribe
  // - implemented by TServiceRecordVersion, as used by
  // TRestServer.RecordVersionSynchronizeMasterStart(), and expected by
  // TRestServer.RecordVersionSynchronizeSlaveStart()
  IServiceRecordVersion = interface(IInvokable)
    ['{06A355CA-19EB-4CC6-9D87-7B48967D1D9F}']
    /// will register the supplied callback for the given table
    function Subscribe(const SqlTableName: RawUtf8;
      const revision: TRecordVersion;
      const callback: IServiceRecordVersionCallback): boolean;
  end;

  /// event signature triggerred when a callback instance is released
  // - used by TServiceContainerServer.OnCallbackReleasedOnClientSide
  // and TServiceContainerServer.OnCallbackReleasedOnServerSide event properties
  // - the supplied Instance will be a TInterfacedObjectFakeServer, and the
  // Callback will be a pointer to the corresponding interface value
  // - assigned implementation should be as fast a possible, since this event
  // will be executed in a global lock for all server-side callbacks
  TOnCallbackReleased = procedure(Sender: TServiceContainer;
    Instance: TInterfacedObject; Callback: pointer) of object;

  /// how TServiceContainerServer will handle SOA callbacks
  // - by default, a callback released on the client side will log a warning
  // and continue the execution (relying e.g. on a CallbackReleased() method to
  // unsubscribe the event), but coRaiseExceptionIfReleasedByClient can be
  // defined to raise an EInterfaceFactoryException in this case
  TServiceCallbackOptions = set of (
    coRaiseExceptionIfReleasedByClient);

  /// a services provider class to be used on the server side
  // - this will maintain a list of true implementation classes
  // - inherits from TServiceContainerClientAbstract to allow remote access
  TServiceContainerServer = class(TServiceContainerClientAbstract)
  protected
    fRestServer: TRestServer; // set by Create := fOwner as TRestServer
    fConnectionID: TRestConnectionID;
    fFakeCallbacks: TSynObjectListLocked; // TInterfacedObjectFakeServer instances
    fOnCallbackReleasedOnClientSide: TOnCallbackReleased;
    fOnCallbackReleasedOnServerSide: TOnCallbackReleased;
    fRecordVersionCallback: array of IServiceRecordVersionCallbackDynArray;
    fCallbackNamesSorted: TRawUtf8DynArray;
    fPublishSignature: boolean;
    fCallbackOptions: TServiceCallbackOptions;
    fSessionTimeout: cardinal;
    procedure ClearServiceList; override;
    function AddServiceInternal(aService: TServiceFactory): PtrInt; override;
    // here aFakeInstance are TInterfacedObjectFakeServer instances (not owned)
    procedure ReleaseFakeCallbacks(aConnectionID: TRestConnectionID;
      aSessionID: cardinal);
    procedure FakeCallbackAdd(aFakeInstance: TObject);
    procedure FakeCallbackRemove(aFakeInstance: TObject);
    function GetFakeCallbacksCount: integer;
    procedure SetPublishSignature(value: boolean);
    procedure RecordVersionCallbackNotify(TableIndex: integer;
      Occasion: TOrmOccasion; const DeletedID: TID;
      const DeletedRevision: TRecordVersion; const AddUpdateJson: RawUtf8);
  public
    /// initialize the list
    constructor Create(aOwner: TInterfaceResolver); override;
    /// finalize the service container
    destructor Destroy; override;
    /// method called on the server side to register a service via its
    // interface(s) and a specified implementation class or a shared
    // instance (for sicShared mode)
    // - will add a TServiceFactoryServer instance to the internal list
    // - will raise an exception on error
    // - will return the first of the registered TServiceFactoryServer created
    // on success (i.e. the one corresponding to the first item of the aInterfaces
    // array), or nil if registration failed (e.g. if any of the supplied interfaces
    // is not implemented by the given class)
    // - the same implementation class can be used to handle several interfaces
    // (just as Delphi allows to do natively)
    function AddImplementation(aImplementationClass: TInterfacedClass;
      const aInterfaces: array of PRttiInfo;
      aInstanceCreation: TServiceInstanceImplementation;
      aSharedImplementation: TInterfacedObject;
      const aContractExpected: RawUtf8): TServiceFactoryServer;
    /// initialize and register a server-side interface callback instance
    procedure GetFakeCallback(Ctxt: TRestServerUriContext;
      ParamInterfaceRtti: TRttiCustom; FakeID: PtrInt; out Obj);
    /// low-level method called from client root/cacheflush/_ping_ URI
    // - returns the number of renewed instances
    function ClientSessionRenew(Ctxt: TRestServerUriContext): integer;
    /// low-level method called from client root/cacheflush/_callback_ URI
    procedure ClientFakeCallbackRelease(Ctxt: TRestServerUriContext);
    /// low-level method called from client root/cacheflush/_replaceconn_ URI
    // - returns the number of SOA callbacks changed
    // - with Ctxt supplied, only restore callbacks from its own session
    // - an explicit unregister is final, even if the service kept a reference
    function ClientReplaceConnectionID(old, new: TRestConnectionID;
      Ctxt: TRestServerUriContext = nil): integer;
    /// purge a fake callback from the internal list
    // - called e.g. by ClientFakeCallbackRelease() or
    // RemoveFakeCallbackOnConnectionClose()
    procedure RemoveFakeCallback(FakeObj: TObject; {TInterfacedObjectFakeServer}
      Ctxt: TRestServerUriContext);
    /// release callbacks, or suspend them until reconnection or session expiry
    procedure RemoveFakeCallbackOnConnectionClose(aConnectionID: TRestConnectionID);
    /// class method able to check if a given server-side callback event fake
    // instance has been released on the client side
    // - may be used to automatically purge a list of subscribed callbacks,
    // e.g. before trigerring the interface instance, and avoid an exception
    // - can optionally append the callback class instance information to
    // a local ShortString variable, e.g. for logging/debug purposes
    class function CallbackReleasedOnClientSide(const callback: IInterface;
      callbacktext: PShortString = nil): boolean; overload;
    /// class method able to associate an Opaque pointer to a fake callback
    // - allow to avoid a lookup in an array e.g. when a callback is released
    class procedure CallbackSetOpaque(const callback: IInterface;
      Opaque: pointer);
    /// class method able to associate an Opaque pointer to a fake callback
    class function CallbackGetOpaque(const callback: IInterface): pointer;
    /// register a callback interface which will be called each time a write
    // operation is performed on a given TOrm with a TRecordVersion field
    // - called e.g. by TRestServer.RecordVersionSynchronizeSubscribeMaster
    function RecordVersionSynchronizeSubscribeMaster(
      TableIndex: integer; RecordVersion: TRecordVersion;
      const SlaveCallback: IServiceRecordVersionCallback): boolean;
    /// notify any TRecordVersion callback for a table Add/Update from a
    // TDocVariant content
    // - used e.g. by TRestStorageMongoDB.DocFromJson()
    procedure RecordVersionNotifyAddUpdate(Occasion: TOrmOccasion;
      TableIndex: integer; const Document: TDocVariantData); overload;
    /// notify any TRecordVersion callback for a table Add/Update from a
    // TJsonObjectDecoder content
    // - used e.g. by TRestStorageMongoDB.DocFromJson()
    procedure RecordVersionNotifyAddUpdate(Occasion: TOrmOccasion;
      TableIndex: integer; const Decoder: TJsonObjectDecoder); overload;
    /// notify any TRecordVersion callback for a table Delete
    procedure RecordVersionNotifyDelete(TableIndex: integer;
      const ID: TID; const Revision: TRecordVersion);
    /// make some garbage collection when session is finished
    // - return the number of instances released during this process
    function OnCloseSession(aSessionID: cardinal): integer; virtual;
    /// log method execution information to a TOrmServiceLog table
    // - TServiceFactoryServer.SetServiceLog() will be called for all registered
    // interfaced-based services of this container
    // - will write to the specified aLogRest instance, and will disable
    // writing if aLogRest is nil
    // - will write to a (inherited) TOrmServiceLog table, as available in
    // TRest's model, unless a dedicated table is specified as aLogClass
    // - you could specify a CSV list of method names to be excluded from logging
    // (containing e.g. a password or a credit card number), containing either
    // the interface name (as 'ICalculator.Add'), or not (as 'Add')
    procedure SetServiceLog(const aLogRest: IRestOrm;
      aLogClass: TOrmServiceLogClass = nil;
      const aExcludedMethodNamesCsv: RawUtf8 = '');
    /// defines if the "method":"_signature_" or /root/Interface._signature
    // pseudo method is available to retrieve the whole interface signature,
    // encoded as a JSON object
    // - is set to FALSE by default, for security reasons: only "_contract_"
    // pseudo method is available - see TServiceContainer.ContractExpected
    property PublishSignature: boolean
      read fPublishSignature write SetPublishSignature;
    /// the default TServiceFactoryServer.TimeoutSec value
    // - default is 30 minutes
    // - you can customize each service using its corresponding TimeoutSec property
    property SessionTimeout: cardinal
      read fSessionTimeout write fSessionTimeout;
    /// this event will be launched when a callback interface is notified as
    // relased on the Client side
    // - as an alternative, you may define the following method on the
    // registration service interface type, which will be called when a
    // callback registered via this service is released (e.g. to unsubscribe
    // the callback from an interface list, via InterfaceArrayDelete):
    // ! procedure CallbackReleased(const callback: IInvokable; const interfaceName: RawUtf8);
    property OnCallbackReleasedOnClientSide: TOnCallbackReleased
      read fOnCallbackReleasedOnClientSide;
    /// this event will be launched when a callback interface is relased on
    // the Server side
    property OnCallbackReleasedOnServerSide: TOnCallbackReleased
      read fOnCallbackReleasedOnServerSide;
    /// defines how SOA callbacks will be handled
    property CallbackOptions: TServiceCallbackOptions
      read fCallbackOptions write fCallbackOptions;
  published
    /// how many interface callbackas are currently registered
    property FakeCallbacksCount: integer
      read GetFakeCallbacksCount;
  end;


{ ***************** Asynchronous REST Synchronisation Classes }

type
  /// this class implements a service, which may be called to push notifications
  // for master/slave replication
  // - as used by TRestServer.RecordVersionSynchronizeMasterStart(), and
  // expected by TRestServer.RecordVersionSynchronizeSlaveStart()
  TServiceRecordVersion = class(TInjectableObjectRest, IServiceRecordVersion)
  public
    /// will register the supplied callback for the given table
    function Subscribe(const SqlTableName: RawUtf8;
      const revision: TRecordVersion;
      const callback: IServiceRecordVersionCallback): boolean;
   end;

  /// this class implements a callback interface, able to write all remote ORM
  // notifications to the local DB
  // - could be supplied as callback parameter, possibly via WebSockets
  // transmission, to TRestServer.RecordVersionSynchronizeSubscribeMaster()
  TServiceRecordVersionCallback = class(TInterfacedCallback,
    IServiceRecordVersionCallback)
  protected
    fTable: TOrmClass;
    fTableIndex: PtrInt;
    fRecordVersionField: TOrmPropInfoRttiRecordVersion;
    fBatch: TRestBatch;
    fSlave: TRestServer; // fRest is master remote access
    fOnNotify: TOnBatchWrite;
    // local TOrmTableDeleted.ID follows current Model -> pre-compute offset
    fTableDeletedIDOffset: Int64;
    procedure SetCurrentRevision(const Revision: TRecordVersion;
      Event: TOrmOccasion);
  public
    /// initialize the instance able to apply callbacks for a given table on
    // a local slave REST server from a remote master REST server
    // - the optional low-level aOnNotify callback will be triggerred for each
    // incoming notification, to track the object changes in real-time
    constructor Create(aSlave: TRestServer; aMaster: TRestClientUri;
      aTable: TOrmClass; const aOnNotify: TOnBatchWrite); reintroduce;
    /// finalize this callback instance
    destructor Destroy; override;
    /// this event will be raised on any Add on a versioned record
    procedure Added(const NewContent: RawJson); virtual;
    /// this event will be raised on any Update on a versioned record
    procedure Updated(const ModifiedContent: RawJson); virtual;
    /// this event will be raised on any Delete on a versioned record
    procedure Deleted(const ID: TID; const Revision: TRecordVersion); virtual;
    /// match TInterfaceFactory.MethodIndexCurrentFrameCallback signature,
    // so that TRestHttpClientWebsockets.CallbackRequest will call it
    // - it will create a temporary TRestBatch for the whole "jumbo frame"
    procedure CurrentFrame(isLast: boolean); virtual;
    /// low-level event handler triggerred by Added/Updated/Deleted methods
    property OnNotify: TOnBatchWrite
      read fOnNotify write fOnNotify;
  end;


const
  ORMVERSION_DELETEID_SHIFT = 58;
  ORMVERSION_DELETEID_RANGE = Int64(1) shl ORMVERSION_DELETEID_SHIFT;


implementation

uses
  mormot.orm.server;


{ ***************** TInjectableObjectRest Service Implementation Parent Class }

{ TInjectableObjectRest }

constructor TInjectableObjectRest.CreateWithResolverAndRest(
  aResolver: TInterfaceResolver; aFactory: TServiceFactoryServer;
  aServer: TRestServer; aRaiseEServiceExceptionIfNotFound: boolean);
begin
  fFactory := aFactory; // may be needed by overriden Create: set before
  fServer := aServer;
  CreateWithResolver(aResolver, aRaiseEServiceExceptionIfNotFound);
end;


{ ***************** TServiceFactoryServer Service Provider }

{ TServiceFactoryServer }

constructor TServiceFactoryServer.Create(aRestServer: TRestServer;
  aInterface: PRttiInfo; aInstanceCreation: TServiceInstanceImplementation;
  aImplementationClass: TInterfacedClass; const aContractExpected: RawUtf8;
  aTimeOutSec: cardinal; aSharedInstance: TInterfacedObject);
begin
  // extract RTTI from the interface
  fExecuteLock.Init;
  fInstanceGC := TSynObjectListLocked.Create({ownobjects=}false);
  fRestServer := aRestServer;
  inherited Create(aRestServer, aInterface, aInstanceCreation, aContractExpected);
  if fRestServer.MethodAddress(ShortString(InterfaceUri)) <> nil then
    EServiceException.RaiseUtf8(
      '%.Create: I% URI already exposed by %.% published method',
      [self, InterfaceUri, fRestServer, InterfaceUri]);
  fCanLog := not IsEqualGuid(fInterface.InterfaceGuid^, ISynLogCallback);
  fImplementationClass := aImplementationClass;
  if fImplementationClass.InheritsFrom(TInterfacedObjectFake) then
  begin
    fImplementationClassKind := ickFake;
    if aSharedInstance = nil then
      EServiceException.RaiseUtf8('%.Create: no Shared Instance for %/I%',
        [self, fImplementationClass, fInterfaceUri]);
    if (aSharedInstance as TInterfacedObjectFake).
        Factory.InterfaceRtti.Info <> aInterface then
      EServiceException.RaiseUtf8(
        '%.Create: shared % instance does not implement I%',
        [self, fImplementationClass, fInterfaceUri]);
  end
  else
  begin
    if fRestServer.Services.Implements(fInterface.InterfaceRtti.Info) then
      fImplementationClassKind := ickFromInjectedResolver
    else if fImplementationClass.InheritsFrom(TInjectableObjectRest) then
      fImplementationClassKind := ickInjectableRest
    else if fImplementationClass.InheritsFrom(TInjectableObject) then
      fImplementationClassKind := ickInjectable
    else if fImplementationClass.InheritsFrom(TInterfacedPersistent) then
      fImplementationClassKind := ickPersistent;
    fImplementationClassInterfaceEntry := fImplementationClass.
      GetInterfaceEntry(fInterface.InterfaceGuid^);
    if fImplementationClassInterfaceEntry = nil then
      EServiceException.RaiseUtf8('%.Create: % does not implement I%',
        [self, fImplementationClass, fInterfaceUri]);
  end;
  if (fInterface.MethodIndexCallbackReleased >= 0) and
     (InstanceCreation <> sicShared) then
    EServiceException.RaiseUtf8(
      '%.Create: I%() should be run as sicShared for CallbackReleased method', [self,
      fInterface.Methods[fInterface.MethodIndexCallbackReleased].InterfaceDotMethodName]);
  // initialize the shared instance or client driven parameters
  case InstanceCreation of
    sicShared:
      begin
        if aSharedInstance = nil then
          fSharedInstance := CreateInstance(false)
        else if aSharedInstance.InheritsFrom(fImplementationClass) then
          fSharedInstance := aSharedInstance
        else
          EServiceException.RaiseUtf8(
            '%.Create: % shared instance does not inherit from %',
            [self, aSharedInstance, fImplementationClass]);
        if fImplementationClassKind <> ickFake then
          if (fSharedInstance = nil) or
             not GetInterfaceFromEntry(fSharedInstance,
               fImplementationClassInterfaceEntry, fSharedInterface) then
            EServiceException.RaiseUtf8(
              '%.Create: % is no implementation of I%',
              [self, fSharedInstance, fInterfaceUri]);
      end;
    sicClientDriven,
    sicPerSession,
    sicPerUser,
    sicPerGroup,
    sicPerThread:
      if (aTimeOutSec = 0) and
         (InstanceCreation <> sicPerThread) then
        fInstanceCreation := sicSingle
      else
      begin
        // only instances list is protected, since client calls shall be pipelined
        fInstances.DynArray.InitSpecific(
          TypeInfo(TServiceFactoryServerInstanceDynArray),
          fInstance, ptQWord, @fInstances.Count);
        // fInstance[] are compared/sorted by InstanceID: TID/ptQWord
        fInstanceTimeOut := aTimeOutSec;
      end;
  end;
  SetLength(fStats, fInterface.MethodsCount);
  fMethods := [mGET, mPOST]; // use SetMethods() to customize
  // prepare some reusable execution context (avoid most memory allocations)
  TInterfaceMethodExecuteCached.Prepare(fInterface, fExecuteCached);
end;

procedure TServiceFactoryServer.SetTimeoutSecInt(value: cardinal);
begin
  if (self = nil) or
     (InstanceCreation in SERVICE_IMPLEMENTATION_NOID) then
    EServiceException.RaiseUtf8('%.SetTimeoutSecInt(%) with %',
      [self, value, ToText(InstanceCreation)^]);
  fInstanceTimeOut := value;
end;

function TServiceFactoryServer.SetTimeoutSec(
  value: cardinal): TServiceFactoryServerAbstract;
begin
  SetTimeoutSecInt(value);
  result := self;
end;

function TServiceFactoryServer.GetTimeoutSec: cardinal;
begin
  if (self = nil) or
     (InstanceCreation in SERVICE_IMPLEMENTATION_NOID) then
    result := 0
  else
    result := fInstanceTimeout;
end;

function TServiceFactoryServer.GetStat(
  const aMethod: RawUtf8): TSynMonitorInputOutput;
begin
  result := fStats[fInterface.CheckMethodIndex(aMethod)];
end;

function TServiceFactoryServer.GetStats(
  Ctxt: TRestServerUriContext; MethodIndex: PtrInt): TSynMonitorInputOutput;
begin
  result := nil;
  if (MethodIndex < 0) or
     not (mlInterfaces in fRestServer.StatLevels) then
    exit;
  result := fStats[MethodIndex];
  if result = nil then
  begin
    fRestServer.Stats.Lock;
    try
      result := fStats[MethodIndex];
      if result = nil then
      begin
        result := TSynMonitorInputOutput.Create(
          Ctxt.ServiceMethod^.InterfaceDotMethodName);
        fStats[MethodIndex] := result;
      end;
    finally
      fRestServer.Stats.UnLock;
    end;
  end;
  result.Processing := true;
end;

function TServiceFactoryServer.GetInstanceGCCount: integer;
begin
  result := fInstanceGC.Count;
end;

destructor TServiceFactoryServer.Destroy;
var
  endtix: cardinal;
  i: PtrInt;
begin
  // clean up any pending implementation instances
  endtix := GetTickSec + 5; // paranoid wait for refcnt=1 from services
  repeat
    DoInstanceGC(0);
    if fInstanceGC.Count = 0 then
      break;
    SleepHiRes(1);
    if GetTickSec > endtix then
    begin
      fRestServer.InternalLog('%.Destroy: I% InstanceGC.Count=% timeout  - ' +
        'you should fix your implementation to release its dependencies',
        [ClassType, InterfaceUri, fInstanceGC.Count], sllWarning);
      DoInstanceGC(0, {final=}true); // may GPF but at least won't leak memory
      break;
    end;
  until false;
  fInstanceGC.Free;
  if fInstances.Count > 0 then
  begin
    fRestServer.InternalLog('%.Destroy: finalize % I% %',
      [ClassType, fInstances.Count, InterfaceUri, ToText(fInstanceCreation)^]);
    for i := 0 to fInstances.Count - 1 do
      InstanceFree(fInstance[i].Instance);
  end;
  // finalize service execution context
  FreeAndNil(fBackgroundThread);
  ObjArrayClear(fStats, true);
  ObjArrayClear(fExecuteCached); // before inherited Destroy
  inherited Destroy;
  fExecuteLock.Done;
end;

function TServiceFactoryServer.DoInstanceGC(Tix10: cardinal; Final: boolean): PtrInt;
var
  obj: TInterfacedObject;
  pending: TPointerDynArray;
  ndx: TIntegerDynArray;
  n: integer; // not PtrInt
  i: PtrInt;
begin
  result := 0;
  if fInstanceGC.Count = 0 then
    exit;
  // delete when RefCount = 1 (for optFreeInMainThread/PerInterfaceThread)
  fInstanceGC.Safe.WriteLock;
  try
    if (Tix10 <> 0) and // 0 from Destroy
       (fInstanceGCDeprecatedTix10 = Tix10) then
      exit;
    fInstanceGCDeprecatedTix10 := Tix10;
    n := 0;
    for i := 0 to fInstanceGC.Count - 1 do
    begin
      obj := fInstanceGC.List[i];
      if Final or
         (obj.RefCount = 1) then
        AddInteger(ndx, n, i);
    end;
    if n = 0 then
      exit;
    SetLength(pending, n);
    for i := 0 to n - 1 do
      pending[i] := fInstanceGC.List[ndx[i]];
    fInstanceGC.DeleteSeveral(pointer(ndx), n);
  finally
    fInstanceGC.Safe.WriteUnLock;
  end;
  // release from last to first and outside fInstanceGC.Safe lock
  result := n;
  for i := n - 1 downto 0 do
    InstanceFree(pending[i]); // may run in a background thread - intercept except
  fRestServer.InternalLog('%.DoInstanceGC=% for I% %',
    [ClassType, result, InterfaceUri, ToText(fInstanceCreation)^]);
end;

procedure TServiceFactoryServer.InstanceFree(Obj: TInterfacedObject);

  procedure DoRelease;
  var
    start, stop: Int64;
    timeout: boolean;
  begin
    timeout := (optFreeTimeout in fAnyOptions) and
               (fRestServer.ServiceReleaseTimeoutMicrosec > 0) and
               (sllWarning in fRestServer.LogLevel);
    if timeout then // track any unexpected slow instance release
      QueryPerformanceMicroSeconds(start);
    IInterface(Obj)._Release;
    if not timeout then
      exit;
    QueryPerformanceMicroSeconds(stop);
    dec(stop, start{%H-});
    if stop > fRestServer.ServiceReleaseTimeoutMicrosec then
      fRestServer.LogFamily.Add.Log(sllWarning, '%.InstanceFree: I%._Release took %',
        [ClassType, InterfaceUri, MicroSecToString(stop)], self);
  end;

begin
  if Obj <> nil then
  try
    if (optFreeInMainThread in fAnyOptions) and
       (GetCurrentThreadID <> MainThreadID) then
      BackgroundExecuteInstanceRelease(Obj, nil)
    else if (optFreeInPerInterfaceThread in fAnyOptions) and
            Assigned(fBackgroundThread) then
      BackgroundExecuteInstanceRelease(Obj, fBackgroundThread)
    else if optFreeGlobalLocked in fAnyOptions then
    begin
      GlobalInterfaceExecuteMethod.Lock;
      try
        DoRelease;
      finally
        GlobalInterfaceExecuteMethod.UnLock;
      end;
    end
    else if optFreeLockedPerInterface in fAnyOptions then
    begin
      fExecuteLock.Lock;
      try
        DoRelease;
      finally
        fExecuteLock.UnLock;
      end;
    end
    else
      DoRelease;
  except
    on E: Exception do
      fRestServer.InternalLog('%.InstanceFree: ignored % exception ' +
        'during I%._Release', [PClass(self)^, PClass(E)^, InterfaceUri], sllDebug);
  end;
end;

procedure TServiceFactoryServer.InstanceFreeOrGC(Obj: TInterfacedObject);
begin
  if Obj <> nil then
    if (optFreeDelayed in fAnyOptions) or
       (Obj.RefCount > 1) then // RefCount>1 if still used on server side
      fInstanceGC.Add(Obj) // delay the actual release
    else
      InstanceFree(Obj);   // immediate _Release - maybe on specific thread
end;

function TServiceFactoryServer.DoInstanceGCSession(aSessionID: cardinal): integer;
var
  i: PtrInt;
  n: integer; // not PtrInt
  ndx: TIntegerDynArray;
begin
  result := 0;
  fInstances.Safe.WriteLock;
  try
    n := 0;
    for i := 0 to fInstances.Count - 1 do
      if fInstance[i].Session = aSessionID then
        AddInteger(ndx, n, i);
    if n = 0 then
      exit;
    // keep the existing lock order and prevent release before compaction
    fInstanceGC.Safe.WriteLock;
    try
      try
        for i := n - 1 downto 0 do // preserve the previous queue order
        begin
          fInstanceGC.Add(fInstance[ndx[i]].Instance);
          inc(result);
        end;
      finally
        // if Add() raised, remove only the successfully queued suffix
        if result <> 0 then
          fInstances.DynArray.DeleteSeveral(@ndx[n - result], result);
      end;
    finally
      fInstanceGC.Safe.WriteUnLock;
    end;
  finally
    fInstances.Safe.WriteUnLock;
  end;
  // eventually released on next fInstanceGCDeprecatedTix10 round
end;

function TServiceFactoryServer.Get(out Obj): boolean;
var
  Inst: TServiceFactoryServerInstance;
begin
  result := false;
  if self = nil then
    exit;
  case fInstanceCreation of
    sicShared:
      if fSharedInterface <> nil then
      begin
        // copy implementation interface
        IInterface(Obj) := fSharedInterface;
        result := true;
      end;
    sicPerThread:
      begin
        // use SERVICE_PSEUDO_METHOD_COUNT to create an instance if none
        Inst.Instance := nil;
        Inst.InstanceID := PtrUInt(GetCurrentThreadId);
        if (RetrieveInstance(nil, Inst, SERVICE_PSEUDO_METHOD_COUNT, 0) >= 0) and
           (Inst.Instance <> nil) then
          result := GetInterfaceFromEntry(Inst.Instance,
            fImplementationClassInterfaceEntry, Obj);
      end;
  else
    begin
      // no user/group/session on pure server-side -> always sicSingle
      Inst.Instance := CreateInstance(false);
      if Inst.Instance <> nil then
        result := GetInterfaceFromEntry(Inst.Instance,
          fImplementationClassInterfaceEntry, Obj);
    end;
  end;
  if result then
    with PServiceRunningContext(PerThreadRunningContextAddress)^ do
      if Factory = nil then
        Factory := self;
end;

function TServiceFactoryServer.RetrieveSignature: RawUtf8;
begin
  if self = nil then
    FastAssignNew(result)
  else
    result := fContract; // just return the current value
end;

function TServiceFactoryServer.RenewSession(tix10, id: cardinal): integer;
var
  n: integer;
  P: PServiceFactoryServerInstance;
begin
  result := 0;
  fInstances.Safe.ReadLock;
  try
    P := pointer(fInstance);
    if P = nil then
      exit;
    n := fInstances.Count;
    repeat
      if P^.Session = id then
      begin
        P^.LastAccessTix10 := tix10;
        inc(result);
      end;
      inc(P);
      dec(n);
    until n = 0;
  finally
    fInstances.Safe.ReadUnLock;
  end;
end;

function TServiceFactoryServer.CloseSession(aSessionID: cardinal): integer;
var
  inst: TServiceFactoryServerInstance;
begin
  result := 0;
  case InstanceCreation of
    sicPerSession:
      begin
        // trigger "_free_" pseudo-method call on this session instance
        inst.InstanceID := aSessionID; // O(log(n)) search
        if RetrieveInstance(nil, inst, ord(imFree), aSessionID) >= 0 then
          inc(result);
      end;
    sicClientDriven:
      // should be eventually released if not properly notified by the client
      result := DoInstanceGCSession(aSessionID);
  end;
end;

function TServiceFactoryServer.RunOnAllInstances(
  const aEvent: TOnServiceFactoryServerOne; var aOpaque): integer;
var
  i: integer;
  P: PServiceFactoryServerInstance;
begin
  result := 0;
  if (self = nil) or
     (not Assigned(aEvent)) or
     (fInstances.Count = 0) then
    exit;
  fInstances.Safe.ReadLock;
  try
    P := pointer(fInstance);
    for i := 1 to fInstances.Count do
    begin
      inc(result, aEvent(self, P^, aOpaque));
      inc(P);
    end;
  finally
    fInstances.Safe.ReadUnLock;
  end;
end;

function TServiceFactoryServer.RetrieveInstance(Ctxt: TRestServerUriContext;
  var Inst: TServiceFactoryServerInstance; aMethodIndex, aSession: integer;
  Hold: PInterface): integer;

  procedure AddNew;
  var
    P: PServiceFactoryServerInstance;
    added: boolean;
    i: PtrInt;
  begin
    Inst.Session := aSession;
    Inst.Instance := CreateInstance({andincrefcnt=}true);
    if Inst.Instance = nil then
      exit;
    result := aMethodIndex; // notify caller
    fInstances.Safe.WriteLock;
    try
      if Inst.InstanceID = 0 then
      begin
        // new sicClientDriven instance
        inc(fInstanceCurrentID);
        Inst.InstanceID := fInstanceCurrentID;
      end;
      i := fInstances.DynArray.FastLocateOrAddSorted(Inst, @added);
      if added then
        inc(fInstanceCounter)
      else
      begin // handle paranoid race condition 
        P := @fInstance[i];
        fRestServer.InternalLog('%.RetrieveInstance: I% instance added in ' +
          'background', [ClassType, fInterfaceUri], sllWarning);
        InstanceFree(Inst.Instance); // revert CreateInstance() above
        P^.LastAccessTix10 := Inst.LastAccessTix10;
        Inst.Instance := P^.Instance;
      end;
      if Hold <> nil then
        Hold^ := Inst.Instance; // within the lock
    finally
      fInstances.Safe.WriteUnLock;
    end;
    if sllDebug in fRestServer.LogLevel then
      fRestServer.LogFamily.Add.Log(sllDebug,
        '%.RetrieveInstance: new I%(%) % instance (id=%) count=%',
        [ClassType, fInterfaceUri, pointer(Inst.Instance),
         ToText(fInstanceCreation)^, Inst.InstanceID, fInstances.Count], self);
  end;

  procedure DeleteDeprecated;
  var
    i: PtrInt;
    tix10: cardinal;
    P: PServiceFactoryServerInstance;
  begin
    fInstances.Safe.WriteLock;
    try
      if fInstanceDeprecatedTix10 = Inst.LastAccessTix10 then
        exit;
      fInstanceDeprecatedTix10 := Inst.LastAccessTix10;
      tix10 := Inst.LastAccessTix10 - fInstanceTimeout;
      if integer(tix10) > 0 then // tix<0 when booted sooner than the timeout
        for i := fInstances.Count - 1 downto 0 do // downto for proper Delete(i)
        begin
          P := @fInstance[i]; // fInstance[i] due to Delete(i) below
          if P^.LastAccessTix10 >= tix10 then
            continue;
          if sllInfo in fRestServer.LogLevel then
            fRestServer.LogFamily.Add.Log(sllInfo, 'RetrieveInstance: ' +
              'deleted I% % instance (id=%) after % minutes timeout',
              [ClassType, fInterfaceUri, P^.Instance, P^.InstanceID,
               fInstanceTimeOut div 60], self);
          InstanceFreeOrGC(P^.Instance); // Free or fInstanceGC.Add()
          fInstances.DynArray.Delete(i);
        end;
    finally
      fInstances.Safe.WriteUnLock;
    end;
  end;

var
  ndx: integer; // should be integer for FastLocateSorted(i)
  P: PServiceFactoryServerInstance;
begin
  result := -1;
  Inst.LastAccessTix10 := Ctxt.TickCount64 shr 10; // 1 second resolution
  // every second, check and release any deprecated instance(s)
  if (fInstanceTimeout <> 0) and
     (fInstances.Count > 0) and
     (fInstanceDeprecatedTix10 <> Inst.LastAccessTix10) then
    DeleteDeprecated;
  if (fInstanceGC.Count > 0) and
     (Inst.LastAccessTix10 <> fInstanceGCDeprecatedTix10) then
    DoInstanceGC(Inst.LastAccessTix10); // try every second if refcount=1 now
  // imFree has a specific behavior
  if aMethodIndex = ord(imFree) then
  begin
    // {"method":"_free_", "params":[], "id":1234}
    Inst.Instance := nil;
    fInstances.Safe.WriteLock;
    try
      if fInstances.DynArray.FastLocateSorted(Inst.InstanceID, ndx) then
      begin
        Inst.Instance := fInstance[ndx].Instance;
        fInstances.DynArray.Delete(ndx);
        result := aMethodIndex; // notify caller
      end;
    finally
      fInstances.Safe.WriteUnLock;
    end;
    InstanceFreeOrGC(Inst.Instance);
    exit;
  end;
  // now create or retrieve the instance
  if Inst.InstanceID = 0 then
  begin
    // initialize a new sicClientDriven instance
    if (InstanceCreation = sicClientDriven) and
       ((cardinal(aMethodIndex - SERVICE_PSEUDO_METHOD_COUNT)
          < cardinal(fInterface.MethodsCount)) or
        (aMethodIndex = ord(imInstance))) then
      AddNew;
    exit;
  end;
  // O(log(n)) binary search of the instance corresponding to Inst.InstanceID
  if fInstances.Count > 0 then
  begin
    // non-blocking regular retrieval of any existing TInterfacedObject
    fInstances.Safe.ReadLock;
    if fInstances.DynArray.FastLocateSorted(Inst.InstanceID, ndx) then
    begin
      P := @fInstance[ndx];
      P^.LastAccessTix10 := Inst.LastAccessTix10;
      Inst.Instance := P^.Instance;
      if Hold <> nil then
        Hold^ := Inst.Instance; // within the lock
      result := aMethodIndex; // notify caller
    end;
    fInstances.Safe.ReadUnLock;
    if result >= 0 then
      exit;
  end;
  // new TInterfacedObject corresponding to this session/user/group/thread
  if (InstanceCreation <> sicClientDriven) and
     (cardinal(aMethodIndex - SERVICE_PSEUDO_METHOD_COUNT) <
      cardinal(fInterface.MethodsCount)) then
    AddNew;
end;

function TServiceFactoryServer.CreateInstance(
  AndIncreaseRefCount: boolean): TInterfacedObject;
var
  dummyObj: pointer;
begin
  case fImplementationClassKind of
    ickPersistent:
      result := TInterfacedPersistentClass(fImplementationClass).Create;
    ickInjectable:
      result := TInjectableObjectClass(
        fImplementationClass).CreateWithResolver(fResolver, true);
    ickInjectableRest:
      result := TInjectableObjectRestClass(fImplementationClass).
        CreateWithResolverAndRest(fResolver, self, fRestServer, true);
    ickFromInjectedResolver: // from fRestServer.Service.Implements()
      begin
        dummyObj := nil;
        if not TServiceContainerServer(fRestServer.Services).TryResolveImplements(
            fInterface.InterfaceRtti.Info, dummyObj) then
          EInterfaceFactory.RaiseUtf8(
           'ickFromInjectedResolver: TryResolve(%) failed', [fInterface.InterfaceName]);
        result := TInterfacedObject(ObjectFromInterface(IInterface(dummyObj)));
        // RefCount=1 after TryResolve() -> adjust
        dec(TInjectableObjectRest(result).fRefCount);
      end;
  else
    result := fImplementationClass.Create;
  end;
  inc(TInjectableObjectRest(result).fRefCount); // >0 to call Support() in event
  if Assigned(fRestServer.OnServiceCreateInstance) then
    fRestServer.OnServiceCreateInstance(self, result);
  if not AndIncreaseRefCount then
    dec(TInjectableObjectRest(result).fRefCount);
end;

procedure TServiceFactoryServer.OnLogRestExecuteMethod(
  Sender: TInterfaceMethodExecuteRaw; Step: TInterfaceMethodExecuteEventStep);
var
  W: TJsonWriter;
  a: PtrInt;
  arg: PInterfaceMethodArgument;
  len: integer;
begin
  // append the input/output/error parameters as batch JSON
  W := (Sender as TInterfaceMethodExecute).TempTextWriter;
  with Sender.Method^ do
    case Step of
      smsBefore:
        begin
          W.CancelAll; // not CancelAllAsNew to keep twoForceJsonExtended
          W.AddShort('"POST",{Method:"');
          W.AddString(InterfaceDotMethodName);
          W.AddShort('",Input:{'); // as TOrmPropInfoRttiVariant.GetJsonValues
          if not (optNoLogInput in Sender.Options) then
          begin
            a := ArgsInFirst;
            arg := @Args[a];
            while a <= ArgsInLast do
            begin
              if arg^.IsInput and
                 ((arg^.ValueType <> imvInterface) or
                  (vIsInterfaceJson in arg^.ValueKindAsm)) and
                 not arg^.ArgRtti.ValueIsVoid(Sender.Values[a]) then
              begin
                W.AddShort(arg^.ParamName^); // in JSON_FAST_EXTENDED format
                W.AddDirect(':');
                if rcfSpi in arg^.ArgRtti.Flags then
                  W.AddShorter('"****",')
                else
                begin
                  arg^.AddJson(W, Sender.Values[a], SERVICELOG_WRITEOPTIONS);
                  W.AddComma;
                end;
              end;
              inc(arg);
              inc(a);
            end;
            W.CancelLastComma;
          end;
        end;
      smsAfter:
        begin
          W.AddShort('},Output:{');
          if not (optNoLogOutput in Sender.Options) then
            if imfResultIsServiceCustomAnswer in Flags then
              with PServiceCustomAnswer(Sender.Values[ArgsResultIndex])^ do
              begin
                len := length(Content);
                W.AddDirect('l', 'e', 'n', ':');
                W.AddU(len);
                if (Status <> 0) and
                   (Status <> HTTP_SUCCESS) then
                begin
                  W.AddShorter(',status:');
                  W.AddU(Status);
                end;
                if not (optExcludeServiceLogCustomAnswer in fOptions) and
                   (len > 0) and
                   (len <= 1024) then
                begin
                  // write up to 1KB of result (binary as Base64)
                  W.AddShort(',result:"');
                  if IsValidUtf8Buffer(pointer(Content), len) then
                    W.AddJsonEscape(pointer(Content))
                  else
                    W.WrBase64(pointer(Content), len, false);
                  W.AddDirect('"');
                end;
              end
            else
            begin
              a := ArgsOutFirst;
              arg := @Args[a];
              while a <= ArgsOutLast do
              begin
                if arg^.IsOutput and
                   not arg^.ArgRtti.ValueIsVoid(Sender.Values[a]) then
                begin
                  W.AddShort(arg^.ParamName^);
                  W.AddDirect(':');
                  if rcfSpi in arg^.ArgRtti.Flags then
                    W.AddShorter('"****",')
                  else
                  begin
                    arg^.AddJson(W, Sender.Values[a], SERVICELOG_WRITEOPTIONS);
                    W.AddComma;
                  end;
                end;
                inc(arg);
                inc(a);
              end;
              W.CancelLastComma;
            end;
        end;
      smsError:
        begin
          W.AddShort('},Output:{');
          W.AddClassName(PClass(Sender.LastException)^);
          W.AddDirect(':', '"');
          W.AddJsonEscapeString(Sender.LastException.Message);
          W.AddDirect('"');
        end;
    end;
end;

procedure ExecuteError(Factory: TServiceFactoryServer; Ctxt: TRestServerUriContext;
  const Msg: RawUtf8; Status: integer);
var
  met: RawUtf8;
begin
  if Ctxt.ServiceMethod <> nil then
    met := PInterfaceMethod(Ctxt.ServiceMethod)^.InterfaceDotMethodName
  else
    met := Factory.fInterface.InterfaceName;
  Ctxt.Error('% % for %', [ToText(Factory.InstanceCreation)^, Msg, met], Status);
end;

procedure FinalizeLogRest(ctxt: TRestServerUriContext;
  exec: TInterfaceMethodExecute; timeEnd: Int64);
var
  W: TJsonWriter;
  ip: PUtf8Char;
begin
  W := exec.TempTextWriter;
  if exec.CurrentStep < smsBefore then
  begin
    W.CancelAll; // not CancelAllAsNew to keep twoForceJsonExtended
    W.AddShort('"POST",{Method:"');
    W.AddString(exec.Method^.InterfaceDotMethodName);
    W.AddShort('%",Input:{');
  end;
  if exec.CurrentStep < smsAfter then
    W.AddShort('},Output:{Failed:"Probably due to wrong input"');
  W.Add('},Session:%,User:%,Time:%,MicroSec:%',
    [integer(Ctxt.Session), Ctxt.SessionUser, TimeLogNowUtc, timeEnd]);
  ip := Ctxt.RemoteIPNotLocal;
  if ip = nil then
    W.AddDirect('}', ',')
  else
  begin
    W.AddShorter(',IP:"');
    W.AddNoJsonEscape(ip, StrLen(ip)); // may come from nginx header > 255 bytes
    W.AddDirect('"', '}', ',');
  end;
  with Ctxt.ServiceExecution^ do
    IRestOrm(LogRest).AsyncBatchRawAppend(LogClass, W);
end;

procedure TServiceFactoryServer.ExecuteMethod(Ctxt: TRestServerUriContext);
var
  Inst: TServiceFactoryServerInstance;
  entry: PInterfaceEntry;
  instancePtr: pointer; // weak IInvokable reference
  execres: boolean;
  opt: TInterfaceMethodOptions;
  wropt: TTextWriterOptions;
  exec: TInterfaceMethodExecuteCached;
  timeEnd: Int64;
  m: PtrInt;
  err: ShortString;
  hold: pointer; // IInterface owned during the method execution, released
  // manually to avoid an implicit try..finally for every call of this method

  procedure HandleCleanup; // sub-function for FPC Win64-aarch64 compilation
  begin
    try
      Ctxt.ThreadServer^.Factory := nil;
      if InstanceCreation = sicSingle then
        // always release single shot instance immediately (no GC)
        InstanceFree(Inst.Instance);
    finally
      if hold <> nil then
        IInterface(hold) := nil; // may be the last reference to the instance
      if exec <> nil then
      begin
        if Ctxt.ServiceExecution^.LogRest <> nil then
        begin
          QueryPerformanceMicroSeconds(timeEnd);
          dec(timeEnd, Ctxt.MicroSecondsStart);
          FinalizeLogRest(Ctxt, exec, timeEnd);
        end;
        fExecuteCached[m].Release(exec);
      end;
    end;
  end;

begin
  // 1. initialize Inst.Instance and Inst.InstanceID
  Inst.InstanceID := 0;
  Inst.Instance := nil;
  hold := nil;
  case InstanceCreation of
    sicSingle:
      Inst.Instance := CreateInstance(true);
    sicShared:
      Inst.Instance := fSharedInstance;
    sicClientDriven,
    sicPerSession,
    sicPerUser,
    sicPerGroup,
    sicPerThread:
      begin
        // identify which Inst.InstanceID is to be retrieved
        case InstanceCreation of
          sicClientDriven:
            Inst.InstanceID := Ctxt.ServiceInstanceID;
          sicPerThread:
            Inst.InstanceID := PtrUInt(GetCurrentThreadId);
        else
          if Ctxt.Session > CONST_AUTHENTICATION_NOT_USED then
            case InstanceCreation of
              // authenticated user -> handle context
              sicPerSession:
                Inst.InstanceID := Ctxt.Session;
              sicPerUser:
                Inst.InstanceID := Ctxt.SessionUser;
              sicPerGroup:
                Inst.InstanceID := Ctxt.SessionGroup;
            end
          else
          begin
            ExecuteError(self, Ctxt,
              'mode expects an authenticated session', HTTP_FORBIDDEN);
            exit;
          end;
        end;
        // O(log(n)) binary search of Inst.Instance from Inst.InstanceID
        // - a "_free_" (e.g. from a client giving up after its timeout), an
        // instance timeout or a session GC may run in another thread during
        // the method execution: hold makes InstanceFreeOrGC() see RefCount > 1
        // and defer the release until hold is released in HandleCleanup
        case RetrieveInstance(Ctxt, Inst, Ctxt.ServiceMethodIndex, Ctxt.Session,
               @hold) of
          ord(imFree):
            begin
              // {"method":"_free_", "params":[], "id":1234}
              Ctxt.Success;
              exit;
            end;
          ord(imInstance):
            begin
              // from TServiceFactoryClient.CreateFakeInstance
              IInterface(hold) := nil; // set by AddNew, no execution to hold
              Ctxt.Results([Inst.InstanceID], HTTP_SUCCESS);
              exit;
            end;
        end;
      end;
  end;
  if Inst.Instance = nil then
  begin
    ExecuteError(self, Ctxt,
      'instance not found or deprecated', HTTP_FORBIDDEN);
    exit;
  end;
  Ctxt.ServiceInstanceID := Inst.InstanceID;
  // 2. call method implementation
  m := Ctxt.ServiceMethodIndex - SERVICE_PSEUDO_METHOD_COUNT;
  if (m < 0) or
     (Ctxt.ServiceExecution = nil) or
     (Ctxt.ServiceMethod = nil) then
  begin
    IInterface(hold) := nil;
    ExecuteError(self, Ctxt, 'ServiceExecution=nil', HTTP_SERVERERROR);
    exit;
  end;
  err := '';
  exec := nil;
  try
    // resolve the raw TObject execution method for this interface
    if fImplementationClassKind = ickFake then
      if Inst.Instance <> fSharedInstance then
        exit
      else
        TInterfacedObjectFake(Inst.Instance).GetNoAddRef(instancePtr)
    else
    begin
      if PClass(Inst.Instance)^ = fImplementationClass then
        entry := fImplementationClassInterfaceEntry
      else
      begin
        entry := Inst.Instance.GetInterfaceEntry(fInterface.InterfaceGuid^);
        if entry = nil then
          exit;
      end;
      instancePtr := PAnsiChar(Inst.Instance) + entry^.IOffset;
    end;
    Ctxt.ThreadServer^.Factory := self;
    // prepare the execution options
    opt := Ctxt.ServiceExecution^.Options;
    if optExecInPerInterfaceThread in opt then
      if fBackgroundThread = nil then
        fBackgroundThread := fRestServer.Run.NewBackgroundThreadMethod(
          '% %', [self, fInterface.InterfaceName]);
    wropt := [];
    if not (optForceStandardJson in opt) and
       ((Ctxt.Call.InHead = '') or
        (Ctxt.ClientKind = ckFramework)) then
      include(wropt, twoForceJsonExtended) // extended/optimized pseudo-JSON
    else
      include(wropt, twoForceJsonStandard); // standard/AJAX JSON
    if optDontStoreVoidJson in opt then
      include(wropt, twoIgnoreDefaultInRecord);
    // retrieve a local TInterfaceMethodExecute instance for the processing
    exec := fExecuteCached[m].Acquire(opt, wropt);
    // root/calculator {"method":"add","params":[1,2]} -> {"result":[3],"id":0}
    Ctxt.ServiceResultStart(exec.WR);
    if optExecLockedPerInterface in opt then
      fExecuteLock.Lock
    else if optExecGlobalLocked in opt then
      GlobalInterfaceExecuteMethod.Lock;
    try
      exec.BackgroundExecutionThread := fBackgroundThread;
      exec.OnCallback := Ctxt.ExecuteCallback;
      if fOnExecute <> nil then
        exec.AddInterceptors(fOnExecute);
      if Ctxt.ServiceExecution^.LogRest <> nil then
        exec.AddInterceptor(OnLogRestExecuteMethod);
      if (fImplementationClassKind = ickFake) and
         ((Ctxt.ServiceParameters = nil) or
          (Ctxt.ServiceParameters^ = '[')) and
         not ((optExecInMainThread in exec.Options) or
              (optExecInPerInterfaceThread in exec.Options)) and
         (exec.Method^.ArgsOutputValuesCount = 0) then
        // params already as TInterfacedObjectFake expected JSON array
        execres := exec.ExecuteJsonFake(Inst.Instance, Ctxt.ServiceParameters)
      else
        // regular execution
        execres := exec.ExecuteJson([instancePtr], Ctxt.ServiceParameters,
          exec.WR, @err, rcfForceServiceResultAsJsonObject in Ctxt.Flags);
      if not execres then
      begin
        // wrong request returns HTTP error 406
        if err[0] <> #0 then
          Ctxt.Error('%', [err], HTTP_NOTACCEPTABLE) // 406
        else
          ExecuteError(self, Ctxt, 'execution failed (probably due to bad ' +
            'input parameters: e.g. did you initialize your input record(s)?)',
             HTTP_NOTACCEPTABLE);
        exit;
      end;
      Ctxt.Call.OutHead := exec.ServiceCustomAnswerHead;
      Ctxt.Call.OutStatus := exec.ServiceCustomAnswerStatus;
    finally
      if optExecLockedPerInterface in opt then
        fExecuteLock.UnLock
      else if optExecGlobalLocked in opt then
        GlobalInterfaceExecuteMethod.UnLock;
    end;
    if Ctxt.Call.OutHead = '' then
    begin
      // <>'' for TServiceCustomAnswer, where body has already been written
      Ctxt.ServiceResultEnd(exec.WR, Inst.InstanceID);
      Ctxt.Call.OutHead := JSON_CONTENT_TYPE_HEADER_VAR;
      if exec.ServiceCustomAnswerStatus = 0 then // if none has been set
        Ctxt.Call.OutStatus := HTTP_SUCCESS;
    end;
    exec.WR.SetText(Ctxt.Call.OutBody);
    if optCleanMagicJson in opt then
      RemoveMagicFromJson(Ctxt.Call.OutBody); // remove any JSON_BASE64_MAGIC
  finally
    HandleCleanup;
  end;
end;

procedure TServiceFactoryServer.SetServiceLogByIndex(
  const aMethods: TInterfaceFactoryMethodBits; const aLogRest: IRestOrm;
  aLogClass: TOrmServiceLogClass);
var
  m: PtrInt;
begin
  if aLogRest = nil then
    aLogClass := nil
  else
  begin
    if aLogClass = nil then
      aLogClass := TOrmServiceLog;
    aLogRest.Model.GetTableIndexExisting(aLogClass);
  end;
  for m := 0 to fInterface.MethodsCount - 1 do
    if byte(m) in aMethods then
      with fExecution[m] do
      begin
        LogRest := pointer(aLogRest); // weak pointer to avoid reference counting
        LogClass := aLogClass;
      end;
  if aLogRest <> nil then
    // write every second or after 500 rows in background
    aLogRest.AsyncBatchStart(aLogClass, 1, 500, 1000); // do nothing if already set
end;

function TServiceFactoryServer.SetServiceLog(
  const aMethod: array of RawUtf8; const aLogRest: IRestOrm;
  aLogClass: TOrmServiceLogClass): TServiceFactoryServerAbstract;
var
  bits: TInterfaceFactoryMethodBits;
begin
  if self <> nil then
  begin
    fInterface.CheckMethodIndexes(aMethod, true, bits);
    SetServiceLogByIndex(bits, aLogRest, aLogClass);
  end;
  result := self;
end;

procedure TServiceFactoryServer.AddInterceptor(
  const Hook: TOnInterfaceMethodExecute);
begin
  MultiEventAdd(fOnExecute, TMethod(Hook));
end;


{ ***************** TServiceContainerServer Services Holder }

{ TInterfacedObjectFakeServer }

type
  TInterfacedObjectFakeServer = class(TInterfacedObjectFake)
  protected
    fServer: TRestServer;
    fLowLevelConnectionID: TRestConnectionID;
    fLowLevelConnectionOpaque: PRestServerConnectionOpaque;
    fService: TServiceFactoryServer;
    fPreviousConnectionID: TRestConnectionID;
    fSession: cardinal; // non-zero only for secure, restorable callbacks
    fReleasedOnClientSide: boolean;
    fDisconnected: boolean;
    fRaiseExceptionOnInvokeError: boolean;
    fFakeInterface: pointer;
    fOpaque: pointer;
    function CallbackInvoke(const aMethod: TInterfaceMethod;
      const aParams: RawUtf8; aResult, aErrorMsg: PRawUtf8;
      aFakeID: PInterfacedObjectFakeID;
      aServiceCustomAnswer: PServiceCustomAnswer): boolean; virtual;
  public
    constructor Create(aRequest: TRestServerUriContext;
      aFactory: TInterfaceFactory; aFakeID: integer);
    destructor Destroy; override;
  end;

constructor TInterfacedObjectFakeServer.Create(aRequest: TRestServerUriContext;
  aFactory: TInterfaceFactory; aFakeID: integer);
var
  opt: TInterfacedObjectFakeOptions;
begin
  if aRequest.ClientKind = ckFramework then
    opt := [ifoJsonAsExtended, ifoDontStoreVoidJson]
  else
    opt := [];
  fServer := aRequest.Server;
  fService := aRequest.Service as TServiceFactoryServer;
  if (aRequest.Session > CONST_AUTHENTICATION_NOT_USED) and
     ([llfWebsockets, llfSecured] <=
       aRequest.Call^.LowLevelConnectionFlags) and
     (aRequest.InHeader[REST_HEADER_RESTORE_CALLBACKS] = '1') then
    fSession := aRequest.Session;
  fLowLevelConnectionID := aRequest.Call^.LowLevelConnectionID;
  fLowLevelConnectionOpaque := aRequest.Call^.LowLevelConnectionOpaque;
  fFakeID := aFakeID;
  inherited Create(aFactory, nil, opt, CallbackInvoke, nil);
  Get(fFakeInterface);
end;

destructor TInterfacedObjectFakeServer.Destroy;
begin
  if fServer <> nil then
  begin
    // may be called asynchronously AFTER server is down (fServer=nil)
    if sllTrace in fServer.LogLevel then
      fServer.LogFamily.Add.Log(sllTrace, '%(%:%).Destroy I%',
        [ClassType, pointer(self), fFakeID, fService.InterfaceUri], self);
    if fServer.Services <> nil then
      with fServer.Services as TServiceContainerServer do
        if fFakeCallbacks <> nil then
          FakeCallbackRemove(self); // remove from weak fFakeCallbacks.List[]
  end;
  inherited Destroy;
end;

function TInterfacedObjectFakeServer.CallbackInvoke(
  const aMethod: TInterfaceMethod; const aParams: RawUtf8;
  aResult, aErrorMsg: PRawUtf8; aFakeID: PInterfacedObjectFakeID;
  aServiceCustomAnswer: PServiceCustomAnswer): boolean;
begin
  // here aClientDrivenID^ = FakeCall ID
  if fServer = nil then
  begin
    if aErrorMsg <> nil then
      aErrorMsg^ := 'Server was already shutdown';
    result := true;
    exit;
  end;
  if not Assigned(fServer.OnNotifyCallback) then
    EServiceException.RaiseUtf8(
      '%(%) does not support callbacks for I%',
      [fServer, fServer.Model.Root, aMethod.InterfaceDotMethodName]);
  if fDisconnected then
  begin
    // skip notifications while offline: a synchronous call requires a reply
    result := aMethod.ArgsOutputValuesCount = 0;
    if not result and
       (aErrorMsg <> nil) then
      aErrorMsg^ := 'WebSocket callback temporarily disconnected';
    exit;
  end;
  if fReleasedOnClientSide then
  begin
    // there is no client side to call any more
    if fService.fCanLog then
      fServer.InternalLog('%.CallbackInvoke: % instance has been released on ' +
        'the client side, so I% callback notification was NOT sent', [self,
        fFactory.InterfaceRtti.Name, aMethod.InterfaceDotMethodName], sllWarning);
    if fRaiseExceptionOnInvokeError or
       ((fServer.Services <> nil) and
        (coRaiseExceptionIfReleasedByClient in
         (fServer.Services as TServiceContainerServer).CallbackOptions)) then
    begin
      if aErrorMsg <> nil then
        FormatUtf8('%.CallbackInvoke(I%): instance has been released on client side',
          [self, aMethod.InterfaceDotMethodName], aErrorMsg^);
      result := false; // will raise an exception
    end
    else
      // do not raise an exception here: just log warning
      result := true;
  end
  else
  begin
    // make the (maybe asynchronous) callback call from server to client
    if aMethod.ArgsOutputValuesCount = 0 then
      // no result -> asynchronous non blocking callback
      aResult := nil;
    result := fServer.OnNotifyCallback(fServer, aMethod.InterfaceDotMethodName,
      aParams, fLowLevelConnectionID, aFakeID^, aResult, aErrorMsg);
  end;
end;


{ TServiceContainerServer }

constructor TServiceContainerServer.Create(aOwner: TInterfaceResolver);
begin
  inherited Create(aOwner);
  fRestServer := aOwner as TRestServer;
  fSessionTimeout := 30 * 60; // 30 minutes by default
end;

destructor TServiceContainerServer.Destroy;
var
  i: PtrInt;
  call: TRestUriParams;
  ctxt: TRestServerUriContext;
  fake: TInterfacedObjectFakeServer;
begin
  if (fFakeCallbacks <> nil) and
     (fFakeCallbacks.Count <> 0) then
  begin
    call.Init;
    ctxt := TRestServerUriContext.Create;
    try
      ctxt.Prepare(fRestServer, call, mPOST);
      for i := fFakeCallbacks.Count - 1 downto 0 do // backward for safety
      begin
        fake := fFakeCallbacks.List[i];
        // prevent GPF in TInterfacedObjectFakeServer.Destroy
        fake.fServer := nil;
        // notify as to be released (paranoid)
        if not fake.fReleasedOnClientSide then
          RemoveFakeCallback(fake, ctxt);
      end;
    finally
      ctxt.Free;
    end;
  end;
  FreeAndNil(fFakeCallbacks); // note: we don't own the objects
  fRecordVersionCallback := nil; // done after fFakeCallbacks[].fServer := nil
  inherited Destroy;
end;

function TServiceContainerServer.AddImplementation(
  aImplementationClass: TInterfacedClass; const aInterfaces: array of PRttiInfo;
  aInstanceCreation: TServiceInstanceImplementation;
  aSharedImplementation: TInterfacedObject;
  const aContractExpected: RawUtf8): TServiceFactoryServer;
var
  i, j: PtrInt;
  uid, implemented: PGuidDynArray;
  F: TServiceFactoryServer;
begin
  result := nil;
  // check input parameters
  if (self = nil) or
     (aImplementationClass = nil) or
     (high(aInterfaces) < 0) then
    exit;
  if aSharedImplementation <> nil then
    if (PClass(aSharedImplementation)^ <> aImplementationClass) or
       (aInstanceCreation <> sicShared) then
      EServiceException.RaiseUtf8('%.AddImplementation: invalid % class',
        [self, aSharedImplementation]);
  CheckInterface(aInterfaces);
  SetLength(uid, length(aInterfaces));
  for j := 0 to high(aInterfaces) do
    uid[j] := pointer(aInterfaces[j]^.InterfaceGuid);
  // check all interfaces available in aSharedImplementation/aImplementationClass
  if (aSharedImplementation <> nil) and
     aSharedImplementation.InheritsFrom(TInterfacedObjectFake) then
  begin
    // TInterfacedObjectFake has no RTTI
    if IsEqualGuid(uid[0], @TInterfacedObjectFake(aSharedImplementation).
                              Factory.InterfaceGuid^) then
      uid[0] := nil; // mark TGuid implemented by this fake interface
  end
  else
  begin
    // search all implemented TGuid for this class
    implemented := GetRttiClassGuid(aImplementationClass);
    for j := 0 to high(uid) do
      for i := 0 to high(implemented) do
        if IsEqualGuid(uid[j], implemented[i]) then
        begin
          uid[j] := nil; // mark TGuid found
          break;
        end;
  end;
  for j := 0 to high(uid) do
    if uid[j] <> nil then
      EServiceException.RaiseUtf8('%.AddImplementation: % not found in %',
        [self, aInterfaces[j]^.RawName, aImplementationClass]);
  // register this implementation class
  for j := 0 to high(aInterfaces) do
  begin
    F := TServiceFactoryServer.Create(fRestServer, aInterfaces[j],
      aInstanceCreation, aImplementationClass, aContractExpected,
      fSessionTimeout, aSharedImplementation);
    F.fInterfaceMethodIndex := length(fInterfaceMethod);
    if result = nil then
    begin
      result := F; // returns the first registered interface
      if (aInstanceCreation = sicShared) and
         (aSharedImplementation = nil) then
        // re-use existing instance
        aSharedImplementation := F.fSharedInstance;
    end;
    AddServiceInternal(F);
  end;
end;

function TServiceContainerServer.OnCloseSession(aSessionID: cardinal): integer;
var
  n: cardinal;
  f: ^TServiceContainerInterface;
  s: TServiceFactoryServer;
begin
  result := 0;
  f := pointer(fInterface);
  if (f = nil) or
     (aSessionID <= CONST_AUTHENTICATION_NOT_USED) then
    exit;
  ReleaseFakeCallbacks(0, aSessionID);
  n := PDALen(PAnsiChar(f) - _DALEN)^ + _DAOFF;
  repeat
    s := pointer(f^.Service);
    if (s.fInstanceCreation in [sicClientDriven, sicPerSession]) and
       (s.fInstances.Count > 0) then
      inc(result, s.CloseSession(aSessionID));
    inc(f);
    dec(n);
  until n = 0;
end;

function TServiceContainerServer.ClientSessionRenew(Ctxt: TRestServerUriContext): integer;
var
  n, tix10: cardinal;
  f: ^TServiceContainerInterface;
  s: TServiceFactoryServer;
begin
  result := 0;
  f := pointer(fInterface);
  if (f = nil) or
     (Ctxt = nil) or
     (Ctxt.Session <= CONST_AUTHENTICATION_NOT_USED) then
    exit;
  tix10 := Ctxt.TickCount64 shr 10;
  n := PDALen(PAnsiChar(f) - _DALEN)^ + _DAOFF;
  repeat
    s := pointer(f^.Service);
    if (s.fInstanceCreation in [sicClientDriven, sicPerSession]) and
       (s.fInstances.Count > 0) then
      inc(result, s.RenewSession(tix10, Ctxt.Session));
    inc(f);
    dec(n);
  until n = 0;
end;

procedure TServiceContainerServer.ClearServiceList;
begin
  inherited ClearServiceList;
  fCallbackNamesSorted := nil;
end;

function TServiceContainerServer.AddServiceInternal(
  aService: TServiceFactory): PtrInt;
var
  i, n: PtrInt;
  c: TInterfaceFactoryArgumentDynArray;
begin
  result := inherited AddServiceInternal(aService);
  // notify that routing need to be updated
  fRestServer.ResetRoutes;
  // register the name of any interface callback parameter
  c := aService.InterfaceFactory.ArgUsed[imvInterface];
  if c = nil then
    exit;
  n := length(fCallbackNamesSorted);
  SetLength(fCallbackNamesSorted, n + length(c));
  for i := 0 to length(c) - 1 do
    fCallbackNamesSorted[i + n] := aService.InterfaceFactory.
      Methods[c[i].MethodIndex].Args[c[i].ArgIndex].ArgRtti.Name;
  QuickSortRawUtf8(pointer(fCallbackNamesSorted),
    0, length(fCallbackNamesSorted) - 1, {caseins=}true);
end;

procedure TServiceContainerServer.FakeCallbackAdd(aFakeInstance: TObject);
begin
  if self = nil then
    exit;
  if fFakeCallbacks = nil then
  begin
    fRestServer.AcquireExecution[execSoaByInterface].Safe.Lock;
    try
      if fFakeCallbacks = nil then
        fFakeCallbacks := TSynObjectListLocked.Create({ownobject=}false);
    finally
      fRestServer.AcquireExecution[execSoaByInterface].Safe.UnLock;
    end;
  end;
  fFakeCallbacks.Add(aFakeInstance);
end;

procedure TServiceContainerServer.FakeCallbackRemove(aFakeInstance: TObject);
var
  i: PtrInt;
  callbackID: TInterfacedObjectFakeID;
  connectionID: TRestConnectionID;
  fake: TInterfacedObjectFakeServer;
begin
  // method called by TInterfacedObjectFakeServer.Destroy
  if (self = nil) or
     (fFakeCallbacks = nil) or
     (fFakeCallbacks.Count = 0) then
    exit;
  connectionID := 0;
  callbackID := 0;
  fFakeCallbacks.Safe.WriteLock;
  try
    i := fFakeCallbacks.IndexOf(aFakeInstance);
    if i >= 0 then
    begin
      fake := fFakeCallbacks.List[i];
      if not fake.fReleasedOnClientSide then
      begin
        if not fake.fDisconnected then
          connectionID := fake.fLowLevelConnectionID;
        callbackID := fake.FakeID;
        if Assigned(OnCallbackReleasedOnServerSide) then
          OnCallbackReleasedOnServerSide(self, fake, fake.fFakeInterface);
      end;
      fFakeCallbacks.Delete(i); // remove from list, but don't own/free it
    end;
  finally
    fFakeCallbacks.Safe.WriteUnLock;
  end;
  if connectionID <> 0 then
    if Assigned(fRestServer.OnNotifyCallback) then
      fRestServer.OnNotifyCallback(fRestServer, SERVICE_PSEUDO_METHOD[imFree],
        '', connectionID, callbackID, nil, nil);
end;

function TServiceContainerServer.GetFakeCallbacksCount: integer;
begin
  if fFakeCallbacks <> nil then
    result := fFakeCallbacks.Count
  else
    result := 0;
end;

procedure TServiceContainerServer.SetPublishSignature(value: boolean);
begin
  if fPublishSignature = value then
    exit;
  fPublishSignature := value;
  fRestServer.ResetRoutes; // (dis)active root/interface/_signature_ URI
end;

procedure TServiceContainerServer.RemoveFakeCallback(FakeObj: TObject;
  Ctxt: TRestServerUriContext);
var
  fake: TInterfacedObjectFakeServer absolute FakeObj;
  params: RawUtf8;
  withlog: boolean;
begin
  if fake = nil then
    exit;
  fake.fReleasedOnClientSide := true;
  fake.fDisconnected := false;
  if Assigned(OnCallbackReleasedOnClientSide) then
    OnCallbackReleasedOnClientSide(self, fake, fake.fFakeInterface);
  if (fake.fService.fInterface.MethodIndexCallbackReleased >= 0) and
     (fRestServer <> nil) and
     Assigned(fRestServer.OnNotifyCallback) then
  begin
    // emulate a call to CallbackReleased(callback,'ICallbackName')
    Ctxt.Call^.LowLevelConnectionID := fake.fLowLevelConnectionID;
    Ctxt.Call^.LowLevelConnectionOpaque := fake.fLowLevelConnectionOpaque;
    Ctxt.ServiceMethodIndex :=
      fake.fService.fInterface.MethodIndexCallbackReleased;
    Ctxt.ServiceMethod :=
      @fake.fService.fInterface.Methods[Ctxt.ServiceMethodIndex];
    Ctxt.ServiceExecution :=
      @fake.fService.fExecution[Ctxt.ServiceMethodIndex];
    Ctxt.ServiceExecutionOptions := Ctxt.ServiceExecution.Options; // transient copy
    Ctxt.Service := fake.fService;
    Ctxt.ServiceMethodIndex := Ctxt.ServiceMethodIndex + SERVICE_PSEUDO_METHOD_COUNT;
    FormatUtf8('[%,"%"]',
      [PtrInt(PtrUInt(fake.fFakeInterface)), fake.Factory.InterfaceName], params);
    Ctxt.ServiceParameters := pointer(params); // keep ServiceParametersLen=0
    withlog := (sllDebug in fRestServer.LogLevel) and
               fake.fService.fCanLog; // before ExecuteMethod (may free instance)
    fake._AddRef; // ExecuteMethod() calls fake._Release on its parameter
    fake.fService.ExecuteMethod(Ctxt);
    if withlog then
      fRestServer.LogFamily.Add.Log(sllDebug, 'RemoveFakeCallback: I%() returned %',
        [PInterfaceMethod(Ctxt.ServiceMethod)^.InterfaceDotMethodName,
         Ctxt.Call^.OutStatus], self);
  end
  else
    Ctxt.Success;
end;

procedure TServiceContainerServer.RemoveFakeCallbackOnConnectionClose(
  aConnectionID: TRestConnectionID);
begin
  ReleaseFakeCallbacks(aConnectionID, 0);
end;

procedure TServiceContainerServer.ReleaseFakeCallbacks(
  aConnectionID: TRestConnectionID; aSessionID: cardinal);
var
  call: TRestUriParams;
  ctxt: TRestServerUriContext;
  fake: TInterfacedObjectFakeServer;
  i: PtrInt;
begin
  if (self = nil) or
     (fFakeCallbacks = nil) or
     (fFakeCallbacks.Count = 0) then
    exit;
  call.Init;
  ctxt := TRestServerUriContext.Create;
  try
    ctxt.Prepare(fRestServer, call, mPOST);
    fFakeCallbacks.Safe.WriteLock; // may include a nested WriteLock (reentrant)
    try
      for i := fFakeCallbacks.Count - 1 downto 0 do // backward for safety
      begin
        fake := fFakeCallbacks.List[i];
        if fake.fReleasedOnClientSide then
          continue;
        if aSessionID <> 0 then
        begin
          if fake.fSession <> aSessionID then
            continue;
        end
        else if fake.fLowLevelConnectionID <> aConnectionID then
          continue
        else if fake.fSession <> 0 then
        begin
          // keep the application's subscription, never the old socket
          fake.fDisconnected := true;
          fake.fLowLevelConnectionOpaque := nil;
          continue;
        end;
        RemoveFakeCallback(fake, ctxt);
      end;
    finally
      fFakeCallbacks.Safe.WriteUnLock;
    end;
  finally
    ctxt.Free;
  end;
end;

function FakeCallbackFind(list: PPointer; n: integer; id: TInterfacedObjectFakeID;
  conn: TRestConnectionID): TInterfacedObjectFakeServer;
begin
  if n <> 0 then
    repeat
      result := list^;
      inc(list);
      if (result.fFakeID = id) and
         (result.fLowLevelConnectionID = conn) then
        exit;
      dec(n);
    until n = 0;
  result := nil;
end;

procedure TServiceContainerServer.ClientFakeCallbackRelease(
  Ctxt: TRestServerUriContext);
var
  connectionID: TRestConnectionID;
  fakeID: TInterfacedObjectFakeID;
  fake: TInterfacedObjectFakeServer;
  params: TNameValuePUtf8CharDynArray;
begin
  if (self = nil) or
    (fFakeCallbacks = nil) or
    (fFakeCallbacks.Count = 0) or
    (Ctxt = nil) then
    exit;
  connectionID := Ctxt.Call^.LowLevelConnectionID;
  // decode {"ICallbackName":1234} input body
  JsonDecode(pointer(Ctxt.Call^.InBody), params);
  if length(params) <> 1 then
    exit;
  fakeID := params[0].Value.ToCardinal;
  if (fakeID = 0) or
     (connectionID = 0) or
     (params[0].Name.Text = nil) or
     (FastFindPUtf8CharSorted(pointer(fCallbackNamesSorted),
       length(fCallbackNamesSorted) - 1, params[0].Name.Text) < 0) then
    exit;
  if not params[0].Name.Idem('ISynLogCallback') then // avoid stack overflow
    if sllDebug in fRestServer.LogLevel then
      fRestServer.InternalLog('%.ClientFakeCallbackRelease(%,"%") remote call',
        [ClassType, fakeID, params[0].Name.Text], sllDebug);
  fFakeCallbacks.Safe.WriteLock; // may include a nested WriteLock (reentrant)
  try
    fake := FakeCallbackFind(pointer(fFakeCallbacks.List), fFakeCallbacks.Count,
      fakeID, Ctxt.Call^.LowLevelConnectionID);
    if (fake <> nil) and
       params[0].Name.Idem(fake.Factory.InterfaceName) then
      RemoveFakeCallback(fake, Ctxt);
  finally
    fFakeCallbacks.Safe.WriteUnLock;
  end;
end;

function TServiceContainerServer.RecordVersionSynchronizeSubscribeMaster(
  TableIndex: integer; RecordVersion: TRecordVersion;
  const SlaveCallback: IServiceRecordVersionCallback): boolean;
var
  instance: TObject;
begin
  result := false;
  if (self = nil) or
    (cardinal(TableIndex) > cardinal(fRestServer.Model.TablesMax)) then
    exit;
  fRestServer.AcquireExecution[execOrmWrite].Safe.Lock;
  try
    if RecordVersion <> fRestServer.GetRecordVersionMax(TableIndex) then
      // there are some missing items on the client side -> synch not possible
      exit;
    if fRecordVersionCallback = nil then
      SetLength(fRecordVersionCallback, fRestServer.Model.TablesMax + 1);
    InterfaceArrayAdd(fRecordVersionCallback[TableIndex], SlaveCallback);
    instance := ObjectFromInterface(SlaveCallback);
    if (instance <> nil) and
       (PClass(instance)^ = TInterfacedObjectFakeServer) then
      TInterfacedObjectFakeServer(instance).fRaiseExceptionOnInvokeError := true;
  finally
    fRestServer.AcquireExecution[execOrmWrite].Safe.UnLock;
  end;
  result := true;
end;

procedure TServiceContainerServer.GetFakeCallback(Ctxt: TRestServerUriContext;
  ParamInterfaceRtti: TRttiCustom; FakeID: PtrInt; out Obj);
var
  factory: TInterfaceFactory;
  instance: TInterfacedObjectFakeServer;
begin
  factory := ParamInterfaceRtti.Cache.InterfaceFactory;
  if factory = nil then // should already be set
    EInterfaceFactory.RaiseUtf8('Unexpected %.GetFakeCallback(%)',
      [self, ParamInterfaceRtti.Name]);
  instance := TInterfacedObjectFakeServer.Create(Ctxt, factory, FakeID);
  pointer(Obj) := instance.fFakeInterface;
  FakeCallbackAdd(instance);
end;

class function TServiceContainerServer.CallbackReleasedOnClientSide(
  const callback: IInterface; callbacktext: PShortString): boolean;
var
  instance: TObject;
begin
  instance := ObjectFromInterface(callback);
  if instance = nil then
    result := false
  else
  begin
    if callbacktext <> nil then
    begin
      AppendShortCharSafe(' ', callbacktext^);
      AppendShort(ClassNameShort(PClass(instance)^)^, callbacktext^);
    end;
    result := (PClass(instance)^ = TInterfacedObjectFakeServer) and
              TInterfacedObjectFakeServer(instance).fReleasedOnClientSide;
  end;
end;

class procedure TServiceContainerServer.CallbackSetOpaque(
  const callback: IInterface; Opaque: pointer);
var
  instance: TObject;
begin
  instance := ObjectFromInterface(callback);
  if (instance <> nil) and
     (PClass(instance)^ = TInterfacedObjectFakeServer) then
    TInterfacedObjectFakeServer(instance).fOpaque := Opaque;
end;

class function TServiceContainerServer.CallbackGetOpaque(
  const callback: IInterface): pointer;
var
  instance: TObject;
begin
  instance := ObjectFromInterface(callback);
  if (instance <> nil) and
     (PClass(instance)^ = TInterfacedObjectFakeServer) then
    result := TInterfacedObjectFakeServer(instance).fOpaque
  else
    result := nil;
end;

function TServiceContainerServer.ClientReplaceConnectionID(
  old, new: TRestConnectionID; Ctxt: TRestServerUriContext): integer;
var
  i: PtrInt;
  fake: TInterfacedObjectFakeServer;
begin
  result := 0;
  if (fFakeCallbacks = nil) or
     (old <= 0) or
     (new <= 0) or
     (old = new) then
    exit;
  fFakeCallbacks.Safe.WriteLock;
  try
    for i := 0 to fFakeCallbacks.Count - 1 do
    begin
      fake := fFakeCallbacks.List[i];
      // the reply may have been lost after a successful replacement
      if (fake.fLowLevelConnectionID <> old) and
         ((Ctxt = nil) or
          (fake.fPreviousConnectionID <> old)) then
        continue;
      if Ctxt <> nil then
      begin
        if (fake.fSession = 0) or
           (fake.fSession <> Ctxt.Session) or
           fake.fReleasedOnClientSide then
          continue;
        fake.fPreviousConnectionID := old;
        fake.fLowLevelConnectionOpaque := Ctxt.Call^.LowLevelConnectionOpaque;
      end;
      fake.fLowLevelConnectionID := new;
      fake.fDisconnected := false;
      inc(result);
    end;
  finally
    fFakeCallbacks.Safe.WriteUnLock;
  end;
end;

procedure TServiceContainerServer.RecordVersionCallbackNotify(
  TableIndex: integer; Occasion: TOrmOccasion; const DeletedID: TID;
  const DeletedRevision: TRecordVersion; const AddUpdateJson: RawUtf8);
var
  i: PtrInt;
  arr: ^IServiceRecordVersionCallbackDynArray;
begin
  try
    fRestServer.AcquireExecution[execOrmWrite].Safe.Lock;
    try
      arr := @fRecordVersionCallback[TableIndex];
      for i := length(arr^) - 1 downto 0 do // downto for proper Delete
        if CallbackReleasedOnClientSide(arr^[i]) then
          // automatic removal of any released callback
          InterfaceArrayDelete(arr^, i)
        else
        try
          case Occasion of
            ooInsert:
              arr^[i].Added(AddUpdateJson);
            ooUpdate:
              arr^[i].Updated(AddUpdateJson);
            ooDelete:
              arr^[i].Deleted(DeletedID, DeletedRevision);
          end;
        except
          // on notification error -> delete this entry
          InterfaceArrayDelete(arr^, i);
        end;
    finally
      fRestServer.AcquireExecution[execOrmWrite].Safe.UnLock;
    end;
  except
    // ignore any exception here
  end;
end;

procedure TServiceContainerServer.RecordVersionNotifyAddUpdate(
  Occasion: TOrmOccasion; TableIndex: integer; const Document: TDocVariantData);
var
  json: RawUtf8;
begin
  if (Occasion in [ooInsert, ooUpdate]) and
     (fRecordVersionCallback <> nil) and
     (fRecordVersionCallback[TableIndex] <> nil) then
  begin
    json := Document.ToJson;
    RecordVersionCallbackNotify(TableIndex, Occasion, 0, 0, json);
  end;
end;

procedure TServiceContainerServer.RecordVersionNotifyAddUpdate(
  Occasion: TOrmOccasion; TableIndex: integer; const Decoder: TJsonObjectDecoder);
var
  json: RawUtf8;
begin
  if (Occasion in [ooInsert, ooUpdate]) and
     (fRecordVersionCallback <> nil) and
     (fRecordVersionCallback[TableIndex] <> nil) then
  begin
    Decoder.EncodeAsJson(json);
    RecordVersionCallbackNotify(TableIndex, Occasion, 0, 0, json);
  end;
end;

procedure TServiceContainerServer.RecordVersionNotifyDelete(
  TableIndex: integer; const ID: TID; const Revision: TRecordVersion);
begin
  if (fRecordVersionCallback <> nil) and
     (fRecordVersionCallback[TableIndex] <> nil) then
    RecordVersionCallbackNotify(TableIndex, ooDelete, ID, Revision, '');
end;

procedure TServiceContainerServer.SetServiceLog(const aLogRest: IRestOrm;
  aLogClass: TOrmServiceLogClass; const aExcludedMethodNamesCsv: RawUtf8);
var
  i, n: PtrInt;
  fact: TServiceFactory;
  excluded: TServiceContainerInterfaceMethodBits;
  methods: TInterfaceFactoryMethodBits;
  somemethods: boolean;
begin
  somemethods := aExcludedMethodNamesCsv <> '';
  if somemethods then
    SetInterfaceMethodBits(pointer(aExcludedMethodNamesCsv), true, excluded)
  else
    FillcharFast(methods, SizeOf(methods), 255);
  n := length(fInterfaceMethod);
  i := 0;
  while i < n do
  begin
    fact := fInterfaceMethod[i].InterfaceService;
    if somemethods then
    begin
      FillcharFast(methods, SizeOf(methods), 0);
      somemethods := false;
    end;
    repeat
      if (aExcludedMethodNamesCsv <> '') and
         not (byte(i) in {%H-}excluded) then
      begin
        include(methods,
          fInterfaceMethod[i].InterfaceMethodIndex - SERVICE_PSEUDO_METHOD_COUNT);
        somemethods := true;
      end;
      inc(i);
    until (i >= n) or
          (fInterfaceMethod[i].InterfaceService <> fact);
    if (aExcludedMethodNamesCsv = '') or
       somemethods then
      TServiceFactoryServer(fact).SetServiceLogByIndex(
        methods, aLogRest, aLogClass);
  end;
end;


{ ***************** Asynchronous REST Synchronisation Classes }

{ TServiceRecordVersion }

function TServiceRecordVersion.Subscribe(const SqlTableName: RawUtf8;
  const revision: TRecordVersion;
  const callback: IServiceRecordVersionCallback): boolean;
var
  table: TOrmClass;
begin
  result := false;
  if Server <> nil then
  begin
    table := Server.Model.Table[SqlTableName];
    if table <> nil then
      result := Server.RecordVersionSynchronizeSubscribeMaster(
        table, revision, callback);
  end;
end;


{ TServiceRecordVersionCallback }

constructor TServiceRecordVersionCallback.Create(aSlave: TRestServer;
  aMaster: TRestClientUri; aTable: TOrmClass; const aOnNotify: TOnBatchWrite);
begin
  if aSlave = nil then
    EServiceException.RaiseUtf8('%.Create(%): Slave=nil',
      [self, aTable]);
  fSlave := aSlave;
  fRecordVersionField := aTable.OrmProps.RecordVersionField;
  if fRecordVersionField = nil then
    EServiceException.RaiseUtf8('%.Create: % has no TRecordVersion field',
      [self, aTable]);
  fTable := aTable;
  fTableIndex := fSlave.Model.GetTableIndexExisting(aTable);
  fTableDeletedIDOffset := Int64(fTableIndex) shl ORMVERSION_DELETEID_SHIFT;
  inherited Create(aMaster, IServiceRecordVersionCallback);
  fOnNotify := aOnNotify;
end;

procedure TServiceRecordVersionCallback.SetCurrentRevision(
  const Revision: TRecordVersion; Event: TOrmOccasion);
var
  current: TRecordVersion;
begin
  current := fSlave.GetRecordVersionMax(fTableIndex);
  if (Revision < current) or
     ((Revision = current) and
      (Event <> ooInsert)) then
    EServiceException.RaiseUtf8(
      '%.SetCurrentRevision(%) on %: previous was %',
      [self, Revision, fTable, current]);
  fSlave.SetRecordVersionMax(fTableIndex, Revision);
end;

procedure TServiceRecordVersionCallback.Added(const NewContent: RawJson);
var
  rec: TOrm;
  fields: TFieldBits;
begin
  rec := fTable.Create;
  try
    rec.FillFrom(NewContent, @fields);
    if fBatch = nil then
      fSlave.Orm.Add(rec, true, true, true)
    else
      fBatch.Add(rec, true, true, fields, true);
    SetCurrentRevision(fRecordVersionField.PropInfo.GetInt64Prop(rec), ooInsert);
    if Assigned(fOnNotify) then
      fOnNotify(fBatch, ooInsert, fTable, rec.IDValue, rec, fields);
  finally
    rec.Free;
  end;
end;

procedure TServiceRecordVersionCallback.Updated(const ModifiedContent: RawJson);
var
  rec: TOrm;
  fields: TFieldBits;
begin
  rec := fTable.Create;
  try
    rec.FillFrom(ModifiedContent, @fields);
    if fBatch = nil then
      fSlave.Orm.Update(rec, fields, true)
    else
      fBatch.Update(rec, fields, true);
    SetCurrentRevision(fRecordVersionField.PropInfo.GetInt64Prop(rec), ooUpdate);
    if Assigned(fOnNotify) then
      fOnNotify(fBatch, ooUpdate, fTable, rec.IDValue, rec, fields);
  finally
    rec.Free;
  end;
end;

procedure TServiceRecordVersionCallback.Deleted(const ID: TID;
  const Revision: TRecordVersion);
var
  del: TOrmTableDeleted;
begin
  del := TOrmTableDeleted.Create;
  try
    del.IDValue := fTableDeletedIDOffset + Revision;
    del.Deleted := ID;
    if fBatch = nil then
    try
      fSlave.AcquireExecution[execOrmWrite].Safe.Lock;
      TRestOrmServer(fSlave.OrmInstance).RecordVersionDeleteIgnore := true;
      fSlave.Orm.Add(del, true, true, true);
      fSlave.Orm.Delete(fTable, ID);
    finally
      TRestOrmServer(fSlave.OrmInstance).RecordVersionDeleteIgnore := false;
      fSlave.AcquireExecution[execOrmWrite].Safe.UnLock;
    end
    else
    begin
      fBatch.Add(del, true, true);
      fBatch.Delete(fTable, ID);
    end;
    SetCurrentRevision(Revision, ooDelete);
    if Assigned(fOnNotify) then
      fOnNotify(fBatch, ooDelete, fTable, ID, nil, []);
  finally
    del.Free;
  end;
end;

procedure TServiceRecordVersionCallback.CurrentFrame(isLast: boolean);

  procedure Error(const msg: ShortString);
  begin
    fRest.InternalLog('%.CurrentFrame(%) on %: %',
      [self, isLast, fTable, msg], sllError);
  end;

begin
  if isLast then
  begin
    if fBatch = nil then
      Error('unexpected last frame');
  end
  else if fBatch <> nil then
    Error('previous active BATCH -> send pending');
  if fBatch <> nil then
  try
    fSlave.AcquireExecution[execOrmWrite].Safe.Lock;
    TRestOrmServer(fSlave.OrmInstance).RecordVersionDeleteIgnore := true;
    fSlave.Orm.BatchSend(fBatch);
  finally
    TRestOrmServer(fSlave.OrmInstance).RecordVersionDeleteIgnore := false;
    fSlave.AcquireExecution[execOrmWrite].Safe.UnLock;
    FreeAndNil(fBatch);
  end;
  if not isLast then
    fBatch := TRestBatch.Create(fSlave.OrmInstance, nil, 10000);
end;

destructor TServiceRecordVersionCallback.Destroy;
var
  timeOut: cardinal;
begin
  try
    if fBatch <> nil then
    begin
      timeOut := GetTickSec + 3;
      repeat
        SleepHiRes(10); // allow 2-3 seconds to process all pending frames
        if fBatch = nil then
          exit;
      until GetTickSec > timeOut;
      fSlave.InternalLog('%.Destroy on %: active BATCH', [self, fTable], sllError);
      fSlave.Orm.BatchSend(fBatch);
      fBatch.Free;
    end;
  finally
    inherited Destroy;
  end;
end;


initialization
  GlobalInterfaceExecuteMethod.Init;

finalization
  GlobalInterfaceExecuteMethod.Done;

end.

