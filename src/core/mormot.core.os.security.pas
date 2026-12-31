/// Framework Core Definitions of Operating System Security
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.core.os.security;

{
  *****************************************************************************

  Cross-Platform Operating System Security Definitions
  - Security IDentifier (SID) Definitions
  - Security Descriptor Self-Relative Binary Structures
  - Access Control List (DACL/SACL) Definitions
  - Conditional ACE Expressions SDDL and Binary Support
  - Active Directory Definitions
  - Security Descriptor Definition Language (SDDL)
  - TSecurityDescriptor Wrapper Object
  - Kerberos KeyTab File Support
  - Basic ASN.1 Support
  - Operating System Certificates Operation
  - Windows API Specific Security Types and Functions

  Even if most of those security definitions comes from the Windows/AD world,
    our framework (re)implemented them in a cross-platform way.
  Most definitions below refers to the official Windows Open Specifications
    document, named [MS-DTYP] in comments below.
  This low-level unit only refers to mormot.core.base and mormot.core.os.

  *****************************************************************************

  MS-DTYP: https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-dtyp
  TODO: resources attributes - see [MS-DTYP] 2.4.10.1
}

interface

{$I ..\mormot.defines.inc}

uses
  {$ifdef OSWINDOWS}
  Windows, // for Windows API Specific Security Types and Functions below
  Messages,
  {$endif OSWINDOWS}
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os;


{ ****************** Security IDentifier (SID) Definitions }

type
  /// exception class raised by this unit
  EOSSecurity = class(ExceptionWithProps);

  /// custom binary buffer type used as convenient Windows SID storage
  // - mormot.crypt.secure will recognize this type and serialize its standard
  // text as a JSON string
  RawSid = type RawByteString;
  PRawSid = ^RawSid;

  /// a dynamic array of binary SID storage buffers
  RawSidDynArray = array of RawSid;

  /// Security IDentifier (SID) Authority, encoded as 48-bit binary
  // - see [MS-DTYP] 2.4.1 SID_IDENTIFIER_AUTHORITY
  TSidAuth = array[0..5] of byte;
  PSidAuth = ^TSidAuth;

  /// Security IDentifier (SID) binary format, as retrieved e.g. by Windows API
  // - this definition is not detailed on oldest Delphi, and not available on
  // POSIX, whereas it makes sense to also have it, e.g. for server process
  // - its maximum used length is 1032 bytes (but usually much shorter)
  // - see [MS-DTYP] 2.4.2 SID
  TSid = packed record
    Revision: byte;
    SubAuthorityCount: byte;
    IdentifierAuthority: TSidAuth;
    SubAuthority: TByteToCardinal;
  end;
  PSid = ^TSid;
  PSids = array of PSid;

const
  // some internal constants used for proper inlining (as required by Delphi)
  SID_MINLEN = SizeOf(TSidAuth) + 2; // = 8
  SID_RIDLEN = SID_MINLEN + 5 * SizeOf(cardinal); // sid.SubAuthority[4] = RID
  SID_DOMAINLEN = SID_RIDLEN - SizeOf(cardinal);  // exclude RID
  SID_REV32 = ord('S') + ord('-') shl 8 + ord('1') shl 16 + ord('-') shl 24;
  SID_DOM_MASKSID = $00000401; // Revision = 1 and SubAuthorityCount = 4
  SID_DOM_MASKRID = $00000501; // Revision = 1 and SubAuthorityCount = 5
  SID_DOM_MASKAUT = $05000000; // IdentifierAuthority = S-1-5-xxx

/// a wrapper around MemCmp() on two Security IDentifier binary buffers
// - will first compare by length, then by content
function SidCompare(a, b: PSid): integer;

/// compute the actual binary length of a Security IDentifier buffer, in bytes
function SidLength(sid: PSid): PtrInt;
  {$ifdef HASINLINE} inline; {$endif}

/// allocate a RawSid instance from a PSid raw handler
procedure ToRawSid(sid: PSid; out result: RawSid);

/// initialize a TSid structure by setting Revision and length to 0
procedure FillZero(var sid: TSid); overload;

/// check if a RawSid binary buffer has the expected length of a valid SID
function IsValidRawSid(const sid: RawSid): boolean;

/// search within SID dynamic array for a given SID
function HasSid(const sids: PSids; sid: PSid): boolean;

/// search within SID dynamic array for a given dynamic array of SID buffers
function HasAnySid(const sids: PSids; const sid: RawSidDynArray): boolean;

/// append a SID buffer pointer to a dynamic array of SID buffers
procedure AddRawSid(var sids: RawSidDynArray; sid: PSid);

/// append a SID as text, following the standard representation
procedure SidAppendShort(sid: PSid; var s: ShortString);

/// convert a Security IDentifier as text, following the standard representation
function SidToText(sid: PSid): RawUtf8; overload;
  {$ifdef HASINLINE}inline;{$endif}

/// convert a Security IDentifier as text, following the standard representation
// - this function is able to convert into itself, i.e. allows sid=pointer(text)
procedure SidToText(sid: PSid; var text: RawUtf8); overload;

/// convert several Security IDentifier as text dynamic array
function SidsToText(sids: PSids): TRawUtf8DynArray;

/// convert a Security IDentifier as text, following the standard representation
function RawSidToText(const sid: RawSid): RawUtf8;

/// parse a Security IDentifier text, following the standard representation
// - won't support hexadecimal 48-bit IdentifierAuthority, i.e. S-1-0x######-..
// - will parse the input text buffer in-place, and return the next position
function TextToSid(var P: PUtf8Char; out sid: TSid): boolean;

/// parse a Security IDentifier text, following the standard representation
function TextToRawSid(const text: RawUtf8): RawSid; overload;
  {$ifdef HASINLINE} inline; {$endif}

/// parse a Security IDentifier text, following the standard representation
function TextToRawSid(const text: RawUtf8; out sid: RawSid): boolean; overload;

/// parse several Security IDentifier text, following the standard representation
function TextToRawSidArray(const text: array of RawUtf8; out sid: RawSidDynArray): boolean;

/// quickly check if a SID is in 'S-1-5-21-xx-xx-xx-RID' domain form
function SidIsDomain(s: PSid): boolean;
  {$ifdef HASINLINE} inline; {$endif}

/// truncate in-place a RID into its Domain SID
function SidToDomain(var Sid: RawSid): boolean;

/// decode a domain SID text into a generic binary RID value
// - returns true if Domain is '', or is in its 'S-1-5-21-xx-xx-xx' domain form
// - will also accepts any 'S-1-5-21-xx-xx-xx-yyy' form, e.g. the current user SID
// - if a domain SID, Dom binary buffer will contain a S-1-5-21-xx-xx-xx-0 value,
// ready to be used with KnownRidSid(), SidSameDomain(), SddlAppendSid(),
// SddlNextSid() or TSecurityDescriptor.AppendAsText functions
function TryDomainTextToSid(const Domain: RawUtf8; out Dom: RawSid): boolean;

/// quickly check if two binary SID buffers domain do overlap
// - sid should be a RID in S-1-5-21-xx-xx-xx-RID layout
// - dom should be a domain SID in S-1-5-21-xx-xx-xx[-RID] layout, typically
// from TryDomainTextToSid() output
function SidSameDomain(sid, dom: PSid): boolean;
  {$ifdef HASINLINE} inline; {$endif}

/// check if a RID is part of OldDomain, then change it into NewDomain
// - Sid should be in S-1-5-21-xx-xx-xx-RID layout
// - OldDomain/NewDomain should be in S-1-5-21-xx-xx-xx[-RID] layout
// - returns 0 if SID was not modified, or 1 if its domain part has been adjusted
function SidReplaceDomain(OldDomain, NewDomain: PSid; maxRid: cardinal;
  var Sid: RawSid): integer;

/// replace a any occurence of OldSid[] in Sid value by NewSid[]
// - length(OldSid) should equal length(NewSid)
function SidReplaceAny(const OldSid, NewSid: RawSidDynArray;
  var Sid: RawSid): integer; overload;

/// replace a any occurence of OldSid[] in Sid value by NewSid[]
// - each length(OldSid[]) should equal length(NewSid[]) and also equal SidLen
function SidReplaceAny(const OldSid, NewSid: RawSidDynArray;
  var Sid: TSid; SidLen: PtrInt): integer; overload;


type
  /// define a list of well-known Security IDentifier (SID) groups
  // - for instance, wksBuiltinAdministrators is set for local administrators
  // - warning: does not exactly match winnt.h WELL_KNOWN_SID_TYPE enumeration
  // - see [MS-DTYP] 2.4.2.4 Well-Known SID Structures
  TWellKnownSid = (
    wksNull,                                      // S-1-0-0
    wksWorld,                                     // S-1-1-0       WD
    wksLocal,                                     // S-1-2-0
    wksConsoleLogon,                              // S-1-2-1
    wksCreatorOwner,                              // S-1-3-0       CO
    wksCreatorGroup,                              // S-1-3-1       CG
    wksCreatorOwnerServer,                        // S-1-3-2
    wksCreatorGroupServer,                        // S-1-3-3
    wksCreatorOwnerRights,                        // S-1-3-4       OW
    wksIntegrityUntrusted,                        // S-1-16-0
    wksIntegrityLow,                              // S-1-16-4096   LW
    wksIntegrityMedium,                           // S-1-16-8192   ME
    wksIntegrityMediumPlus,                       // S-1-16-8448   MP
    wksIntegrityHigh,                             // S-1-16-12288  HI
    wksIntegritySystem,                           // S-1-16-16384  SI
    wksIntegrityProtectedProcess,                 // S-1-16-20480
    wksIntegritySecureProcess,                    // S-1-16-28672
    wksAuthenticationAuthorityAsserted,           // S-1-18-1
    wksAuthenticationServiceAsserted,             // S-1-18-2      SS
    wksAuthenticationFreshKeyAuth,                // S-1-18-3
    wksAuthenticationKeyTrust,                    // S-1-18-4
    wksAuthenticationKeyPropertyMfa,              // S-1-18-5
    wksAuthenticationKeyPropertyAttestation,      // S-1-18-6
    wksNtAuthority,                               // S-1-5
    wksDialup,                                    // S-1-5-1
    wksNetwork,                                   // S-1-5-2       NU
    wksBatch,                                     // S-1-5-3
    wksInteractive,                               // S-1-5-4       IU
    wksService,                                   // S-1-5-6       SU
    wksAnonymous,                                 // S-1-5-7       AN
    wksProxy,                                     // S-1-5-8
    wksEnterpriseControllers,                     // S-1-5-9       ED
    wksSelf,                                      // S-1-5-10      PS
    wksAuthenticatedUser,                         // S-1-5-11      AU
    wksRestrictedCode,                            // S-1-5-12      RC
    wksTerminalServer,                            // S-1-5-13
    wksRemoteLogonId,                             // S-1-5-14
    wksThisOrganisation,                          // S-1-5-15
    wksIisUser,                                   // S-1-5-17
    wksLocalSystem,                               // S-1-5-18      SY
    wksLocalService,                              // S-1-5-19      LS
    wksNetworkService,                            // S-1-5-20      NS
    wksLocalAccount,                              // S-1-5-113
    wksLocalAccountAndAdministrator,              // S-1-5-114
    wksBuiltinDomain,                             // S-1-5-32
    wksBuiltinAdministrators,                     // S-1-5-32-544  BA
    wksBuiltinUsers,                              // S-1-5-32-545  BU
    wksBuiltinGuests,                             // S-1-5-32-546  BG
    wksBuiltinPowerUsers,                         // S-1-5-32-547  PU
    wksBuiltinAccountOperators,                   // S-1-5-32-548  AO
    wksBuiltinSystemOperators,                    // S-1-5-32-549  SO
    wksBuiltinPrintOperators,                     // S-1-5-32-550  PO
    wksBuiltinBackupOperators,                    // S-1-5-32-551  BO
    wksBuiltinReplicator,                         // S-1-5-32-552  RE
    wksBuiltinRasServers,                         // S-1-5-32-553
    wksBuiltinPreWindows2000CompatibleAccess,     // S-1-5-32-554  RU
    wksBuiltinRemoteDesktopUsers,                 // S-1-5-32-555  RD
    wksBuiltinNetworkConfigurationOperators,      // S-1-5-32-556  NO
    wksBuiltinIncomingForestTrustBuilders,        // S-1-5-32-557
    wksBuiltinPerfMonitoringUsers,                // S-1-5-32-558  MU
    wksBuiltinPerfLoggingUsers,                   // S-1-5-32-559  LU
    wksBuiltinAuthorizationAccess,                // S-1-5-32-560
    wksBuiltinTerminalServerLicenseServers,       // S-1-5-32-561
    wksBuiltinDcomUsers,                          // S-1-5-32-562
    wksBuiltinIUsers,                             // S-1-5-32-568  IS
    wksBuiltinCryptoOperators,                    // S-1-5-32-569  CY
    wksBuiltinUnknown,                            // S-1-5-32-570
    wksBuiltinCacheablePrincipalsGroups,          // S-1-5-32-571
    wksBuiltinNonCacheablePrincipalsGroups,       // S-1-5-32-572
    wksBuiltinEventLogReadersGroup,               // S-1-5-32-573  ER
    wksBuiltinCertSvcDComAccessGroup,             // S-1-5-32-574  CD
    wksBuiltinRdsRemoteAccessServers,             // S-1-5-32-575  RA
    wksBuiltinRdsEndpointServers,                 // S-1-5-32-576  ES
    wksBuiltinRdsManagementServers,               // S-1-5-32-577  MS
    wksBuiltinHyperVAdmins,                       // S-1-5-32-578  HA
    wksBuiltinAccessControlAssistanceOperators,   // S-1-5-32-579  AA
    wksBuiltinRemoteManagementUsers,              // S-1-5-32-580  RM
    wksBuiltinDefaultSystemManagedGroup,          // S-1-5-32-581
    wksBuiltinStorageReplicaAdmins,               // S-1-5-32-582
    wksBuiltinDeviceOwners,                       // S-1-5-32-583
    wksBuiltinWriteRestrictedCode,                // S-1-5-33      WR
    wksBuiltinUserModeDriver,                     // S-1-5-84-0-0-0-0-0 UD
    wksCapabilityInternetClient,                  // S-1-15-3-1
    wksCapabilityInternetClientServer,            // S-1-15-3-2
    wksCapabilityPrivateNetworkClientServer,      // S-1-15-3-3
    wksCapabilityPicturesLibrary,                 // S-1-15-3-4
    wksCapabilityVideosLibrary,                   // S-1-15-3-5
    wksCapabilityMusicLibrary,                    // S-1-15-3-6
    wksCapabilityDocumentsLibrary,                // S-1-15-3-7
    wksCapabilityEnterpriseAuthentication,        // S-1-15-3-8
    wksCapabilitySharedUserCertificates,          // S-1-15-3-9
    wksCapabilityRemovableStorage,                // S-1-15-3-10
    wksCapabilityAppointments,                    // S-1-15-3-11
    wksCapabilityContacts,                        // S-1-15-3-12
    wksBuiltinAnyPackage,                         // S-1-15-2-1    AC
    wksBuiltinAnyRestrictedPackage,               // S-1-15-2-2
    wksNtlmAuthentication,                        // S-1-5-64-10
    wksSChannelAuthentication,                    // S-1-5-64-14
    wksDigestAuthentication);                     // S-1-5-64-21

  /// define a set of well-known SID
  TWellKnownSids = set of TWellKnownSid;

  /// define a list of well-known domain relative sub-authority RID values
  // - see [MS-DTYP] 2.4.2.4 Well-Known SID Structures
  TWellKnownRid = (
    wkrGroupReadOnly,                  // DOMAIN_GROUP_RID_ENTERPRISE_READONLY_DOMAIN_CONTROLLERS RO
    wkrUserAdmin,                      // DOMAIN_USER_RID_ADMIN  LA
    wkrUserGuest,                      // DOMAIN_USER_RID_GUEST  LG
    wkrServiceKrbtgt,                  // DOMAIN_USER_RID_KRBTGT
    wkrGroupAdmins,                    // DOMAIN_GROUP_RID_ADMINS DA
    wkrGroupUsers,                     // DOMAIN_GROUP_RID_USERS DU
    wkrGroupGuests,                    // DOMAIN_GROUP_RID_GUESTS DG
    wkrGroupComputers,                 // DOMAIN_GROUP_RID_COMPUTERS DC
    wkrGroupControllers,               // DOMAIN_GROUP_RID_CONTROLLERS DD
    wkrGroupCertAdmins,                // DOMAIN_GROUP_RID_CERT_ADMINS     CA
    wkrGroupSchemaAdmins,              // DOMAIN_GROUP_RID_SCHEMA_ADMINS   SA
    wkrGroupEntrepriseAdmins,          // DOMAIN_GROUP_RID_ENTERPRISE_ADMINS EA
    wkrGroupPolicyAdmins,              // DOMAIN_GROUP_RID_POLICY_ADMINS  PA
    wkrGroupReadOnlyControllers,       // DOMAIN_GROUP_RID_READONLY_CONTROLLERS
    wkrGroupCloneableControllers,      // DOMAIN_GROUP_RID_CLONEABLE_CONTROLLERS CN
    wkrGroupProtectedUsers,            // DOMAIN_GROUP_RID_PROTECTED_USERS AP
    wkrGroupKeyAdmins,                 // DOMAIN_GROUP_RID_KEY_ADMINS  KA
    wkrGroupEntrepriseKeyAdmins,       // DOMAIN_GROUP_RID_ENTERPRISE_KEY_ADMINS EK
    wrkGroupRasServers,                // DOMAIN_ALIAS_RID_RAS_SERVERS RS
    wrkAllowedRodcPasswordReplication, // ALLOWED_RODC_PASSWORD_REPLICATION_GROUP
    wrkDeniedRodcPasswordReplication,  // DENIED_RODC_PASSWORD_REPLICATION_GROUP
    wrkUserModeHwOperator);            // DOMAIN_ALIAS_RID_USER_MODE_HARDWARE_OPERATORS HO

  /// define a set of well-known RID
  TWellKnownRids = set of TWellKnownRid;

/// returns a Security IDentifier of a well-known SID as binary
// - is using an internal cache for the returned RawSid instances
function KnownRawSid(wks: TWellKnownSid): RawSid; overload;
  {$ifdef HASINLINE} inline; {$endif}

/// returns a Security IDentifier of a well-known SID as binary
procedure KnownRawSid(wks: TWellKnownSid; var sid: RawSid); overload;

/// returns a Security IDentifier of a well-known SID as static binary buffer
procedure KnownRawSid(wks: TWellKnownSid; var sid: TSid); overload;

/// returns a Security IDentifier of a well-known SID as standard text
// - e.g. wksBuiltinAdministrators as 'S-1-5-32-544'
function KnownSidToText(wks: TWellKnownSid): PShortString; overload;

/// recognize most well-known SID from a Security IDentifier binary buffer
// - returns wksNull if the supplied buffer was not recognized
function SidToKnown(sid: PSid): TWellKnownSid; overload;

/// recognize most well-known SID from a Security IDentifier standard text
// - returns wksNull if the supplied text was not recognized
function SidToKnown(const text: RawUtf8): TWellKnownSid; overload;

/// recognize some well-known SIDs from the supplied SID dynamic array
function SidToKnownGroups(const sids: PSids): TWellKnownSids;

/// returns a Security IDentifier of a well-known RID as binary
// - the Domain is expected to be in its 'S-1-5-21-xxxxxx-xxxxxxx-xxxxxx' layout
function KnownRawSid(wkr: TWellKnownRid; const Domain: RawUtf8): RawSid; overload;

/// returns a Security IDentifier of a well-known RID as standard text
// - the Domain is expected to be in its 'S-1-5-21-xxxxxx-xxxxxxx-xxxxxx' layout
// - e.g. wkrUserAdmin as 'S-1-5-21-xxxxxx-xxxxxxx-xxxxxx-500'
function KnownSidToText(wkr: TWellKnownRid; const Domain: RawUtf8): RawUtf8; overload;

/// compute a binary SID from a decoded binary Domain and a well-known RID
// - more efficient than KnownRawSid() overload and KnownSidToText()
procedure KnownRidSid(wkr: TWellKnownRid; dom: PSid; var result: RawSid); overload;

/// compute a static binary SID from a decoded binary Domain and a well-known RID
procedure KnownRidSid(wkr: TWellKnownRid; dom: PSid; var result: TSid); overload;

const
  /// the S-1-5-21-xx-xx-xx-RID trailer value of each known RID
  // - see [MS-DTYP] 2.4.2.4 Well-Known SID Structures
  WKR_RID: array[TWellKnownRid] of word = (
    498,    // $1f2  RO wkrGroupReadOnly
    500,    // $1f4  LA wkrUserAdmin
    501,    // $1f5  LG wkrUserGuest
    502,    // $1f6     wkrServiceKrbtgt
    512,    // $200  DA wkrGroupAdmins
    513,    // $201  DU wkrGroupUsers
    514,    // $202  DG wkrGroupGuests
    515,    // $203  DC wkrGroupComputers
    516,    // $204  DD wkrGroupControllers
    517,    // $205  CA wkrGroupCertAdmins
    518,    // $206  SA wkrGroupSchemaAdmins
    519,    // $207  EA wkrGroupEntrepriseAdmins
    520,    // $208  PA wkrGroupPolicyAdmins
    521,    // $209     wkrGroupReadOnlyControllers
    522,    // $20a  CN wkrGroupCloneableControllers
    525,    // $20d  AP wkrGroupProtectedUsers
    526,    // $20e  KA wkrGroupKeyAdmins
    527,    // $20f  EK wkrGroupEntrepriseKeyAdmins
    553,    // $229  RS wrkGroupRasServers
    571,    // $23b     wrkAllowedRodcPasswordReplication
    572,    // $23c     wrkDeniedRodcPasswordReplication
    584);   // $248  HO wrkUserModeHwOperator

  /// the maximum known RID value of S-1-5-21-xx-xx-xx-RID patterns
  WKR_RID_MAX = 584;

function ToText(w: TWellKnownSid): PShortString; overload;
function ToText(w: TWellKnownRid): PShortString; overload;


{ ****************** Security Descriptor Self-Relative Binary Structures }

type
  /// flags to specify control access to TSecurityDescriptor
  // - see e.g. [MS-DTYP] 2.4.6 SECURITY_DESCRIPTOR
  TSecControl = (
    scOwnerDefaulted,
    scGroupDefaulted,
    scDaclPresent,
    scDaclDefaulted,
    scSaclPresent,
    scSaclDefaulted,
    scDaclTrusted,
    scServerSecurity,
    scDaclAutoInheritReq,
    scSaclAutoInheritReq,
    scDaclAutoInherit,
    scSaclAutoInherit,
    scDaclProtected,
    scSaclProtected,
    scRmControlValid,
    scSelfRelative);
  /// TSecurityDescriptor.Controls to specify control access
  TSecControls = set of TSecControl;

  // map the _SECURITY_DESCRIPTOR struct in self-relative state
  // - see [MS-DTYP] 2.4.6 SECURITY_DESCRIPTOR
  TRawSD = packed record
    Revision: byte;
    Sbz1: byte;      // always DWORD-aligned
    Control: TSecControls;
    Owner: cardinal; // not pointers, but self-relative position
    Group: cardinal;
    Sacl: cardinal;
    Dacl: cardinal;
  end;
  PRawSD = ^TRawSD;

  // map the Access Control List header
  // - see [MS-DTYP] 2.4.5.1 ACL--RPC Representation
  TRawAcl = packed record
    AclRevision: byte;
    Sbz1: byte;
    AclSize: word; // including TRawAcl header + all ACEs
    AceCount: word;
    Sbz2: word;    // always DWORD-aligned
  end;
  PRawAcl = ^TRawAcl;

  /// high-level supported ACE flags in TSecAce.Flags
  // - see [MS-DTYP] 2.4.4.1 ACE_HEADER
  // - safObjectInherit: non-container child objects inherit the ACE as an
  // effective ACE
  // - safContainerInherit: child objects that are containers, such as directories,
  // inherit the ACE as an effective ACE
  // - safNoPropagateInherit: If the ACE is inherited by a child object, the
  // system clears the safObjectInherit and safContainerInherit flags in the
  // inherited ACE. This prevents the ACE from being inherited by subsequent
  // generations of objects.
  // - safInheritOnly indicates an inherit-only ACE, which does not control
  // access to the object to which it is attached. If this flag is not set,
  // the ACE is an effective ACE that controls access to the object to which
  // it is attached
  // - safInherited is used to indicate that the ACE was inherited
  // - safSuccessfulAccess is used with system-audit ACEs in a SACL to generate
  // audit messages for successful access attempts
  // - safFailedAccess is used with system-audit ACEs in a system access
  // control list (SACL) to generate audit messages for failed access attempts
  TSecAceFlag = (
    safObjectInherit,        // OI
    safContainerInherit,     // CI
    safNoPropagateInherit,   // NP
    safInheritOnly,          // IO
    safInherited,            // ID
    saf5,
    safSuccessfulAccess,     // SA
    safFailedAccess);        // FA

  /// high-level supported ACE flags in TSecAce.Flags
  TSecAceFlags = set of TSecAceFlag;

  /// standard and generic access rights in TSecAce.Mask
  // - see [MS-DTYP] 2.4.3 ACCESS_MASK
  // - well defined set of files or keys flags are defined as TSecAccessRight
  // - other sets of rights will be identified by those individual values
  TSecAccess = (
    samCreateChild,          // CC
    samDeleteChild,          // DC
    samListChildren,         // LC
    samSelfWrite,            // SW
    samReadProp,             // RP
    samWriteProp,            // WP
    samDeleteTree,           // DT
    samListObject,           // LO
    samControlAccess,        // CR
    sam9,
    sam10,
    sam11,
    sam12,
    sam13,
    sam14,
    sam15,
    samDelete,               // SD
    samReadControl,          // RC
    samWriteDac,             // WD
    samWriteOwner,           // WO
    samSynchronize,
    sam21,
    sam22,
    sam23,
    samAccessSystemSecurity,
    samMaximumAllowed,
    sam26,
    sam27,
    samGenericAll,           // GA
    samGenericExecute,       // GX
    samGenericWrite,         // GW
    samGenericRead);         // GR

  /// 32-bit standard and generic access rights in TRawAce/TSecAce.Mask
  // - see [MS-DTYP] 2.4.3 ACCESS_MASK
  // - TSecAccessRight defines specific sets for files or registry keys
  TSecAccessMask = set of TSecAccess;
  PSecAccessMask = ^TSecAccessMask;

  // map one Access Control Entry
  // - see [MS-DTYP] 2.4.4.1 ACE_HEADER
  TRawAce = packed record
    // ACE header
    AceType: byte;  // typically equals ord(TSecAceType) - 1
    AceFlags: TSecAceFlags;
    AceSize: word; // include ACE header + whole body
    // ACE body
    Mask: TSecAccessMask;
    case integer of
      0: (CommonSid:   cardinal);
      1: (ObjectFlags: cardinal;
          ObjectStart: cardinal);
  end;
  PRawAce = ^TRawAce;

  /// TRawAce/TSecAce.Mask constant values with their own SDDL identifier
  // - i.e. TSecAccessMask sets which are commonly used togethers
  // - sarFile* for files, sarKey* for registry keys, and also services
  // - note that sarKeyExecute and sarKeyRead have the actual same 32-bit value
  TSecAccessRight = (
    sarFileAll,             // FA
    sarFileRead,            // FR
    sarFileWrite,           // FW
    sarFileExecute,         // FX
    sarKeyAll,              // KA
    sarKeyRead,             // KR
    sarKeyWrite,            // KW
    sarKeyExecute);         // KE

const
  /// 'artx' prefix to identify a conditional ACE binary buffer
  // - see [MS-DTYP] 2.4.4.17.4 Conditional ACE Binary Formats
  ACE_CONDITION_SIGNATURE = $78747261;

  ACE_OBJECT_TYPE_PRESENT           = 1;
  ACE_INHERITED_OBJECT_TYPE_PRESENT = 2;

  {  cross-platform definitions of TSecAccessRight 32-bit Windows access rights }

  SAR_FILE_ALL_ACCESS      = $001f01ff;
  SAR_FILE_GENERIC_READ    = $00120089;
  SAR_FILE_GENERIC_WRITE   = $00120116;
  SAR_FILE_GENERIC_EXECUTE = $001200a0;

  SAR_KEY_ALL_ACCESS       = $000f003f;
  SAR_KEY_READ             = $00020019;
  SAR_KEY_WRITE            = $00020006;
  SAR_KEY_EXECUTE          = $00020019; // note that KEY_EXECUTE = KEY_READ

  /// match the TSecAce.Mask constant values with their own SDDL identifier
  SAR_MASK: array[TSecAccessRight] of cardinal = (
    SAR_FILE_ALL_ACCESS,       // sarFileAll
    SAR_FILE_GENERIC_READ,     // sarFileRead
    SAR_FILE_GENERIC_WRITE,    // sarFileWrite
    SAR_FILE_GENERIC_EXECUTE,  // sarFileExecute
    SAR_KEY_ALL_ACCESS,        // sarKeyAll
    SAR_KEY_READ,              // sarKeyRead
    SAR_KEY_WRITE,             // sarKeyWrite
    SAR_KEY_EXECUTE);          // sarKeyExecute = sarKeyRead

  /// specifies the user rights allowed by satObject ACE
  // - see e.g. [MS-DTYP] 2.4.4.3 ACCESS_ALLOWED_OBJECT_ACE
  samObject = [
    samCreateChild,
    samDeleteChild,
    samSelfWrite,
    samReadProp,
    samWriteProp,
    samControlAccess];

  /// alias for satMandatoryLabel so that a principal with a lower mandatory
  // level than the object cannot write to the object
  samMandatoryLabelNoWriteUp   = samCreateChild;
  /// alias for satMandatoryLabel so that a principal with a lower mandatory
  // level than the object cannot read the object
  samMandatoryLabelNoReadUp    = samDeleteChild;
  /// alias for satMandatoryLabel so that a principal with a lower mandatory
  // level than the object cannot execute the object
  samMandatoryLabelNoExecuteUp = samListChildren;


{ ****************** Access Control List (DACL/SACL) Definitions }

type
  /// high-level supported ACE kinds in TSecAce.AceType
  // - see [MS-DTYP] 2.4.4.1 ACE_HEADER
  // - satAccessAllowed/satAccessDenied allows or denies access to an object
  // for a specific trustee identified by a security identifier (SID)
  // - satAudit causes an audit message to be logged when a specified trustee
  // (identified by a SID) attempts to gain access to an object
  // - satObjectAccessAllowed/satObjectAccessDenied define an ACE that controls
  // allowed/denied access to an object, a property set, or property: in addition
  // to the access rights and SID, it includes object GUIDs and inheritance flags
  // - satCallbackAccessAllowed/satCallbackAccessDenied allows or denies access
  // to an object for a specific trustee identified by a SID, with optional
  // application data, typically a conditional ACE expression
  // - satMandatoryLabel defines an ACE for the SACL that specifies the
  // mandatory access level and policy for a securable object - masks values
  // are samMandatoryLabelNoWriteUp, samMandatoryLabelNoReadUp and
  // samMandatoryLabelNoExecuteUp
  // - satResourceAttribute defines an ACE for the specification of a resource
  // attribute associated with an object, i.e. is is used in conditional ACEs in
  // specifying access or audit policy for the resource - ending with a [MS-DTYP]
  // 2.4.10.1 CLAIM_SECURITY_ATTRIBUTE_RELATIVE_V1 resource attribute structure
  // - satScoppedPolicy defines an ACE for the purpose of applying a central
  // access policy to the resource: Mask is 0, and ends with a [MS-GPCAP] 3.2.1.1
  // CentralAccessPoliciesList structure
  TSecAceType = (
    satUnknown,
    satAccessAllowed,                 // A  0  0x00 ACCESS_ALLOWED_ACE_TYPE
    satAccessDenied,                  // D  1  0x01 ACCESS_DENIED_ACE_TYPE
    satAudit,                         // AU 2  0x02 SYSTEM_AUDIT_ACE_TYPE
    satAlarm,                         // AL 3  0x03 SYSTEM_ALARM_ACE_TYPE
    satCompoundAllowed,               //    4  0x04 ACCESS_ALLOWED_COMPOUND_ACE_TYPE
    satObjectAccessAllowed,           // OA 5  0x05 ACCESS_ALLOWED_OBJECT_ACE_TYPE
    satObjectAccessDenied,            // OD 6  0x06 ACCESS_DENIED_OBJECT_ACE_TYPE
    satObjectAudit,                   // OU 7  0x07 SYSTEM_AUDIT_OBJECT_ACE_TYPE
    satObjectAlarm,                   // OL 8  0x08 SYSTEM_ALARM_OBJECT_ACE_TYPE
    satCallbackAccessAllowed,         // XA 9  0x09 ACCESS_ALLOWED_CALLBACK_ACE_TYPE
    satCallbackAccessDenied,          // XD 10 0x0a ACCESS_DENIED_CALLBACK_ACE_TYPE
    satCallbackObjectAccessAllowed,   // ZA 11 0x0b ACCESS_ALLOWED_CALLBACK_OBJECT_ACE_TYPE
    satCallbackObjectAccessDenied,    //    12 0x0c ACCESS_DENIED_CALLBACK_OBJECT_ACE_TYPE
    satCallbackAudit,                 // XU 13 0x0d SYSTEM_AUDIT_CALLBACK_ACE_TYPE
    satCallbackAlarm,                 //    14 0x0e SYSTEM_ALARM_CALLBACK_ACE_TYPE
    satCallbackObjectAudit,           //    15 0x0f SYSTEM_AUDIT_CALLBACK_OBJECT_ACE_TYPE
    satCallbackObjectAlarm,           //    16 0x10 SYSTEM_ALARM_CALLBACK_OBJECT_ACE_TYPE
    satMandatoryLabel,                // ML 17 0x11 SYSTEM_MANDATORY_LABEL_ACE_TYPE
    satResourceAttribute,             // RA 18 0x12 SYSTEM_RESOURCE_ATTRIBUTE_ACE_TYPE
    satScoppedPolicy,                 // SP 19 0x13 SYSTEM_SCOPED_POLICY_ID_ACE_TYPE
    satProcessTrustLabel,             // TL 20 0x14 SYSTEM_PROCESS_TRUST_LABEL_ACE_TYPE
    satAccessFilter);                 // FL 21 0x15 SYSTEM_ACCESS_FILTER_ACE_TYPE
  TSecAceTypes = set of TSecAceType;

  /// define one TSecurityDescriptor Dacl[] or Sacl[] access control list (ACL)
  TSecAceScope = (
    sasDacl,
    sasSacl);

  /// result of TSecurityDescriptor.FromText and other SDDL parsing methods
  TAceTextParse = (
    atpSuccess,
    atpInvalidOwner,
    atpInvalidGroup,
    atpInvalidType,
    atpInvalidFlags,
    atpInvalidMask,
    atpInvalidUuid,
    atpNoExpression,
    atpTooManyExpressions,
    atpTooManyParenthesis,
    atpMissingParenthesis,
    atpMissingFinal,
    atpTooBigExpression,
    atpMissingExpression,
    atpUnexpectedToken,
    atpInvalidExpression,
    atpInvalidComposite,
    atpInvalidUnicode,
    atpInvalidSid,
    atpInvalidOctet,
    atpInvalidContent);

  {$A-} // both TSecAce and TSecurityDescriptor should be packed for JSON serialization

  /// define one discretionary/system access entry (ACE)
  {$ifdef USERECORDWITHMETHODS}
  TSecAce = record
  {$else}
  TSecAce = object
  {$endif USERECORDWITHMETHODS}
  public
    /// high-level supported ACE kinds
    AceType: TSecAceType;
    // the ACE flags
    Flags: TSecAceFlags;
    /// the raw ACE identifier - typically = ord(AceType) - 1
    // - if you force this type, ensure you set AceType=satUnknown before saving
    // - defined as word for proper alignment
    RawType: word;
    /// contains the associated 32-bit access mask
    Mask: TSecAccessMask;
    /// contains an associated SID, in its raw binary content
    Sid: RawSid;
    /// some optional opaque callback/resource binary data, stored after the Sid
    // - e.g. is a conditional expression binary for satConditional ACEs like
    // '(@User.Project Any_of @Resource.Project)', or for satResourceAttribute
    // is a CLAIM_SECURITY_ATTRIBUTE_RELATIVE_V1 struct
    // - may end with up to 3 zero bytes, for binary DWORD alignment
    Opaque: RawByteString;
    /// the associated Object Type GUID (satObject only)
    ObjectType: TGuid;
    /// the inherited Object Type GUID  (satObject only)
    InheritedObjectType: TGuid;
    /// remove any previous content
    procedure Clear;
    /// compare the fields of this instance with another
    function IsEqual(const ace: TSecAce): boolean;
    /// append this entry as SDDL text into an existing buffer
    // - could also generate SDDL RID placeholders, if dom binary is supplied,
    // e.g. S-1-5-21-xx-xx-xx-512 (wkrGroupAdmins) into 'DA'
    // - could also customize UUID values, e.g. with uuid = @AppendShortKnownUuid
    procedure AppendAsText(var s: ShortString; var sddl: TSynTempAdder;
      dom: PSid; uuid: TAppendShortUuid);
    /// decode a SDDL ACE textual representation into this (cleared) entry
    function FromText(var p: PUtf8Char; dom: PSid; uuid: TShortToUuid): TAceTextParse;
    /// encode this entry into a self-relative binary buffer
    // - returns the output length in bytes
    // - if dest is nil, will compute the length but won't write anything
    function ToBinary(dest: PAnsiChar): PtrInt;
    /// decode a self-relative binary buffer into this (cleared) entry
    function FromBinary(p, max: PByte): boolean;
    /// user-friendly set the properties of this ACE
    // - SID and Mask are supplied in their regular / SDDL text form
    // - returns true on success - i.e. if all input params were correct
    function Fill(sat: TSecAceType; const sidSddl, maskSddl: RawUtf8;
      dom: PSid = nil; const condExp: RawUtf8 = ''; saf: TSecAceFlags = []): boolean;
    /// get the associated SID, as SDDL text, optionally with a RID domain
    function SidText(dom: PSid = nil): RawUtf8;
    /// set the associated SID, parsed from SDDL text, optionally with a RID domain
    function SidParse(const sidSddl: RawUtf8; dom: PSid = nil): boolean;
    /// get the associated access mask, as SDDL text format
    function MaskText: RawUtf8;
    /// set the associated access mask, parsed from its SDDL text format
    function MaskParse(const maskSddl: RawUtf8): boolean;
    /// get the associated Object Type, as UUID text format
    // - to customize the output format set e.g. uuid = @AppendShortKnownUuid
    function ObjectText(uuid: TAppendShortUuid = nil): RawUtf8;
    /// get the associated Inherited Object Type, as UUID text format
    // - to customize the output format set e.g. uuid = @AppendShortKnownUuid
    function InheritedText(uuid: TAppendShortUuid = nil): RawUtf8;
    /// get the associated flags, as SDDL text format
    function FlagsText: RawUtf8;
    /// get the ACE conditional expression, as stored in Opaque binary
    function ConditionalExpression(dom: PSid = nil): RawUtf8;
    /// parse a ACE conditional expression, and assign it to the Opaque binary
    function ConditionalExpressionParse(const condExp: RawUtf8;
      dom: PSid = nil): TAceTextParse;
    /// replace all nested RID from one domain to another
    // - also within any ACE conditional expression
    function ReplaceDomainRaw(old, new: PSid; maxRid: cardinal): integer;
    /// replace all nested SID from one set of values to another
    // - also within any ACE conditional expression
    function ReplaceAnySid(const OldSid, NewSid: RawSidDynArray): integer;
  end;

  /// pointer to one ACE of the TSecurityDescriptor ACL
  PSecAce = ^TSecAce;

  /// define a discretionary/system access control list (DACL)
  // - as stored in TSecurityDescriptor Dacl[] Sacl[] access control lists (ACL)
  TSecAcl = array of TSecAce;
  PSecAcl = ^TSecAcl;

  {$A+}

const
  /// the ACE which have just a Mask and SID in their definition
  satCommon = [
    satAccessAllowed,
    satAccessDenied,
    satAudit,
    satAlarm,
    satCallbackAccessAllowed,
    satCallbackAccessDenied,
    satCallbackAudit,
    satCallbackAlarm,
    satMandatoryLabel,
    satResourceAttribute,
    satScoppedPolicy,
    satAccessFilter];

  /// the ACE which have a samObject Mask, SID and Object UUIDs in their definition
  satObject = [
    satObjectAccessAllowed,
    satObjectAccessDenied,
    satObjectAudit,
    satObjectAlarm,
    satCallbackObjectAccessAllowed,
    satCallbackObjectAccessDenied,
    satCallbackObjectAudit,
    satCallbackObjectAlarm];

  /// the ACE which have a conditional expression as TSecAce.Opaque member
  // - see [MS-DTYP] 2.4.4.17
  // - the associated conditional expression is encoded in a binary format
  // in the TSecAce.Opaque
  satConditional = [
    satCallbackAccessAllowed,
    satCallbackAccessDenied,
    satCallbackAudit,
    satCallbackObjectAccessAllowed,
    satCallbackObjectAccessDenied,
    satCallbackObjectAudit];

  /// defined in TSecAce.Flags for an ACE which has inheritance
  safInheritanceFlags = [
    safObjectInherit,
    safContainerInherit,
    safNoPropagateInherit,
    safInheritOnly];

  /// defined in TSecAce.Flags for an ACE which refers to audit
  safAuditFlags = [
    safSuccessfulAccess,
    safFailedAccess];


/// compute a self-relative binary of a given ACL array
// - as stored within a TSecurityDescriptor instance, and accepted by
// low-level WinAPI SetSystemSecurityDescriptor() function
function SecAclToBinary(const acl: TSecAcl): RawByteString;


{ ******************* Conditional ACE Expressions SDDL and Binary Support }

type
  /// token types for the conditional ACE binary storage
  // - the conditional ACE is stored as a binary tree of value/operator nodes
  // - mainly as sctLiteral, sctAttribute or sctOperator tokens
  // - TSecConditionalToken ordinal value is the stored ACE binary token byte
  // - tokens >= sctInternalFinal are never serialized, but used internally
  // during SddlNextOperand() SDDL text parsing
  // - see [MS-DTYP] 2.4.4.17.4 and following
  TSecConditionalToken = (
    sctPadding              = $00,
    sctInt8                 = $01,
    sctInt16                = $02,
    sctInt32                = $03,
    sctInt64                = $04,
    sctUnicode              = $10,
    sctOctetString          = $18,
    sctComposite            = $50,
    sctSid                  = $51,
    sctEqual                = $80,
    sctNotEqual             = $81,
    sctLessThan             = $82,
    sctLessThanOrEqual      = $83,
    sctGreaterThan          = $84,
    sctGreaterThanOrEqual   = $85,
    sctContains             = $86,
    sctExists               = $87,
    sctAnyOf                = $88,
    sctMemberOf             = $89,
    sctDeviceMemberOf       = $8a,
    sctMemberOfAny          = $8b,
    sctDeviceMemberOfAny    = $8c,
    sctNotExists            = $8d,
    sctNotContains          = $8e,
    sctNotAnyOf             = $8f,
    sctNotMemberOf          = $90,
    sctNotDeviceMemberOf    = $91,
    sctNotMemberOfAny       = $92,
    sctNotDeviceMemberOfAny = $93,
    sctAnd                  = $a0,
    sctOr                   = $a1,
    sctNot                  = $a2,
    sctLocalAttribute       = $f8,
    sctUserAttribute        = $f9,
    sctResourceAttribute    = $fa,
    sctDeviceAttribute      = $fb,
    // internal tokens - never serialized into binary
    sctInternalFinal        = $fc,
    sctInternalParenthOpen  = $fe,
    sctInternalParenthClose = $ff);
  PSecConditionalToken = ^TSecConditionalToken;

  /// binary conditional ACE integer base indicator for SDDL/display purposes
  // - see [MS-DTYP] 2.4.4.17.5 Literal Tokens
  TSecConditionalBase = (
    scbUndefined   = 0,
    scbOctal       = 1,
    scbDecimal     = 2,
    scbHexadecimal = 3);

  /// binary conditional ACE integer sign indicator for SDDL/display purposes
  // - see [MS-DTYP] 2.4.4.17.5 Literal Tokens
  TSecConditionalSign = (
    scsUndefined = 0,
    scsPositive  = 1,
    scsNegative  = 2,
    scsNone      = 3);

const
  /// literal integer ACE token types
  // - see [MS-DTYP] 2.4.4.17.5 Literal Tokens
  sctInt = [
    sctInt8 .. sctInt64];

  /// literal ACE token types
  // - see [MS-DTYP] 2.4.4.17.5 Literal Tokens
  sctLiteral =
    sctInt + [
      sctUnicode,
      sctOctetString,
      sctComposite,
      sctSid];

  /// unary relational operator ACE token types
  // - operand type must be either a SID literal, or a composite, each of
  // whose elements is a SID literal
  // - see [MS-DTYP] 2.4.4.17.6 Relational Operator Tokens
  sctUnaryOperator = [
    sctMemberOf .. sctDeviceMemberOfAny,
    sctNotMemberOf .. sctNotDeviceMemberOfAny];

  /// binary relational operator ACE token types
  // - expects two operands, left-hand-side (LHS - in simple or @Prefixed form)
  // and right-hand-side (RHS - in @Prefixed form or literal)
  // - see [MS-DTYP] 2.4.4.17.6 Relational Operator Tokens
  sctBinaryOperator = [
    sctEqual .. sctContains,
    sctAnyOf,
    sctNotContains,
    sctNotAnyOf];

  /// relational operator ACE token types
  // - see [MS-DTYP] 2.4.4.17.6 Relational Operator Tokens
  sctRelationalOperator = sctUnaryOperator + sctBinaryOperator;

  /// unary logical operator ACE token types
  // - see [MS-DTYP] 2.4.4.17.7 Logical Operator Tokens
  sctUnaryLogicalOperator = [
    sctExists,
    sctNotExists,
    sctNot];

  /// binary logical operator ACE token types
  // - see [MS-DTYP] 2.4.4.17.7 Logical Operator Tokens
  sctBinaryLogicalOperator = [
    sctAnd,
    sctOr];

  /// logical operator ACE token types
  // - operand type must be conditional expressions and/or expression terms:
  // a sctLiteral operand would return an error
  // - see [MS-DTYP] 2.4.4.17.7 Logical Operator Tokens
  sctLogicalOperator = sctUnaryLogicalOperator + sctBinaryLogicalOperator;

  /// attribute ACE token types
  // - attributes can be associated with local environments, users, resources,
  // or devices
  // - see [MS-DTYP] 2.4.4.17.8 Attribute Tokens
  sctAttribute = [
    sctLocalAttribute,
    sctUserAttribute,
    sctResourceAttribute,
    sctDeviceAttribute];

  /// operands ACE token types
  sctOperand = sctLiteral + sctAttribute;

  /// single-operand ACE token types
  sctUnary = sctUnaryOperator + sctUnaryLogicalOperator;

  /// dual-operand ACE token types
  sctBinary = sctBinaryOperator + sctBinaryLogicalOperator;

  /// operator ACE tokens
  sctOperator = sctUnary + sctBinary;

  /// maximum depth of the TAceBinaryTree/TAceTextTree resolution
  // - should be <= 255 to match the nodes index fields as byte
  // - 192 nodes seems fair enough for realistic ACE conditional expressions
  MAX_TREE_NODE = 191;

  /// maximum length, in bytes, of a TAceBinaryTree/TAceTextTree binary/text input
  // - absolute maximum is below 64KB (in TRawAce.AceSize)
  // - 8KB of conditional expression is consistent with the MAX_TREE_NODE limit
  MAX_TREE_BYTES = 8 shl 10;

type
  /// internal type used for TRawAceOperand.Int
  TRawAceOperandInt = packed record
    /// the actual value is always stored as 64-bit little-endian
    Value: Int64;
    /// can customize the sign when serialized as SDDL text
    Sign: TSecConditionalSign;
    /// can customize the base when serialized as SDDL text
    Base: TSecConditionalBase;
  end;

  /// token binary serialization for satConditional ACE literals and attributes
  // - the TSecAce.Opaque binary field starts with 'artx' ACE_CONDITION_SIGNATURE
  // and a series of entries, describing an expression tree in reverse Polish order
  // - only sctOperand do have nested fields here, because sctOperator are stored
  // as a single TSecConditionalToken byte on the binary stack
  // - see [MS-DTYP] 2.4.4.17.4 Conditional ACE Binary Formats
  TRawAceOperand = packed record
    case Token: TSecConditionalToken of
      // sctLiteral tokens
      sctInt8,
      sctInt16,
      sctInt32,
      sctInt64: (
        Int: TRawAceOperandInt);
      sctOctetString: (
        OctetBytes: cardinal;
        Octet: TByteToByte);
      sctComposite: (
        CompositeBytes: cardinal;
        Composite: TByteToByte);
      sctSid: (
        SidBytes: cardinal;
        Sid: TSid);
      sctUnicode,
      // sctAttribute tokens
      sctLocalAttribute,
      sctUserAttribute,
      sctResourceAttribute,
      sctDeviceAttribute: (
        UnicodeBytes: cardinal;
        Unicode: TByteToWideChar);
  end;
  PRawAceOperand = ^TRawAceOperand;

  /// define one node in the TAceBinaryTree.Nodes
  // - here pointers are just 8-bit indexes to the main TAceBinaryTree.Nodes[],
  // and 255 means no operand
  TAceBinaryTreeNode = packed record
    /// position of this node in the input binary or text
    Position: word;
    /// index of the left or single operand
    Left: byte;
    /// index of the right operand
    Right: byte;
  end;
  /// points to one node in the TAceBinaryTree.Nodes
  PAceBinaryTreeNode = ^TAceBinaryTreeNode;

  /// store a processing tree of a conditional ACE in binary format
  // - used for conversion from binary to SDDL text format, or execution
  // - can easily be allocated on stack for efficient process
  {$ifdef USERECORDWITHMETHODS}
  TAceBinaryTree = record
  {$else}
  TAceBinaryTree = object
  {$endif USERECORDWITHMETHODS}
  private
    ToTextDom: PSid;
    function AddNode(position, left, right: cardinal): boolean;
    procedure GetNodeText(index: byte; var u: RawUtf8);
  public
    /// the associated input storage, typically mapping an TSecAce.Opaque buffer
    Storage: PUtf8Char;
    /// number of bytes in Storage
    StorageSize: cardinal;
    /// number of TAceTreeNode stored in Tokens[] and Stack[]
    Count: byte;
    /// stores the actual tree of this conditional expression
    Nodes: array[0 .. MAX_TREE_NODE] of TAceBinaryTreeNode;
    /// fill Nodes[] tree from a binary conditional ACE
    // - this process is very fast, and requires no memory allocation
    function FromBinary(const Input: RawByteString): boolean;
    /// save the internal Stack[] nodes into a binary conditional ACE
    // - just return the Storage/StorageSize content
    function ToBinary: RawByteString;
    /// compute the SDDL conditional ACE text of the stored Stack[]
    // - use a simple recursive algorithm, with temporary RawUtf8 allocations
    function ToText(dom: PSid = nil): RawUtf8;
  end;

  /// define one node in the TAceTextTree.Nodes
  // - here pointers are just 8-bit indexes to the main TAceTextTree.Nodes[]
  TAceTextTreeNode = packed record
    /// position of this node in the input binary or text
    Position: word;
    /// actual recognized token
    Token: TSecConditionalToken;
    /// index of the left or single operand
    Left: byte;
    /// index of the right operand
    Right: byte;
    /// number of UTF-8 bytes parsed at Position
    Length: byte;
  end;

  /// store a processing tree of a conditional ACE in binary format
  // - used for conversion from SDDL text to binary format
  // - can easily be allocated on stack for efficient process
  {$ifdef USERECORDWITHMETHODS}
  TAceTextTree = record
  {$else}
  TAceTextTree = object
  {$endif USERECORDWITHMETHODS}
  private
    TextCurrent: PUtf8Char;
    TokenCurrent: TSecConditionalToken;
    Root: byte;
    ParentCount: byte;
    ToBinaryDom: PSid;
    function AddNode(position, len: cardinal): integer;
    function ParseNextToken: integer;
    function ParseExpr: integer;
    function AppendBinary(var bin: TSynTempAdder; node: integer): boolean;
    function RawAppendBinary(var bin: TSynTempAdder;
      const node: TAceTextTreeNode): boolean;
  public
    /// the associated SDDL text input storage
    Storage: PUtf8Char;
    /// number of bytes in Storage
    StorageSize: cardinal;
    /// number of TAceTreeNode stored in Tokens[] and Stack[]
    Count: byte;
    /// actual status after FromText() or ToBinary processing
    Error: TAceTextParse;
    /// stores the actual tree of this conditional expression
    Nodes: array[0 .. MAX_TREE_NODE] of TAceTextTreeNode;
    /// fill Nodes[] tree from a SDDL text conditional ACE
    // - not all input will be parsed during this initial step: only the
    // global parsing is done, not detailed Unicode or composite parsing
    function FromText(const Input: RawUtf8): TAceTextParse; overload;
    /// fill Nodes[] tree from a SDDL text conditional ACE
    // - Storage/StorageSize should have been set before calling
    function FromText: TAceTextParse; overload;
    /// save the internal Stack[] nodes into a SDDL text conditional ACE
    // - just return the Storage/StorageSize content
    function ToText: RawUtf8;
    /// compute the binary conditional ACE of the stored Stack[]
    // - will also parse the nested Unicode or composite expressions from the
    // SDDL input, so this method could also set Error and return ''
    // - no temporary memory allocation is done during this process
    function ToBinary(dom: PSid = nil): RawByteString;
  end;

/// compute the length in bytes of an ACE token binary entry
function AceTokenLength(v: PRawAceOperand): PtrUInt;

/// check if any Sid within a conditional ACE binary is part of OldDomain,
// then change it into NewDomain
// - instead of using a temp TAceBinaryTree, we implemented a O(1) direct process
// within the RawByteString binary buffer itself
function AceReplaceDomain(olddom, newdom: PSid; maxRid: cardinal;
  var opaque: RawByteString): integer;

/// replace any occurence of old[] SID into new[] within a conditional ACE binary
// - instead of using a temp TAceBinaryTree, we implemented a O(1) direct process
// within the RawByteString binary buffer itself
// - expects each length(old[]) = length(new[]) to be replaced in-place
function AceReplaceAnySid(const old, new: RawSidDynArray;
  var opaque: RawByteString): integer;


{ ****************** Active Directory Definitions }
type
  /// some known Active Directory schema attributes
  // - we embed a small list of attributes with their ObjectID for conveniency
  // - this enumeration is sorted by ATTR_UUID[] binary order
  // - [MS-ADA3] publishes a huge list of content, which is outside the scope
  // of this unit - feel free to contribute, via some pull requests
  TAdsKnownAttribute = (
    kaNull,
    kaUserAccountRestrictions,
    kaMsDsKeyCredentialLink,
    kaUserLogon,
    kaInetOrgPerson,
    kaTerminalServer,
    kaTokenGroupsGlobalAndUniversal,
    kaDsSetOwner,
    kaMemberShip,
    kaGeneralInformation,
    kaDnsHostName,
    kaDescription,
    kaDomainAdministerServer,
    kaUserChangePassword,
    kaDisplayName,
    kaPublicInformation,
    kaSendAs,
    kaSendTo,
    kaReceiveAs,
    kaDomainPassword,
    kaTerminalServerLicenseServer,
    kaCertificateEnrollment,
    kaTokenGroups,
    kaUserForceChangePassword,
    kaAllowedToAuthenticate,
    kaUnexpirePassword,
    kaX509Cert,
    kaComputer,
    kaPersonalInformation,
    kaServicePrincipalName,
    kaApplyGroupPolicy,
    kaMsTpmInformationForComputer,
    kaGroup,
    kaDsValidatedWriteComputer,
    kaPrintQueue,
    kaAddGuid,
    kaEmailInformation,
    kaWebInformation,
    kaUser,
    kaSamAccountName,
    kaPrivateInformation,
    kaMsDsAllowedToActOnBehalfOfOtherIdentity,
    kaRasInformation);

const
  /// the ObjectID of known Active Directory schema attributes
  // - this list is sorted at byte level for faster O(log(n)) binary search
  // - note that byte-level order does not follow the GUID hexa text order
  ATTR_UUID: array[TAdsKnownAttribute] of TGuid = (
    '{00000000-0000-0000-0000-000000000000}',  // kaNull
    '{4c164200-20c0-11d0-a768-00aa006e0529}',  // kaUserAccountRestrictions
    '{5b47d60f-6090-40b2-9f37-2a4de88f3063}',  // kaMsDsKeyCredentialLink
    '{5f202010-79a5-11d0-9020-00c04fc2d4cf}',  // kaUserLogon
    '{4828cc14-1437-45bc-9b07-ad6f015e5f28}',  // kaInetOrgPerson
    '{6db69a1c-9422-11d1-aebd-0000f80367c1}',  // kaTerminalServer
    '{46a9b11d-60ae-405a-b7e8-ff8a58d456d2}',  // kaTokenGroupsGlobalAndUniversal
    '{4125c71f-7fac-4ff0-bcb7-f09a41325286}',  // kaDsSetOwner
    '{bc0ac240-79a9-11d0-9020-00c04fc2d4cf}',  // kaMemberShip
    '{59ba2f42-79a2-11d0-9020-00c04fc2d3cf}',  // kaGeneralInformation
    '{72e39547-7b18-11d1-adef-00c04fd8d5cd}',  // kaDnsHostName
    '{bf967950-0de6-11d0-a285-00aa003049e2}',  // kaDescription
    '{ab721a52-1e2f-11d0-9819-00aa0040529b}',  // kaDomainAdministerServer
    '{ab721a53-1e2f-11d0-9819-00aa0040529b}',  // kaUserChangePassword
    '{bf967953-0de6-11d0-a285-00aa003049e2}',  // kaDisplayName
    '{e48d0154-bcf8-11d1-8702-00c04fb96050}',  // kaPublicInformation
    '{ab721a54-1e2f-11d0-9819-00aa0040529b}',  // kaSendAs
    '{ab721a55-1e2f-11d0-9819-00aa0040529b}',  // kaSendTo
    '{ab721a56-1e2f-11d0-9819-00aa0040529b}',  // kaReceiveAs
    '{c7407360-20bf-11d0-a768-00aa006e0529}',  // kaDomainPassword
    '{5805bc62-bdc9-4428-a5e2-856a0f4c185e}',  // kaTerminalServerLicenseServer
    '{0e10c968-78fb-11d2-90d4-00c04f79dc55}',  // kaCertificateEnrollment
    '{b7c69e6d-2cc7-11d2-854e-00a0c983f608}',  // kaTokenGroups
    '{00299570-246d-11d0-a768-00aa006e0529}',  // kaUserForceChangePassword
    '{68b1d179-0d15-4d4f-ab71-46152e79a7bc}',  // kaAllowedToAuthenticate
    '{ccc2dc7d-a6ad-4a7a-8846-c04e3cc53501}',  // kaUnexpirePassword
    '{bf967a7f-0de6-11d0-a285-00aa003049e2}',  // kaX509Cert
    '{bf967a86-0de6-11d0-a285-00aa003049e2}',  // kaComputer
    '{77b5b886-944a-11d1-aebd-0000f80367c1}',  // kaPersonalInformation
    '{f3a64788-5306-11d1-a9c5-0000f80367c1}',  // kaServicePrincipalName
    '{edacfd8f-ffb3-11d1-b41d-00a0c968f939}',  // kaApplyGroupPolicy
    '{ea1b7b93-5e48-46d5-bc6c-4df4fda78a35}',  // kaMsTpmInformationForComputer
    '{bf967a9c-0de6-11d0-a285-00aa003049e2}',  // kaGroup
    '{9b026da6-0d3c-465c-8bee-5199d7165cba}',  // kaDsValidatedWriteComputer
    '{bf967aa8-0de6-11d0-a285-00aa003049e2}',  // kaPrintQueue
    '{440820ad-65b4-11d1-a3da-0000f875ae0d}',  // kaAddGuid
    '{e45795b2-9455-11d1-aebd-0000f80367c1}',  // kaEmailInformation
    '{e45795b3-9455-11d1-aebd-0000f80367c1}',  // kaWebInformation
    '{bf967aba-0de6-11d0-a285-00aa003049e2}',  // kaUser
    '{3e0abfd0-126a-11d0-a060-00aa006c33ed}',  // kaSamAccountName
    '{91e647de-d96f-4b70-9557-d63ff4f3ccd8}',  // kaPrivateInformation
    '{3f78c3e5-f79a-46bd-a0b8-9d18116ddc79}',  // kaMsDsAllowedToActOnBehalfOfOtherIdentity
    '{037088f8-0ae1-11d2-b422-00a0c968f939}'); // kaRasInformation

  /// the official "Ldap-Display-Name" of our known Active Directory schema attributes
  ATTR_TXT: array[TAdsKnownAttribute] of RawUtf8 = (
    '',                                        // kaNull
    'User-Account-Restrictions',               // kaUserAccountRestrictions
    'ms-DS-Key-Credential-Link',               // kaMsDsKeyCredentialLink
    'User-Login',                              // kaUserLogon
    'inetOrgPerson',                           // kaInetOrgPerson
    'Terminal-Server',                         // kaTerminalServer
    'Token-Groups-Global-And-Universal',       // kaTokenGroupsGlobalAndUniversal
    'DS-Set-Owner',                            // kaDsSetOwner
    'MemberShip',                              // kaMemberShip
    'General-Information',                     // kaGeneralInformation
    'DNS-Host-Name',                           // kaDnsHostName
    'Description',                             // kaDescription
    'Domain-Administer-Server',                // kaDomainAdministerServer
    'User-Change-Password',                    // kaUserChangePassword
    'Display-Name',                            // kaDisplayName
    'Public-Information',                      // kaPublicInformation
    'Send-As',                                 // kaSendAs
    'Send-To',                                 // kaSendTo
    'Receive-As',                              // kaReceiveAs
    'Domain-Password',                         // kaDomainPassword
    'Terminal-Server-License-Server',          // kaTerminalServerLicenseServer
    'Certificate-Enrollment',                  // kaCertificateEnrollment
    'Token-Groups',                            // kaTokenGroups
    'User-Force-Change-Password',              // kaUserForceChangePassword
    'Allowed-To-Authenticate',                 // kaAllowedToAuthenticate
    'Unexpire-Password',                       // kaUnexpirePassword
    'X509-Cert',                               // kaX509Cert
    'Computer',                                // kaComputer
    'Personal-Information',                    // kaPersonalInformation
    'Service-Principal-Name',                  // kaServicePrincipalName
    'Apply-Group-Policy',                      // kaApplyGroupPolicy
    'ms-TPM-Tpm-Information-For-Computer',     // kaMsTpmInformationForComputer
    'Group',                                   // kaGroup
    'DS-Validated-Write-Computer',             // kaDsValidatedWriteComputer
    'Print-Queue',                             // kaPrintQueue
    'Add-GUID',                                // kaAddGuid
    'Email-Information',                       // kaEmailInformation
    'Web-Information',                         // kaWebInformation
    'User',                                    // kaUser
    'SAM-Account-Name',                        // kaSamAccountName
    'Private-Information',                     // kaPrivateInformation
    'ms-DS-Allowed-To-Act-On-Behalf-Of-Other-Identity',  // kaMsDsAllowedToActOnBehalfOfOtherIdentity
    'RAS-Information');                        // kaRasInformation

function ToText(a: TAdsKnownAttribute): PShortString; overload;

/// search a known AD schema attribute from its ObjectID
// - is implemented via O(log(n)) binary search within ordered ATTR_UUID[]
// - returns kaNull if the supplied TGuid was not found
function UuidToKnownAttribute(const u: TGuid): TAdsKnownAttribute;

/// recognize the "Ldap-Display-Name" of our TAdsKnownAttribute selection
// - use FindNonVoidRawUtf8I(ATTR_TXT[]) O(n) case-insensitive brute force search
// - returns kaNull if the supplied text does not match any known Ldap-Display-Name
function TextToKnownAttribute(p: PUtf8Char; len: TStrLen): TAdsKnownAttribute;

/// append an ObjectID as TAdsKnownAttribute's Ldap-Display-Name, or as UUID hexa
// - if u is a TAdsKnownAttribute, append its ATTR_TXT[] text
// - otherwise, append regular '3f2504e0-4f89-11d3-9a0c-0305e82c3301' text
// - can be used as TAppendShortUuid optional parameter for SDDL generation
// functions, e.g. SecurityDescriptorToText()
// - you can also define your own TAppendShortUuid function
// - use fast O(log(n)) binary search in CPU L1 cache over ATTR_UUID[] items
procedure AppendShortKnownUuid(const u: TGuid; var s: ShortString);

/// convert an ObjectID as UTF-8 text
// - used e.g. by TSecAce.ObjectText and TSecAce.InheritedText
// - to customize the output format set e.g. uuid = @AppendShortKnownUuid
procedure ObjectUuidToText({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif}
  guid: TGuid; uuid: TAppendShortUuid; var Text: RawUtf8);

/// parse an ObjectID, recognizing TAdsKnownAttribute's Ldap-Display-Name or UUID hexa
// - can be used as TShortToUuid optional parameter for SDDL parsing
// - you can also define your own TShortToUuidfunction
// - use O(n) case-insensitive brute force search over ATTR_TXT[] values
function ShortToKnownUuid(const text: ShortString; out uuid: TGuid): boolean;

/// return a human-friendly algorithm name from a OID text of most used X.509
// Certificate signature algorithms
// - returns e.g. 'sha256RSA' for CertAlgoName('1.2.840.113549.1.1.11')
// - returns '' if the OID is not known
function CertAlgoName(const OID: RawUtf8): RawUtf8;

/// return the hash algorithm name from a OID text of a X.509 Certificate
// signature algorithm
// - returns e.g. 'SHA256' for CertAlgoHash('1.2.840.113549.1.1.11')
// - returns '' if the OID is not known
function CertAlgoHash(const OID: RawUtf8): RawUtf8;


{ ****************** Security Descriptor Definition Language (SDDL) }

/// parse a SID from its SDDL text form into its binary buffer
// - recognize TWellKnownSid SDDL identifiers, e.g. 'WD' into S-1-1-0 (wksWorld)
// - with optional TWellKnownRid recognition if dom binary is supplied, e.g.
// 'DA' identifier into S-1-5-21-xx-xx-xx-512 (wkrGroupAdmins)
function SddlNextSid(var p: PUtf8Char; var sid: RawSid; dom: PSid): boolean; overload;

/// parse a SID from its SDDL text form into its static binary buffer
function SddlNextSid(var p: PUtf8Char; out sid: TSid; dom: PSid): boolean; overload;

/// append a binary SID as SDDL text form
// - recognize TWellKnownSid into SDDL text, e.g. S-1-1-0 (wksWorld) into 'WD'
// - with optional TWellKnownRid recognition if dom binary is supplied, e.g.
// S-1-5-21-xx-xx-xx-512 (wkrGroupAdmins) into 'DA'
procedure SddlAppendSid(var s: ShortString; sid, dom: PSid);

/// parse a TSecAce.Mask 32-bit value from its SDDL text
function SddlNextMask(var p: PUtf8Char; var mask: TSecAccessMask): boolean;

/// append a TSecAce.Mask 32-bit value as SDDL text form
procedure SddlAppendMask(var s: ShortString; mask: TSecAccessMask);

/// parse a TSecAce.Opaque value from its SDDL text
// - use a TAceTextTree for the SDDL parsing
function SddlNextOpaque(var p: PUtf8Char; var ace: TSecAce): TAceTextParse;

/// append a binary ACE literal or attribute as SDDL text form
// - see [MS-DTYP] 2.5.1.2.2 @Prefixed Attribute Name Form and
// [MS-DTYP] 2.5.1.1 SDDL Syntax
// - returns true on success, false if the input is not (yet) supported
function SddlAppendOperand(var s: ShortString; v: PRawAceOperand; dom: PSid): boolean;

/// return the SDDL text form of a binary ACE literal or attribute
// - just a wrapper around SddlAppendLiteral()
procedure SddlOperandToText(v: PRawAceOperand; dom: PSid; out u: RawUtf8);

/// return the SDDL text form of a binary ACE unary operator
// - and free the l supplied variable
procedure SddlUnaryToText(tok: TSecConditionalToken; var l, u: RawUtf8);

/// return the SDDL text form of a binary ACE binary operator
// - and free the l and r supplied variables
procedure SddlBinaryToText(tok: TSecConditionalToken; var l, r, u: RawUtf8);

/// append a TSecAce.Opaque value as SDDL text form
// - use a TAceBinaryTree for the binary to SDDL processing
procedure SddlAppendOpaque(var s: TSynTempAdder; const ace: TSecAce; dom: PSid);

/// parse the next conditional ACE token from its SDDL text
// - see [MS-DTYP] 2.5.1.1 SDDL Syntax
// - identify some internal "fake" tokens >= sctInternalFinal
function SddlNextOperand(var p: PUtf8Char): TSecConditionalToken;


// defined for unit tests only
function KnownSidToSddl(wks: TWellKnownSid): RawUtf8;
function KnownRidToSddl(wkr: TWellKnownRid): RawUtf8;
function SddlToKnownSid(const sddl: RawUtf8; out wks: TWellKnownSid): boolean;
function SddlToKnownRid(const sddl: RawUtf8; out wkr: TWellKnownRid): boolean;

const
  { SDDL standard identifiers using TShort3 for efficient 32-bit alignment }

  /// define how ACE kinds in TSecAce.AceType are stored as SDDL
  SAT_SDDL: array[TSecAceType] of TShort3 = (
    '',    // satUnknown
    'A',   // satAccessAllowed
    'D',   // satAccessDenied
    'AU',  // satAudit
    'AL',  // satAlarm
    '',    // satCompoundAllowed
    'OA',  // satObjectAccessAllowed
    'OD',  // satObjectAccessDenied
    'OU',  // satObjectAudit
    'OL',  // satObjectAlarm
    'XA',  // satCallbackAccessAllowed
    'XD',  // satCallbackAccessDenied
    'ZA',  // satCallbackObjectAccessAllowed
    '',    // satCallbackObjectAccessDenied
    'XU',  // satCallbackAudit
    '',    // satCallbackAlarm
    '',    // satCallbackObjectAudit
    '',    // satCallbackObjectAlarm
    'ML',  // satMandatoryLabel
    'RA',  // satResourceAttribute
    'SP',  // satScoppedPolicy
    'TL',  // satProcessTrustLabel
    'FL'); // satAccessFilter

  /// define how ACE flags in TSecAce.Flags are stored as SDDL
  SAF_SDDL: array[TSecAceFlag] of TShort3 = (
    'OI',  // safObjectInherit
    'CI',  // safContainerInherit
    'NP',  // safNoPropagateInherit
    'IO',  // safInheritOnly
    'ID',  // safInherited
    '',    // saf5
    'SA',  // safSuccessfulAccess
    'FA'); // safFailedAccess

  /// define how ACE access rights bits in TSecAce.Mask are stored as SDDL
  SAM_SDDL: array[TSecAccess] of TShort3 = (
    'CC',  // samCreateChild
    'DC',  // samDeleteChild
    'LC',  // samListChildren
    'SW',  // samSelfWrite
    'RP',  // samReadProp
    'WP',  // samWriteProp
    'DT',  // samDeleteTree
    'LO',  // samListObject
    'CR',  // samControlAccess
    '',    // sam9
    '',    // sam10
    '',    // sam11
    '',    // sam12
    '',    // sam13
    '',    // sam14
    '',    // sam15
    'SD',  // samDelete
    'RC',  // samReadControl
    'WD',  // samWriteDac
    'WO',  // samWriteOwner
    '',    // samSynchronize
    '',    // sam21
    '',    // sam22
    '',    // sam23
    '',    // samAccessSystemSecurity
    '',    // samMaximumAllowed
    '',    // sam26
    '',    // sam27
    'GA',  // samGenericAll
    'GX',  // samGenericExecute
    'GW',  // samGenericWrite
    'GR'); // samGenericRead

  /// define how full 32-bit ACE access rights in TSecAce.Mask are stored as SDDL
  SAR_SDDL: array[TSecAccessRight] of TShort3 = (
    'FA',  //  sarFileAll
    'FR',  //  sarFileRead
    'FW',  //  sarFileWrite
    'FX',  //  sarFileExecute
    'KA',  //  sarKeyAll
    'KR',  //  sarKeyRead
    'KW',  //  sarKeyWrite
    'KX'); //  sarKeyExecute

  /// define how a sctAttribute is stored as SDDL
  ATTR_SDDL: array[sctLocalAttribute .. sctDeviceAttribute] of TShort15 = (
   '',            // sctLocalAttribute
   '@User.',      // sctUserAttribute
   '@Resource.',  // sctResourceAttribute
   '@Device.');   // sctDeviceAttribute

  /// lookup of sctOperator tokens, for SDDL_OPER_TXT[] and SDDL_OPER_INDEX[]
  SDDL_OPER: array[1 .. 23] of TSecConditionalToken = (
    sctEqual,
    sctNotEqual,
    sctLessThan,
    sctLessThanOrEqual,
    sctGreaterThan,
    sctGreaterThanOrEqual,
    sctContains,
    sctExists,
    sctAnyOf,
    sctMemberOf,
    sctDeviceMemberOf,
    sctMemberOfAny,
    sctDeviceMemberOfAny,
    sctNotExists,
    sctNotContains,
    sctNotAnyOf,
    sctNotMemberOf,
    sctNotDeviceMemberOf,
    sctNotMemberOfAny,
    sctNotDeviceMemberOfAny,
    sctAnd,
    sctOr,
    sctNot);

  /// define how a sctOperator is stored as SDDL
  // - used e.g. as SDDL_OPER_TXT[SDDL_OPER_INDEX[v^.Token]]
  // - see [MS-DTYPE] 2.4.4.17.6 and 2.4.4.17.7
  SDDL_OPER_TXT: array[0 .. high(SDDL_OPER)] of RawUtf8 = (
    '',
    '==',                       // sctEqual
    '!=',                       // sctNotEqual
    '<',                        // sctLessThan
    '<=',                       // sctLessThanOrEqual
    '>',                        // sctGreaterThan
    '>=',                       // sctGreaterThanOrEqual
    'Contains',                 // sctContains = 7
    'Exists',                   // sctExists
    'Any_of',                   // sctAnyOf
    'Member_of',                // sctMemberOf
    'Device_Member_of',         // sctDeviceMemberOf
    'Member_of_Any',            // sctMemberOfAny
    'Device_Member_of_Any',     // sctDeviceMemberOfAny
    'Not_Exists',               // sctNotExists
    'Not_Contains',             // sctNotContains
    'Not_Any_of',               // sctNotAnyOf
    'Not_Member_of',            // sctNotMemberOf
    'Not_Device_Member_of',     // sctNotDeviceMemberOf
    'Not_Member_of_Any',        // sctNotMemberOfAny
    'Not_Device_Member_of_Any', // sctNotDeviceMemberOfAny = 20
    ' && ',                     // sctAnd
    ' || ',                     // sctOr
    '!');                       // sctNot

  /// used during SDDL parsing to stop identifier names
  SDDL_END_IDENT = [#0 .. ' ', '=', '!', '<', '>', '{', '(', ')'];

  /// lookup table of SDDL two-chars identifiers over TWellKnownSid
  SDDL_WKS: array[1..48] of TWellKnownSid = (
    wksWorld,                                     // S-1-1-0       WD
    wksCreatorOwner,                              // S-1-3-0       CO
    wksCreatorGroup,                              // S-1-3-1       CG
    wksCreatorOwnerRights,                        // S-1-3-4       OW
    wksIntegrityLow,                              // S-1-16-4096   LW
    wksIntegrityMedium,                           // S-1-16-8192   ME
    wksIntegrityMediumPlus,                       // S-1-16-8448   MP
    wksIntegrityHigh,                             // S-1-16-12288  HI
    wksIntegritySystem,                           // S-1-16-16384  SI
    wksAuthenticationServiceAsserted,             // S-1-18-2      SS
    wksNetwork,                                   // S-1-5-2       NU
    wksInteractive,                               // S-1-5-4       IU
    wksService,                                   // S-1-5-6       SU
    wksAnonymous,                                 // S-1-5-7       AN
    wksEnterpriseControllers,                     // S-1-5-9       ED
    wksSelf,                                      // S-1-5-10      PS
    wksAuthenticatedUser,                         // S-1-5-11      AU
    wksRestrictedCode,                            // S-1-5-12      RC
    wksLocalSystem,                               // S-1-5-18      SY
    wksLocalService,                              // S-1-5-19      LS
    wksNetworkService,                            // S-1-5-20      NS
    wksBuiltinAdministrators,                     // S-1-5-32-544  BA
    wksBuiltinUsers,                              // S-1-5-32-545  BU
    wksBuiltinGuests,                             // S-1-5-32-546  BG
    wksBuiltinPowerUsers,                         // S-1-5-32-547  PU
    wksBuiltinAccountOperators,                   // S-1-5-32-548  AO
    wksBuiltinSystemOperators,                    // S-1-5-32-549  SO
    wksBuiltinPrintOperators,                     // S-1-5-32-550  PO
    wksBuiltinBackupOperators,                    // S-1-5-32-551  BO
    wksBuiltinReplicator,                         // S-1-5-32-552  RE
    wksBuiltinPreWindows2000CompatibleAccess,     // S-1-5-32-554  RU
    wksBuiltinRemoteDesktopUsers,                 // S-1-5-32-555  RD
    wksBuiltinNetworkConfigurationOperators,      // S-1-5-32-556  NO
    wksBuiltinPerfMonitoringUsers,                // S-1-5-32-558  MU
    wksBuiltinPerfLoggingUsers,                   // S-1-5-32-559  LU
    wksBuiltinIUsers,                             // S-1-5-32-568  IS
    wksBuiltinCryptoOperators,                    // S-1-5-32-569  CY
    wksBuiltinEventLogReadersGroup,               // S-1-5-32-573  ER
    wksBuiltinCertSvcDComAccessGroup,             // S-1-5-32-574  CD
    wksBuiltinRdsRemoteAccessServers,             // S-1-5-32-575  RA
    wksBuiltinRdsEndpointServers,                 // S-1-5-32-576  ES
    wksBuiltinRdsManagementServers,               // S-1-5-32-577  MS
    wksBuiltinHyperVAdmins,                       // S-1-5-32-578  HA
    wksBuiltinAccessControlAssistanceOperators,   // S-1-5-32-579  AA
    wksBuiltinRemoteManagementUsers,              // S-1-5-32-580  RM
    wksBuiltinWriteRestrictedCode,                // S-1-5-33      WR
    wksBuiltinUserModeDriver,                     // S-1-5-84-0-0-0-0-0 UD
    wksBuiltinAnyPackage);                        // S-1-15-2-1    AC

  /// lookup table of SDDL two-chars identifiers over TWellKnownRid
  SDDL_WKR: array[1..18] of TWellKnownRid = (
    wkrGroupReadOnly,                // RO
    wkrUserAdmin,                    // LA
    wkrUserGuest,                    // LG
    wkrGroupAdmins,                  // DA
    wkrGroupUsers,                   // DU
    wkrGroupGuests,                  // DG
    wkrGroupComputers,               // DC
    wkrGroupControllers,             // DD
    wkrGroupCertAdmins,              // CA
    wkrGroupSchemaAdmins,            // SA
    wkrGroupEntrepriseAdmins,        // EA
    wkrGroupPolicyAdmins,            // PA
    wkrGroupCloneableControllers,    // CN
    wkrGroupProtectedUsers,          // AP
    wkrGroupKeyAdmins,               // KA
    wkrGroupEntrepriseKeyAdmins,     // EK
    wrkGroupRasServers,              // RS
    wrkUserModeHwOperator);          // HO

{
 Here is the current list of all SID known identifiers, matching the reference
   from https://learn.microsoft.com/en-us/windows/win32/secauthz/sid-strings
 (table generated by uncommenting a ConsoleWrite() in TTestCoreBase._SDDL tests)

   AA = wksBuiltinAccessControlAssistanceOperators
   AC = wksBuiltinAnyPackage
   AN = wksAnonymous
   AO = wksBuiltinAccountOperators
   AP = wkrGroupProtectedUsers
   AU = wksAuthenticatedUser
   BA = wksBuiltinAdministrators
   BG = wksBuiltinGuests
   BO = wksBuiltinBackupOperators
   BU = wksBuiltinUsers
   CA = wkrGroupCertAdmins
   CD = wksBuiltinCertSvcDComAccessGroup
   CG = wksCreatorGroup
   CN = wkrGroupCloneableControllers
   CO = wksCreatorOwner
   CY = wksBuiltinCryptoOperators
   DA = wkrGroupAdmins
   DC = wkrGroupComputers
   DD = wkrGroupControllers
   DG = wkrGroupGuests
   DU = wkrGroupUsers
   EA = wkrGroupEntrepriseAdmins
   ED = wksEnterpriseControllers
   EK = wkrGroupEntrepriseKeyAdmins
   ER = wksBuiltinEventLogReadersGroup
   ES = wksBuiltinRdsEndpointServers
   HA = wksBuiltinHyperVAdmins
   HI = wksIntegrityHigh
   HO = wrkUserModeHwOperator
   IS = wksBuiltinIUsers
   IU = wksInteractive
   KA = wkrGroupKeyAdmins
   LA = wkrUserAdmin
   LG = wkrUserGuest
   LS = wksLocalService
   LU = wksBuiltinPerfLoggingUsers
   LW = wksIntegrityLow
   ME = wksIntegrityMedium
   MP = wksIntegrityMediumPlus
   MS = wksBuiltinRdsManagementServers
   MU = wksBuiltinPerfMonitoringUsers
   NO = wksBuiltinNetworkConfigurationOperators
   NS = wksNetworkService
   NU = wksNetwork
   OW = wksCreatorOwnerRights
   PA = wkrGroupPolicyAdmins
   PO = wksBuiltinPrintOperators
   PS = wksSelf
   PU = wksBuiltinPowerUsers
   RA = wksBuiltinRdsRemoteAccessServers
   RC = wksRestrictedCode
   RD = wksBuiltinRemoteDesktopUsers
   RE = wksBuiltinReplicator
   RM = wksBuiltinRemoteManagementUsers
   RO = wkrGroupReadOnly
   RS = wrkGroupRasServers
   RU = wksBuiltinPreWindows2000CompatibleAccess
   SA = wkrGroupSchemaAdmins
   SI = wksIntegritySystem
   SO = wksBuiltinSystemOperators
   SS = wksAuthenticationServiceAsserted
   SU = wksService
   SY = wksLocalSystem
   UD = wksBuiltinUserModeDriver
   WD = wksWorld
   WR = wksBuiltinWriteRestrictedCode
}

var
  { globals filled during unit initialization from actual code constants }

  /// allow to quickly check if a TWellKnownSid has a SDDL identifier
  wksWithSddl: TWellKnownSids;

  /// allow to quickly check if a TWellKnownRid has a SDDL identifier
  wkrWithSddl: TWellKnownRids;

  /// allow to quickly check if a TSecAccess has a SDDL identifier
  samWithSddl: TSecAccessMask;

  /// O(1) lookup table used e.g. as SDDL_OPER_TXT[SDDL_OPER_INDEX[v^.Token]]
  SDDL_OPER_INDEX: array[TSecConditionalToken] of byte;


{ ****************** TSecurityDescriptor Wrapper Object }

type
  /// custom binary buffer type used as Windows self-relative Security Descriptor
  // - mormot.crypt.secure will recognize this type and serialize its SDDL
  // text as a JSON string
  RawSecurityDescriptor = type RawByteString;
  PRawSecurityDescriptor = ^RawSecurityDescriptor;

  /// define the information stored in a TSecurityDescriptor
  // - maps the TSecurityDescriptor Owner, Group, Dacl[] and Sacl[] properties
  // - also matches OWNER_SECURITY_INFORMATION, GROUP_SECURITY_INFORMATION,
  // DACL_SECURITY_INFORMATION and SACL_SECURITY_INFORMATION WinAPI flags
  TSecurityDescriptorInfo = (
   sdiOwner,
   sdiGroup,
   sdiDacl,
   sdiSacl);

  /// define the extend of information stored in a TSecurityDescriptor
  // - used e.g. for the TSecurityDescriptor.Modified flags
  TSecurityDescriptorInfos = set of TSecurityDescriptorInfo;

  {$A-} // both TSecAce and TSecurityDescriptor should be packed for JSON serialization

  /// high-level cross-platform support of one Windows Security Descriptor
  // - can be loaded and exported as self-relative binary or SDDL text
  // - JSON is supported via SecurityDescriptorToJson() and
  // SecurityDescriptorFromJson() from mormot.crypt.secure
  // - high level wrapper of [MS-DTYP] 2.4.6 SECURITY_DESCRIPTOR
  {$ifdef USERECORDWITHMETHODS}
  TSecurityDescriptor = record
  {$else}
  TSecurityDescriptor = object
  {$endif USERECORDWITHMETHODS}
  private
    function NextAclFromText(var p: PUtf8Char; dom: PSid; uuid: TShortToUuid;
      scope: TSecAceScope): TAceTextParse;
    procedure AclToText(var sddl: TSynTempAdder; dom: PSid; uuid: TAppendShortUuid;
      scope: TSecAceScope);
    function InternalAdd(scope: TSecAceScope; out acl: PSecAcl): PSecAce;
    function InternalAdded(scope: TSecAceScope; ace: PSecAce; acl: PSecAcl;
      success: boolean): PSecAce;
  public
    /// the owner security identifier (SID)
    // - typically a User or Group able to modify the resource's descriptor
    Owner: RawSid;
    /// the primary group SID
    // - not used in practice on Windows - may be populated for POSIX systems
    Group: RawSid;
    /// discretionary access control list
    // - defines what access a SID is given
    Dacl: TSecAcl;
    /// system access control list
    // - defines the rules for generating audit events when resource is accessed
    Sacl: TSecAcl;
    /// control flags of this Security Descriptor
    Flags: TSecControls;
    /// which fields have been modified by Add() or other write methods
    // - can then be applied, e.g. on Windows, via SetSystemSecurityDescriptor()
    Modified: TSecurityDescriptorInfos;
    /// remove any previous content
    procedure Clear;
    /// compare the fields of this instance with another
    function IsEqual(const sd: TSecurityDescriptor): boolean;
    /// decode a self-relative binary Security Descriptor buffer
    function FromBinary(p: PByteArray; len: cardinal): boolean; overload;
    /// decode a self-relative binary Security Descriptor buffer
    function FromBinary(const Bin: RawSecurityDescriptor): boolean; overload;
    /// decode a self-relative binary Security Descriptor buffer
    // - this method will parse the binary but won't first validate its input
    // because it has no len to supply to IsValidSecurityDescriptor()
    function FromBinary(p: PByteArray): boolean; overload;
    /// encode this Security Descriptor into a self-relative binary buffer
    function ToBinary: RawSecurityDescriptor;
    /// decode a Security Descriptor from its SDDL textual representation
    // - could also recognize SDDL RID placeholders, with the specified
    // RidDomain in its 'S-1-5-21-xxxxxx-xxxxxxx-xxxxxx' text form
    // - recognize Ldap-Display-Name of TAdsKnownAttribute if uuid=@ShortToKnownUuid
    function FromText(const SddlText: RawUtf8;
      const RidDomain: RawUtf8 = ''; uuid: TShortToUuid = nil): TAceTextParse; overload;
    /// decode a Security Descriptor from its SDDL textual representation
    function FromText(var p: PUtf8Char; dom: PSid = nil; uuid: TShortToUuid = nil;
      endchar: AnsiChar = #0): TAceTextParse; overload;
    /// encode this Security Descriptor into its SDDL textual representation
    // - could also generate SDDL RID placeholders, from the specified
    // RidDomain in its 'S-1-5-21-xxxxxx-xxxxxxx-xxxxxx' text form
    // - could also customize UUID values, e.g. with uuid = @AppendShortKnownUuid
    function ToText(const RidDomain: RawUtf8 = '';
      uuid: TAppendShortUuid = nil): RawUtf8;
    /// append this Security Descriptor as SDDL text into an existing buffer
    // - could also generate SDDL RID placeholders, if dom binary is supplied,
    // e.g. S-1-5-21-xx-xx-xx-512 (wkrGroupAdmins) into 'DA'
    // - could also customize UUID values, e.g. with uuid = @AppendShortKnownUuid
    procedure AppendAsText(var sddl: TSynTempAdder; dom: PSid = nil;
      uuid: TAppendShortUuid = nil);
    /// add one new ACE to the DACL (or SACL)
    // - SID and Mask are supplied in their regular / SDDL text form, with
    // dom optionally able to recognize SDDL RID placeholders
    // - add to Dacl[] unless scope is sasSacl so it is added to Sacl[]
    // - return nil on sidText/maskSddl parsing error, or the newly added entry
    function Add(sat: TSecAceType; const sidText, maskSddl: RawUtf8;
      dom: PSid = nil; const condExp: RawUtf8 = ''; scope: TSecAceScope = sasDacl;
      saf: TSecAceFlags = []): PSecAce; overload;
    /// add one new ACE to the DACL (or SACL) from SDDL text
    // - dom <> nil would enable SDDL RID placeholders recognition
    // - recognize Ldap-Display-Name of TAdsKnownAttribute if uuid=@ShortToKnownUuid
    // - add to Dacl[] unless scope is sasSacl so it is added to Sacl[]
    // - return nil on sddl input text parsing error, or the newly added entry
    function Add(const sddl: RawUtf8; dom: PSid = nil; uuid: TShortToUuid = nil;
      scope: TSecAceScope = sasDacl): PSecAce; overload;
    /// delete one ACE from the DACL (or SACL)
    procedure Delete(index: PtrUInt; scope: TSecAceScope = sasDacl);
    /// change all well-known RIDs for a given domain to another
    // - replace only well-known RID < WKR_RID_MAX, not any machine/user ID
    // - just wrap TryDomainTextToSid() and the ReplaceDomainRaw() functions
    // - returns the number of entries changed in the input, including both
    // Owner/Group and nested ACE (and conditionals)
    // - returns -1 if OldDomain/NewDomain are no valid S-1-5-21-xx-xx-xx[-rid]
    function ReplaceDomain(const OldDomain, NewDomain: RawUtf8;
      maxRid: cardinal = WKR_RID_MAX): integer;
    /// change all well-known RIDs for a given domain to another, from raw binary
    function ReplaceDomainRaw(OldDomain, NewDomain: PSid;
      maxRid: cardinal): integer;
    /// change all occurrences of a given SID value
    // - returns the number of entries changed in the input, including both
    // Owner/Group and nested ACE (and conditionals)
    // - returns -1 if OldSid/NewSid are no valid SID text, or with unequal length
    function ReplaceSid(const OldSid, NewSid: RawUtf8): integer; overload;
    /// change all occurrences of one or several given SID value(s)
    // - returns the number of entries changed in the input, or -1 on invalid SID
    // - each and every old/new SID lengths should match for in-place replacement
    // of the Opaque binary content
    function ReplaceSid(const OldSid, NewSid: array of RawUtf8): integer; overload;
    /// change all occurrences of one or several given SID raw value(s)
    function ReplaceSidRaw(const OldSid, NewSid: RawSidDynArray): integer; overload;
  end;

  {$A+}

/// check the conformity of a self-relative binary Security Descriptor buffer
// - only check the TSecurityDescriptor main fields consistency
function IsValidSecurityDescriptor(p: PByteArray; len: cardinal): boolean;

/// convert a self-relative Security Descriptor buffer as text (SDDL or hexa)
// - will wrap our TSecurityDescriptor binary decoder / SDDL encoder on all platforms
// - returns true if the conversion succeeded
// - returns false, and don't change the text value on rendering error
// - function is able to convert the value itself, i.e. allows @sd = @text
// - could also generate SDDL RID placeholders, if dom binary is supplied,
// e.g. S-1-5-21-xx-xx-xx-512 (wkrGroupAdmins) into 'DA'
// - you can customize the UUID ACE output e.g. with uuid = @AppendShortKnownUuid
// - on Windows, see also the native CryptoApi.SecurityDescriptorToText()
function SecurityDescriptorToText(const sd: RawSecurityDescriptor;
  var text: RawUtf8; dom: PSid = nil; uuid: TAppendShortUuid = nil): boolean;


{ ****************** Kerberos KeyTab File Support }

const
  ENCTYPE_DES3_CBC_SHA1              = $10; // =16 (deprecated)
  ENCTYPE_AES128_CTS_HMAC_SHA1_96    = $11; // =17 from RFC 3962
  ENCTYPE_AES256_CTS_HMAC_SHA1_96    = $12; // =18
  ENCTYPE_AES128_CTS_HMAC_SHA256_128 = $13; // =19 from RFC 8009 - libktb5 1.15+
  ENCTYPE_AES256_CTS_HMAC_SHA384_192 = $14; // =20

  /// the standard KeyTab encoding names - do not change
  ENCTYPE_NAME: array[$11 .. $14] of RawUtf8 = (
    'aes128-cts-hmac-sha1-96',    'aes256-cts-hmac-sha1-96',
    'aes128-cts-hmac-sha256-128', 'aes256-cts-hmac-sha384-192');

type
  /// store one KeyTab entry in a TKerberosKeyTab storage
  TKerberosKeyEntry = record
    /// when the key was established for that principal
    Timestamp: TUnixTime;
    /// 16 bit value indicating the keytype, as indicated in RFC3962
    // - e.g. ENCTYPE_AES128_CTS_HMAC_SHA1_96 or ENCTYPE_AES256_CTS_HMAC_SHA1_96
    EncType: integer;
    /// 32-bit version number of the key
    KeyVersion: integer;
    /// 32 bit name_type
    // - almost certainly 1 meaning KRB5_NT_PRINCIPAL
    NameType: integer;
    /// the principal name of the keytab e.g. 'HTTP/www.foo.net@FOO.NET'
    Principal: RawUtf8;
    /// the associated binary key content
    Key: RawByteString;
  end;
  TKerberosKeyEntries = array of TKerberosKeyEntry;

  /// Kerberos KeyTab file basic read/write support
  // - TKerberosKeyTabGenerator from mormot.crypt.secure can compute a new key
  TKerberosKeyTab = class(TSynPersistent)
  protected
    fEntry: TKerberosKeyEntries;
    fFileName: TFileName;
    fRealm: RawUtf8;
  public
    /// remove all stored entries
    procedure Clear;
    /// parse the raw binary buffer of a KeyTab file content
    function LoadFromBuffer(PBeg, PEnding: PAnsiChar): boolean;
    /// parse the string binary buffer of a KeyTab file content
    function LoadFromBinary(const Binary: RawByteString): boolean;
    /// parse a KeyTab file from its name
    function LoadFromFile(const aFile: TFileName): boolean;
    /// search one entry content specified as a TKerberosKeyEntry record
    // - will compare all fields, including the binary key
    function Exists(const aEntry: TKerberosKeyEntry): boolean;
    /// append one entry specified as a TKerberosKeyEntry record
    // - returns true if was added, or false if it would have been duplicated
    function Add(const aEntry: TKerberosKeyEntry): boolean;
    /// append some entries from another TKerberosKeyTab instance
    // - if Principals is not [], only those principal names will be added
    // - returns the number of entries added to the main list
    function AddFrom(Another: TKerberosKeyTab;
      const Principals: array of RawUtf8): integer;
    /// append some entries from another KeyTab file
    // - if Principals is not [], only those principal names will be added
    // - returns the number of entries added to the main list
    function AddFromFile(const aFile: TFileName;
      const Principals: array of RawUtf8): integer;
    /// remove an entry in the internal KeyTab list
    function Delete(aIndex: PtrUInt): boolean;
    /// returns the first Entry[].Principal in the form HOSTNAME$@REALM
    function MachineAccountPrincipal(FallbackToFirst: boolean = false): RawUtf8;
    /// persist this KeyTab list as a memory buffer
    function SaveToBinary: RawByteString;
    /// persist this KeyTab list as a local file
    procedure SaveToFile(const aFile: TFileName);
    /// direct access to the KeyTab entries
    property Entry: TKerberosKeyEntries
      read fEntry;
    /// the KeyTab file name, as supplied to LoadFromFile()
    property FileName: TFileName
      read fFileName;
    /// the KeyTab realm, as decoded by LoadFromBuffer/LoadFromFile
    property Realm: RawUtf8
      read fRealm;
  end;

/// internal comparison of two KeyTab entries as in a TKerberosKeyTab storage
function CompareEntry(const A, B: TKerberosKeyEntry): boolean;

/// check if a buffer contains a valid Kerberos keytab
// - redirect to TKerberosKeyTab.LoadFromBuffer() from this unit
function BufferIsKeyTab(const aKeytab: RawByteString): boolean;

/// check if a file is readable and is a valid Kerberos keytab
function FileIsKeyTab(const aKeytab: TFileName): boolean;

/// returns the first Principal in the form HOSTNAME$@REALM of a given keytab file
function FileIsKeyTabMachineAccountPrincipal(const aKeytab: TFileName;
  aFallbackToFirst: boolean = false): RawUtf8;

/// check if a file is a valid Kerberos keytab, and return its entries
// - so that you could write e.g. for entry in FileIsKeyTabEntries() do ...
function FileIsKeyTabEntries(const aKeytab: TFileName): TKerberosKeyEntries;

/// extract the Principal Name of a ccache file content
function BufferCcachePrincipal(const ccache: RawByteString;
  realm: PRawUtf8 = nil): RawUtf8;

/// extract the Principal Name of a ccache file from disk
function FileCcachePrincipal(const ccache: TFileName;
  realm: PRawUtf8 = nil): RawUtf8;


{ **************** Basic ASN.1 Support }

type
  /// we defined our own type to hold an ASN object binary
  TAsnObject = RawByteString;
  PAsnObject = ^TAsnObject;

  /// could be used to store several binary objects, e.g. LDAP modifiers
  TAsnObjects = array of TAsnObject;

const
  /// constructed class type bitmask
  ASN1_CL_CTR   = $20;
  /// application-specific class type bitmask
  ASN1_CL_APP   = $40;
  /// context-specific class type bitmask
  ASN1_CL_CTX   = $80;
  /// private class type bitmask
  ASN1_CL_PRI   = $c0;

  // base ASN.1 types
  ASN1_BOOL            = $01;
  ASN1_INT             = $02;
  ASN1_BITSTR          = $03;
  ASN1_OCTSTR          = $04;
  ASN1_NULL            = $05;
  ASN1_OBJID           = $06;
  ASN1_ENUM            = $0a;
  ASN1_UTF8STRING      = $0c;
  ASN1_NUMERICSTRING   = $12;
  ASN1_PRINTSTRING     = $13;
  ASN1_T61STRING       = $14; // TeletexString
  ASN1_IA5STRING       = $16;
  ASN1_UTCTIME         = $17;
  ASN1_GENTIME         = $18;
  ASN1_UNIVERSALSTRING = $1c;
  ASN1_BMPSTRING       = $1e;

  // base ASN1_CL_CTR types
  ASN1_SEQ             = $30;
  ASN1_SETOF           = $31;

  ASN1_TEXT = [
    ASN1_UTF8STRING,
    ASN1_NUMERICSTRING,
    ASN1_PRINTSTRING,
    ASN1_T61STRING,
    ASN1_IA5STRING,
    ASN1_UNIVERSALSTRING,
    ASN1_BMPSTRING];

  ASN1_NUMBERS = [
    ASN1_INT,
    ASN1_ENUM,
    ASN1_BOOL];

  //  context-specific class, tag #n
  ASN1_CTX0  = $80;
  ASN1_CTX1  = $81;
  ASN1_CTX2  = $82;
  ASN1_CTX3  = $83;
  ASN1_CTX4  = $84;
  ASN1_CTX5  = $85;
  ASN1_CTX6  = $86;
  ASN1_CTX7  = $87;
  ASN1_CTX8  = $88;
  ASN1_CTX9  = $89;
  ASN1_CTX10 = $8a;
  ASN1_CTX11 = $8b;
  ASN1_CTX12 = $8c;
  ASN1_CTX13 = $8d;
  ASN1_CTX14 = $8e;
  ASN1_CTX15 = $8f;

  //  context-specific class, constructed, tag #n
  ASN1_CTC0  = $a0;
  ASN1_CTC1  = $a1;
  ASN1_CTC2  = $a2;
  ASN1_CTC3  = $a3;
  ASN1_CTC4  = $a4;
  ASN1_CTC5  = $a5;
  ASN1_CTC6  = $a6;
  ASN1_CTC7  = $a7;
  ASN1_CTC8  = $a8;
  ASN1_CTC9  = $a9;
  ASN1_CTC10 = $aa;
  ASN1_CTC11 = $ab;
  ASN1_CTC12 = $ac;
  ASN1_CTC13 = $ad;
  ASN1_CTC14 = $ae;
  ASN1_CTC15 = $af;

  /// encode a boolean value into ASN.1 binary
  ASN1_BOOLEAN_VALUE: array[boolean] of TAsnObject = (
    RawByteString(#$01#$01#$00),
    RawByteString(#$01#$01#$ff));

  /// encode a boolean value into nothing or true as ASN.1 binary
  // - as used e.g. in X.509 v3 extensions optional fields
  ASN1_BOOLEAN_NONE: array[boolean] of TAsnObject = (
    '',
    RawByteString(#$01#$01#$ff));

  /// encode a 0 value into ASN.1 binary
  ASN1_ZERO_VALUE: TAsnObject = RawByteString(#$00);

  /// encode a null value into ASN.1 binary
  ASN1_NULL_VALUE: TAsnObject = RawByteString(#$05#$00);

/// encode a 64-bit signed integer value into ASN.1 binary
function AsnEncInt(Value: Int64): TAsnObject; overload;

/// encode a raw binary-encoded integer value into ASN.1 binary
function AsnEncInt(Value: pointer; ValueLen: PtrUInt): TAsnObject; overload;

/// create an ASN.1 binary from '1.x.x.x.x' ObjectID text - not as ASN1_OBJID
function AsnEncOid(OidText: PUtf8Char): TAsnObject;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 binary from '1.x.x.x.x' ObjectID text - not as ASN1_OBJID
procedure AsnEncOidVar(OidText: PUtf8Char; var Dest: TAsnObject);

/// create an ASN.1 binary from '1.x.x.x.x' text into a ShortString
procedure AsnEncOidShort(OidText: PUtf8Char; var Dest: ShortString);

/// encode the len of a ASN.1 binary item into a temporary 1..5 bytes buffer
function AsnEncLen(Len: cardinal; var dest: TQWordRec): PtrInt;
  {$ifdef HASINLINE} inline; {$endif}

function AsnEncLenHigh(Len: cardinal; var dest: TQWordRec): PtrInt; // inlined

/// create an ASN.1 binary from the aggregation of several binaries
function Asn(AsnType: integer;
  const Content: array of TAsnObject): TAsnObject; overload;

/// create an ASN.1 binary from some raw data
function AsnTyped(const Data: RawByteString; AsnType: integer): TAsnObject; overload;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 binary from some raw data
procedure AsnTyped(Data: pointer; DataLen, AsnType: integer; var Bin: TAsnObject); overload;

/// create an ASN.1 binary from several raw data - as OCTSTR by default
function AsnArr(const Data: array of RawUtf8;
  AsnType: integer = ASN1_OCTSTR): TAsnObject;

/// create an ASN.1 binary from 64-bit signed integer, calling AsnEncInt()
function Asn(Value: Int64; AsnType: integer = ASN1_INT): TAsnObject; overload;

/// create an ASN.1 binary from an unsigned Big Integer raw buffer
// - the raw buffer is likely to come from mormot.crypt.rsa TBigInt.Save result
// - will trim unneeded leading zeros, and ensure will be stored as unsigned
// even if starts with a $80 byte
// - any temporary string will be zeroed during the process for anti-forensic,
// since a BigInt may be sensitive information (e.g. a RSA secret prime)
function AsnBigInt(const BigInt: RawByteString;
  AsnType: integer = ASN1_INT): TAsnObject;

/// create an ASN.1 SEQuence from some raw data
function AsnSeq(const Data: TAsnObject): TAsnObject; overload;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 OCTetSTRing from some raw data
function AsnOctStr(const Data: TAsnObject): TAsnObject;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 SEQuence from the aggregation of several binaries
function AsnSeq(const Content: array of TAsnObject): TAsnObject; overload;
  {$ifdef FPC} inline; {$endif}

/// create an ASN.1 ObjectID from some raw binary data
function AsnObjId(const Data: TAsnObject): TAsnObject;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 SETOF from some raw binary data
function AsnSetOf(const Data: TAsnObject): TAsnObject;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 BITSTRing from some raw binary data
function AsnBitStr(const Data: TAsnObject): TAsnObject;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 ENUMerate from some raw integer
function AsnEnum(Data: PtrInt): TAsnObject;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 ObjectID from 'x.x.x.x.x' text
function AsnOid(OidText: PUtf8Char): TAsnObject; overload;
  {$ifdef HASINLINE} inline; {$endif}

/// create an ASN.1 ObjectID from 'x.x.x.x.x' text
procedure AsnOid(OidText: PUtf8Char; var Dest: TAsnObject); overload;

/// create an ASN.1 ObjectID and its SEQ from 'x.x.x.x.x' text
procedure AsnOidSeq(OidText: PUtf8Char; var Oid, Seq: TAsnObject);

/// create an ASN.1 PrintableString or UTF8String from some UTF-8 text
// - will prefer ASN1_PRINTSTRING if the charset of the supplied text do suffice
function AsnText(const Text: RawUtf8): TAsnObject;

/// create an ASN.1 binary with 7-bit IA5String encoding (SAN DNS names, email)
function AsnIA5(const Text: RawUtf8): TAsnObject;

/// create an ASN.1 binary with UTF-8 encoding (subject/issuer attributes)
function AsnUtf8(const Text: RawUtf8): TAsnObject;

/// create an ASN.1 binary with UTF-16 BE encoding (Windows BMPString)
function AsnBmp(const Text: RawUtf8): TAsnObject;

/// convert most ASN.1 binary into UTF-8 text (including OID, BMPSTR or INT/ENUM)
// - other values (e.g. constructed SEQ/SETOF) are returned as raw binary which
// may not be valid UTF-8 - caller should check vt for logic consistency
procedure SetAsnText(var Dest: RawUtf8; vt: integer; p: pointer; len: PtrInt);

/// internal function used to wipe any temporary string for anti-forensic
// - warning: all Content[] will be filled with zeroes even if marked as  "const"
function AsnSafeOct(const Content: array of TAsnObject): TAsnObject;

/// encode and append some raw data as ASN.1
procedure AsnAdd(var Data: TAsnObject; const Buffer: TAsnObject; AsnType: integer);

/// decode the len of a ASN.1 binary item from a TAsnObject instance
// - returns high(cardinal) without changing Start on an invalid length header
function AsnDecLen(var Start: integer; const Buffer: TAsnObject): cardinal;
  {$ifdef HASINLINE} inline; {$endif}

/// decode the header of a ASN.1 binary item
function AsnDecHeader(var Pos: integer; const Buffer: TAsnObject;
  out AsnType, AsnSize: integer): boolean;

/// check if a DER memory buffer is a full block, e.g. a full ASN1_SEQ
function AsnDecChunk(const der: RawByteString; exptyp: integer = ASN1_SEQ): boolean;

/// decode an ASN1_INT ASN1_ENUM ASN1_BOOL value
function AsnDecInt(Buffer: PByte; AsnSize: integer): Int64;

/// decode an OID ASN.1 value into human-readable text as RawUtf8 local variable
procedure AsnDecOid(Pos, EndPos: PtrInt; const Buffer: TAsnObject; var Dest: RawUtf8);

/// decode an OID ASN.1 value into human-readable text as RawUtf8 local variable
procedure AsnDecOidBuffer(Bin: PByte; Len: PtrInt; var Dest: RawUtf8);

/// decode an OID ASN.1 value into human-readable text as ShortString
procedure AsnDecOidShort(Bin: PByte; Len: PtrInt; var Dest: ShortString);

/// decode an OID ASN.1 value into human-readable text added to a TSynTempAdder
function AsnDecOidAdd(Bin: PByte; Len: PtrInt; var Dest: TSynTempAdder): boolean;

/// decode an OID ASN.1 value into human-readable text as RawUtf8
function AsnDecOidText(const Buffer: TAsnObject): RawUtf8;
  {$ifdef HASINLINE} inline; {$endif}

/// decode an OCTSTR ASN.1 value into its raw bynary buffer
// - returns plain input value if was not a valid ASN1_OCTSTR
function AsnDecOctStr(const input: RawByteString): RawByteString;

/// parse the next ASN.1 value as text
// - returns the ASN.1 value type, and store the ASN.1 as UTF-8 text into Value^
// - see AsnNextRaw() if you don't want the conversion to text e.g. of OID or INT
// - just after any constructed header (SEQ/SETOF), Pos is kept
function AsnNext(var Pos: integer; const Buffer: TAsnObject;
  Value: PRawByteString = nil; CtrEndPos: PInteger = nil): integer;

/// parse the next ASN1_INT ASN1_ENUM ASN1_BOOL value as 64-bit integer
function AsnNextInteger(var Pos: integer; const Buffer: TAsnObject;
  out ValueType: integer): Int64;

/// parse the next ASN1_INT ASN1_ENUM ASN1_BOOL value as 32-bit integer
// - warning: parameters do NOT match AsnNextInteger() signature
// - returns the ASN.1 value type, and optionally the ASN.1 value blob itself
function AsnNextInt32(var Pos: integer; const Buffer: TAsnObject;
  out Value: integer): integer;
  {$ifdef HASINLINE} inline; {$endif}

/// parse the next ASN.1 value as raw buffer
// - returns the ASN.1 value type, and the ASN.1 raw value blob itself
function AsnNextRaw(var Pos: integer; const Buffer: TAsnObject;
  var Value: RawByteString; IncludeHeader: boolean = false): integer;

type
  /// allocation-free input/output of AsnNextBuffer() decoding functions
  TAsnBuffer = record
    Data: pointer;
    Len: PtrInt;
  end;

/// parse the next ASN.1 value using TAsnBuffer as input/output
// - returns the ASN.1 value type, and pointers to the ASN.1 raw value itself
// - this function is the fastest way to parse some ASN.1 content
function AsnNextBuffer(var Input, Value: TAsnBuffer): integer; overload;

/// like AsnNextBuffer(), but also enforce definite, minimal DER lengths
// - constructed values are consumed in full: use nested TAsnBuffer instances
// - BIT STRING unused bits are still skipped, as in AsnNextBuffer()
function AsnNextDer(var Input, Value: TAsnBuffer): integer;

{ shared X.501 attribute tables for mormot.core.os.security and mormot.crypt.x509 }
type
  /// same ordinal range as mormot.crypt.x509.TXAttr
  TXAttrOs = 0..20;

const
  /// the OID of all known TX509Name attributes, as defined in RFC 5280 A.1
  XA_OID: array[TXAttrOs] of PUtf8Char = (
    '',                           // xaNone
    '0.9.2342.19200300.100.1.25', // xaDC  domainComponent
    '0.9.2342.19200300.100.1.1',  // xaUID userID
    '2.5.4.3',                    // xaCN  commonName
    '2.5.4.5',                    // xaSER serialNumber
    '2.5.4.6',                    // xaC   countryName
    '2.5.4.7',                    // xaL   localityName
    '2.5.4.8',                    // xaST  stateOrProvinceName
    '2.5.4.9',                    // xaSA  streetAddress
    '2.5.4.10',                   // xaO   organizationName
    '2.5.4.11',                   // xaOU  organizationalUnitName
    '2.5.4.12',                   // xaT   title
    '2.5.4.20',                   // xaTN  telephoneNumber
    '2.5.4.41',                   // xaN   name
    '2.5.4.4',                    // xaSN  surname
    '2.5.4.42',                   // xaGN  givenName
    '2.5.4.43',                   // xaI   initials
    '2.5.4.44',                   // xaGQ  generationQualifier
    '2.5.4.46',                   // xaQ   distinguishedNameQualifier
    '2.5.4.65',                   // xaP   pseudonym
    '1.2.840.113549.1.9.1');      // xaE   emailAddress

  /// the standard text of each known X.501 Type Name, e.g. 'DC', 'OU' or 'O'
  // - follow RFC 4514 recommended string representation and common LDAP
  // descriptors as per RFC 4519 - use numerical OID for any other attributes
  XA_TEXT: array[TXAttrOs] of RawUtf8 = (
     '',
     'DC',                  // domainComponent (0.9.2342.19200300.100.1.25)
     'UID',                 // userID (0.9.2342.19200300.100.1.1)
     'CN',                  // commonName (2.5.4.3)
     'serialNumber',        // serialNumber (2.5.4.5)
     'C',                   // countryName (2.5.4.6)
     'L',                   // localityName (2.5.4.7)
     'ST',                  // stateOrProvinceName (2.5.4.8)
     'street',              // streetAddress (2.5.4.9)
     'O',                   // organizationName (2.5.4.10)
     'OU',                  // organizationalUnitName (2.5.4.11)
     'title',               // title (2.5.4.12)
     'telephoneNumber',     // telephoneNumber (2.5.4.20)
     'name',                // name (2.5.4.41)
     'SN',                  // surname (2.5.4.4)
     'GN',                  // givenName (2.5.4.42)
     'initials',            // initials (2.5.4.43)
     'generationQualifier', // generationQualifier (2.5.4.44)
     'dnQualifier',         // distinguishedNameQualifier (2.5.4.46)
     'pseudonym',           // pseudonym (2.5.4.65)
     'emailAddress');       // emailAddress (1.2.840.113549.1.9.1) - from PKCS#9

  ASN1_NAME_ESC = [',', '+', '"', '\', '<', '>', ';'];

var
  /// binary ASN.1 OID of a known X.501 attribute index
  XA_OID_ASN: array[TXAttrOs] of TAsnObject;

/// low-level XA_OID_ASN[] index (0 = unknown), matching TXAttr enumeration
function AsnNameAttributeIndex(Bin: pointer; Len: PtrInt): PtrInt;

/// format a certificate serial number as compact uppercase hexadecimal
// - Reverse is true for the little-endian Windows CRYPT_INTEGER_BLOB
// - leading zero padding is removed, preserving at least one byte
function AsnSerialToHex(Bin: PByte; Len: PtrInt;
  Reverse: boolean = false): RawUtf8;

/// append escaped X.501 Name text according to RFC 4514 / RFC 2253
procedure XNameRfc4514(var tmp: TSynTempAdder; p, pend: PUtf8Char;
  Rfc2253: boolean = false);

/// format a DER X.501 Name in RFC 2253 order, preserving UTF-8
// - no X.509 certificate parsing or cryptographic engine involved
// - unknown attributes/non-text values are preserved as #hex DER
// - returns empty on malformed DER
function XNameAsRfc2253(const Der: TAsnObject): RawUtf8;

/// parse the next ASN.1 value as buffer and len, from TAsnObject input
// - returns the ASN.1 value type, and pointers to the ASN.1 raw value itself
function AsnNextBuffer(var Pos: integer; const Buffer: TAsnObject;
  var Value: TAsnBuffer): integer; overload;
  {$ifdef HASINLINE} inline; {$endif}

/// parse the next ASN.1 value as TAsnObject, from TAsnBuffer input
// - returns the ASN.1 value type, and store the ASN.1 as UTF-8 text into Value^
// - just after any constructed header (SEQ/SETOF), Input is kept
function AsnNextBuffer(var Input: TAsnBuffer; const Value: PAsnObject = nil): integer; overload;
  {$ifdef HASINLINE} inline; {$endif}

/// parse the next ASN1_INT value as raw Big Integer binary
function AsnNextBigInt(var Pos: integer; const Buffer: TAsnObject;
  out Value: RawByteString): boolean;

/// initialize a set of AsnNext() Pos[] with its 1 default position
procedure AsnNextInit(var Pos: TIntegerDynArray; Count: PtrInt);

/// human-readable display of a ASN.1 value binary
// - used e.g. by the ASNDEBUG conditional
function AsnDump(const Value: TAsnObject): RawUtf8;

/// append one TAsnObject to a dynamic array e.g. for LDAP modifiers
function AsnAddItem(var Arr: TAsnObjects; const Value: TAsnObject): PtrInt;


{ ****************** Operating System Certificates Operation }

type
  /// identify the (Windows) system certificate stores for GetSystemStoreAsPem()
  // - as used by GetSystemStoreAsPem() and GetOneSystemStoreAsPem() functions
  // - scsCA contains known Certification Authority certificates, i.e. from
  // entities entrusted to issue certificates that assert that the recipient
  // individual, computer, or organization requesting the certificate fulfills
  // the conditions of an established policy
  // - scsMY holds certificates with associated private keys (Windows only)
  // - scsRoot contains known Root certificates, i.e. self-signed CA certificates
  // which are the root of the whole certificates trust tree
  // - scsSpc contains Software Publisher Certificates (Windows only)
  TSystemCertificateStore = (
    scsCA,
    scsMY,
    scsRoot,
    scsSpc);
  TSystemCertificateStores = set of TSystemCertificateStore;

var
  /// the local PEM file name to be searched by GetSystemStoreAsPem() to
  // override the OS certificates store
  // - a relative file name (i.e. with no included path, e.g. 'cacert.pem') will
  // be searched in the Executable.ProgramFilePath folder
  // - an absolute file name (e.g. 'C:\path\to\file.pem' or '/posix/path') could
  // also be specified
  // - set by default to '' to disable this override (for security purposes)
  GetSystemStoreAsPemLocalFile: TFileName;

/// retrieve the OS certificates store as PEM text
// - first search for [Executable.ProgramFilePath+]GetSystemStoreAsPemLocalFile,
// then for a file pointed by a 'SSL_CA_CERT_FILE' environment variable - unless
// OnlySystemStore is forced to true
// - if no such file exists, or if OnlySystemStore is true, will concatenate the
// supplied CertStores values via individual GetOneSystemStoreAsPem() calls
// - return CA + ROOT certificates by default, ready to validate a certificate
// - Darwin specific API is not supported yet, and is handled as a BSD system
// - an internal cache is refreshed every 4 minutes unless FlushCache is set
function GetSystemStoreAsPem(
  CertStores: TSystemCertificateStores = [scsCA, scsRoot];
  FlushCache: boolean = false; OnlySystemStore: boolean = false): RawUtf8;

/// retrieve all certificates of a given system store as PEM text
// - on Windows, will use the System Crypt API with a clear separation
// - on POSIX, scsRoot loads the main trusted root file of the known system file,
// and scsCA some additional certificate files which may include scsRoot files
// - GetSystemStoreAsPemLocalFile file and 'SSL_CA_CERT_FILE' environment
// variables are ignored: call GetSystemStoreAsPem() instead for the global store
// - an internal cache is refreshed every 4 minutes unless FlushCache is set
function GetOneSystemStoreAsPem(CertStore: TSystemCertificateStore;
  FlushCache: boolean = false): RawUtf8;

var
  /// low-level function used by StuffExeCertificate() in mormot.misc.pecoff.pas
  // - properly implemented by mormot.crypt.openssl.pas, but mormot.misc.pecoff
  // has its own stand-alone version using a pre-generated fixed certificate
  // - warning: the Marker should have no 0 byte within
  CreateDummyCertificate: function(const Stuff, CertName: RawUtf8;
    Marker: cardinal): RawByteString;

var
  /// allow half a day margin when checking a Certificate date validity
  // - this global setting is used as default for all our units
  // - could be set to 0 for strict RFC-style validity, especially for servers
  CERT_DEPRECATION_THRESHOLD: TDateTime = 0.5;

/// check a Certificate date validity using CERT_DEPRECATION_THRESHOLD
function IsCertValidDate(TimeUtc, NotAfter, NotBefore: TDateTime): boolean;

const
  MD5_LO  = ord('m') + ord('d') shl 8 + ord('5') shl 16;
  AES_HI  = ord('A') + ord('E') shl 8 + ord('S') shl 16;
  AES_LO  = ord('a') + ord('e') shl 8 + ord('s') shl 16;
  SHA_HI  = ord('S') + ord('H') shl 8 + ord('A') shl 16;
  SHA_LO  = ord('s') + ord('h') shl 8 + ord('a') shl 16;
  NTLM_LO = ord('n') + ord('t') shl 8 + ord('l') shl 16 + ord('m') shl 24;

/// simple symmetric obfuscation scheme using a 32-bit key and crc32c lookup tables
// - used e.g. by TObjectWithPassword and mormot.db.proxy from mormot.crypt.secure
//  to obfuscate password or content - so it is not a real encryption
// - fast, but not cryptographically secure, since naively xor data bytes with
// crc32ctab[]: consider using mormot.crypt.core proven algorithms instead
procedure SymmetricEncrypt(key: cardinal; var data: RawByteString); overload;

/// simple symmetric obfuscation scheme using a 32-bit key and crc32c lookup tables
procedure SymmetricEncrypt(key: PtrUInt; data: PCardinal; len: PtrInt); overload;

type
  /// header structure definition for IV and plain text / key size storage
  // - as used by TRsa.Seal/Open and RsaOpen() in mormot.crypt.rsa.pas, and
  // EVP_PKEY.RsaSeal/RsaOpen in mormot.lib.openssl11.pas
  // - follows OpenSSL EVP_SealInit/EVP_SealFinal from crypto/evp/p_seal.c
  // algorithm, so that RSA Message encoding would stay compatible everywhere
  TRsaSealHeader = packed record
    iv: THash128;
    plainlen: integer;
    encryptedkeylen: word; // typically 256 bytes for RSA-2048
    // followed by the encrypted key, then the encrypted message
  end;
  PRsaSealHeader = ^TRsaSealHeader;


{ ****************** Windows API Specific Security Types and Functions }

{$ifdef OSWINDOWS}

/// protect some data for the current user, using Windows DPAPI
// - the application can specify a secret salt text, which should reflect the
// current execution context, to ensure nobody could decrypt the data without
// knowing this application-specific AppSecret value
// - will use CryptProtectData DPAPI function call under Windows, as defined
// by https://msdn.microsoft.com/en-us/library/ms995355
// - this function is Windows-only, could be slow, and you don't know which
// algorithm is really used on your system, so using our mormot.crypt.core.pas
// CryptDataForCurrentUser() is probably a safer (and cross-platform) alternative
// - also note that DPAPI has been closely reverse engineered - see e.g.
// https://www.passcape.com/index.php?section=docsys&cmd=details&id=28 -
// and that it seems unreliable under PRISM WinArm emulation so it will return
// SymmetricEncrypt(Data) weak encryption/obfuscation on this platform
function CryptDataForCurrentUserDPAPI(const Data, AppSecret: RawByteString;
  Encrypt: boolean): RawByteString;

{$ifdef CPU64}
{$A8}
{$else}
{$A4}
{$endif CPU64}
type
  HCRYPTPROV = pointer;
  HCRYPTKEY  = pointer;
  HCRYPTHASH = pointer;
  HCERTSTORE = pointer;

  CRYPTOAPI_BLOB = record
    cbData: DWord;
    pbData: PByteArray;
  end;
  CRYPT_INTEGER_BLOB = CRYPTOAPI_BLOB;
  CERT_NAME_BLOB     = CRYPTOAPI_BLOB;
  CRYPT_OBJID_BLOB   = CRYPTOAPI_BLOB;

  CRYPT_BIT_BLOB = record
    cbData: DWord;
    pbData: PByteArray;
    cUnusedBits: DWord;
  end;

  CRYPT_ALGORITHM_IDENTIFIER = record
    pszObjId: PAnsiChar;
    Parameters: CRYPT_OBJID_BLOB;
  end;

  // native Crypt32 structures for PKCS#8 and ASN.1 sequence decoding
  TWinPkcs8PrivateKeyInfo = record
    Version: cardinal;
    Algorithm: CRYPT_ALGORITHM_IDENTIFIER;
    PrivateKey: CRYPTOAPI_BLOB;
    Attributes: pointer;
  end;
  TWinEncryptedPrivateKeyInfo = record
    Algorithm: CRYPT_ALGORITHM_IDENTIFIER;
    EncryptedKey: CRYPTOAPI_BLOB;
  end;
  PWinEncryptedPrivateKeyInfo = ^TWinEncryptedPrivateKeyInfo;
  PWinAlgorithmIdentifier = ^CRYPT_ALGORITHM_IDENTIFIER;
  PWinDataBlob = ^CRYPTOAPI_BLOB;
  TWinSequenceItems = array[0..3] of CRYPTOAPI_BLOB;
  PWinSequenceItems = ^TWinSequenceItems;
  TWinSequence = record
    Count: cardinal;
    Items: PWinSequenceItems;
  end;
  PWinSequence = ^TWinSequence;

  CERT_PUBLIC_KEY_INFO = record
    Algorithm: CRYPT_ALGORITHM_IDENTIFIER;
    PublicKey: CRYPT_BIT_BLOB;
  end;

  CERT_EXTENSION = record
    pszObjId: PAnsiChar;
    fCritical: BOOL;
    Blob: CRYPT_OBJID_BLOB;
  end;
  PCERT_EXTENSION = ^CERT_EXTENSION;

  CERT_INFO = record
    dwVersion: DWord;
    SerialNumber: CRYPT_INTEGER_BLOB;
    SignatureAlgorithm: CRYPT_ALGORITHM_IDENTIFIER;
    Issuer: CERT_NAME_BLOB;
    NotBefore: TFileTime;
    NotAfter: TFileTime;
    Subject: CERT_NAME_BLOB;
    SubjectPublicKeyInfo: CERT_PUBLIC_KEY_INFO;
    IssuerUniqueId: CRYPT_BIT_BLOB;
    SubjectUniqueId: CRYPT_BIT_BLOB;
    cExtension: DWord;
    rgExtension: PCERT_EXTENSION;
  end;
  PCERT_INFO = ^CERT_INFO;

  CERT_EXTENSIONS = record
    cExtension: DWORD;
    rgExtension: PCERT_EXTENSION;
  end;
  PCERT_EXTENSIONS = ^CERT_EXTENSIONS;

  CERT_CONTEXT = record
    dwCertEncodingType: DWord;
    pbCertEncoded: PByte;
    cbCertEncoded: DWord;
    pCertInfo: PCERT_INFO;
    hCertStore: HCERTSTORE;
  end;
  PCCERT_CONTEXT = ^CERT_CONTEXT;
  PPCCERT_CONTEXT = ^PCCERT_CONTEXT;

  CRYPT_KEY_PROV_PARAM = record
    dwParam: DWord;
    pbData: PByte;
    cbData: DWord;
    dwFlags: DWord;
  end;
  PCRYPT_KEY_PROV_PARAM = ^CRYPT_KEY_PROV_PARAM;

  CRYPT_KEY_PROV_INFO = record
    pwszContainerName: PWideChar;
    pwszProvName: PWideChar;
    dwProvType: DWord;
    dwFlags: DWord;
    cProvParam: DWord;
    rgProvParam: PCRYPT_KEY_PROV_PARAM;
    dwKeySpec: DWord;
  end;
  PCRYPT_KEY_PROV_INFO = ^CRYPT_KEY_PROV_INFO;

  CRYPT_OID_INFO = record
    cbSize: DWord;
    pszOID: PAnsiChar;
    pwszName: PWideChar;
    dwGroupId: DWord;
    Union: record
      case integer of
        0: (dwValue:  DWord);
        1: (Algid:    DWord);
        2: (dwLength: DWord);
    end;
    ExtraInfo: CRYPTOAPI_BLOB;
  end;
  PCRYPT_OID_INFO = ^CRYPT_OID_INFO;

  PCCRL_CONTEXT = pointer;
  PPCCRL_CONTEXT = ^PCCRL_CONTEXT;
  PCRYPT_ATTRIBUTE = pointer;

  CRYPT_SIGN_MESSAGE_PARA = record
    cbSize: DWord;
    dwMsgEncodingType: DWord;
    pSigningCert: PCCERT_CONTEXT;
    HashAlgorithm: CRYPT_ALGORITHM_IDENTIFIER;
    pvHashAuxInfo: pointer;
    cMsgCert: DWord;
    rgpMsgCert: PPCCERT_CONTEXT;
    cMsgCrl: DWord;
    rgpMsgCrl: PPCCRL_CONTEXT;
    cAuthAttr: DWord;
    rgAuthAttr: PCRYPT_ATTRIBUTE;
    cUnauthAttr: DWord;
    rgUnauthAttr: PCRYPT_ATTRIBUTE;
    dwFlags: DWord;
    dwInnerContentType: DWord;
    HashEncryptionAlgorithm: CRYPT_ALGORITHM_IDENTIFIER;
    pvHashEncryptionAuxInfo: pointer;
  end;

  PFN_CRYPT_GET_SIGNER_CERTIFICATE = function(pvGetArg: pointer;
    dwCertEncodingType: DWord; pSignerId: PCERT_INFO;
    hMsgCertStore: HCERTSTORE): PCCERT_CONTEXT; stdcall;
  CRYPT_VERIFY_MESSAGE_PARA = record
    cbSize: DWord;
    dwMsgAndCertEncodingType: DWord;
    hCryptProv: HCRYPTPROV;
    pfnGetSignerCertificate: PFN_CRYPT_GET_SIGNER_CERTIFICATE;
    pvGetArg: pointer;
  end;

  PUNICODE_STRING = ^UNICODE_STRING;
  UNICODE_STRING = packed record
    Length: word;
    MaximumLength: word;
    {$ifdef CPU64}
    _align: array[0..3] of byte;
    {$endif CPU64}
    Buffer: PWideChar;
  end;
{$A+}

  /// direct access to the Windows CryptoApi - use the global CryptoAPI variable
  // - consider the more recent NCrypt (CNG) API as defined in mormot.lib.sspi
  {$ifdef USERECORDWITHMETHODS}
  TWinCryptoApi = record
  {$else}
  TWinCryptoApi = object
  {$endif USERECORDWITHMETHODS}
  private
    /// if the presence of this API has been tested
    Tested: boolean;
    /// if this API has been loaded
    Handle: THandle;
    /// used when inlining Available method
    procedure Resolve;
  public
    /// acquire a handle to a particular key container within a
    // particular cryptographic service provider (CSP)
    AcquireContextA: function(var phProv: HCRYPTPROV; pszContainer: PAnsiChar;
      pszProvider: PAnsiChar; dwProvType: DWord; dwFlags: DWord): BOOL; stdcall;
    /// releases the handle of a cryptographic service provider (CSP) and a
    // key container
    ReleaseContext: function(hProv: HCRYPTPROV; dwFlags: PtrUInt): BOOL; stdcall;
    /// transfers a cryptographic key from a key BLOB into a cryptographic
    // service provider (CSP)
    ImportKey: function(hProv: HCRYPTPROV; pbData: pointer; dwDataLen: DWord;
      hPubKey: HCRYPTKEY; dwFlags: DWord; var phKey: HCRYPTKEY): BOOL; stdcall;
    /// customizes various aspects of a session key's operations
    SetKeyParam: function(hKey: HCRYPTKEY; dwParam: DWord; pbData: pointer;
      dwFlags: DWord): BOOL; stdcall;
    /// releases the handle referenced by the hKey parameter
    DestroyKey: function(hKey: HCRYPTKEY): BOOL; stdcall;
    /// encrypt the data designated by the key held by the CSP module
    // referenced by the hKey parameter
    Encrypt: function(hKey: HCRYPTKEY; hHash: HCRYPTHASH; Final: BOOL;
      dwFlags: DWord; pbData: pointer; var pdwDataLen: DWord; dwBufLen: DWord): BOOL; stdcall;
    /// decrypts data previously encrypted by using the CryptEncrypt function
    Decrypt: function(hKey: HCRYPTKEY; hHash: HCRYPTHASH; Final: BOOL;
      dwFlags: DWord; pbData: pointer; var pdwDataLen: DWord): BOOL; stdcall;
    /// converts a security descriptor to a string format
    ConvertSecurityDescriptorToStringSecurityDescriptorA: function(
      SecurityDescriptor: PSECURITY_DESCRIPTOR; RequestedStringSDRevision: DWord;
      SecurityInformation: DWord; var StringSecurityDescriptor: PAnsiChar;
      StringSecurityDescriptorLen: LPDWORD): BOOL; stdcall;

    /// try to load the CryptoApi on this system
    function Available: boolean;
      {$ifdef HASINLINE}inline;{$endif}
    /// wrapper around ConvertSecurityDescriptorToStringSecurityDescriptorA()
    // - see also SecurityDescriptorToText() function in mormot.core.os.security
    function SecurityDescriptorToText(sd: pointer; out text: RawUtf8): boolean;
  end;

const
  PROV_RSA_FULL                   = 1;
  PROV_RSA_AES                    = 24;
  CRYPT_NEWKEYSET                 = 8;
  CRYPT_VERIFYCONTEXT             = DWord($F0000000);
  CRYPT_STRING_BASE64HEADER       = 0; // = PEM textual format
  CRYPT_STRING_BASE64             = 1;
  CRYPT_STRING_STRICT             = $20000000;
  CERT_FIND_ANY                   = 0;
  CERT_STORE_PROV_MEMORY          = 2;
  CERT_STORE_PROV_SYSTEM_W        = 10;
  CERT_STORE_ADD_USE_EXISTING     = 2;
  CERT_CLOSE_STORE_DEFAULT        = 0;
  CERT_STORE_OPEN_EXISTING_FLAG   = $00004000;
  CERT_STORE_READONLY_FLAG        = $00008000;
  CERT_SYSTEM_STORE_CURRENT_USER  = $00010000;
  CERT_SYSTEM_STORE_LOCAL_MACHINE = $00020000;
  CRYPTPROTECT_UI_FORBIDDEN       = 1;
  PLAINTEXTKEYBLOB                = 8;
  CUR_BLOB_VERSION                = 2;
  KP_IV                           = 1;
  KP_MODE                         = 4;
  CALG_AES_128                    = $660E;
  CALG_AES_192                    = $660F;
  CALG_AES_256                    = $6610;
  CRYPT_MODE_CBC                  = 1;
  CRYPT_MODE_ECB                  = 2;
  CRYPT_MODE_OFB                  = 3;
  CRYPT_MODE_CFB                  = 4;
  CRYPT_MODE_CTS                  = 5;
  HCRYPTPROV_NOTTESTED            = HCRYPTPROV(-1);
  NTE_BAD_KEYSET                  = HRESULT($80090016);

var
  /// direct access to the Windows CryptoApi - with late binding
  CryptoApi: TWinCryptoApi;

type
  /// abstract handle of the Windows CNG primitives API
  BCRYPT_HANDLE     = pointer;
  /// handle of a Windows CNG algorithm provider
  BCRYPT_ALG_HANDLE = type BCRYPT_HANDLE;
  /// handle of a Windows CNG key
  BCRYPT_KEY_HANDLE = type BCRYPT_HANDLE;

  /// direct access to the Windows CNG primitives API of bcrypt.dll (Vista+)
  // - use the global WinBCrypt variable for asymmetric and symmetric operations
  // - see TWinNCryptApi for the keys of a Key Storage Provider, and
  // FillSystemRandom() in mormot.core.os which resolves BCryptGenRandom itself
  // - all functions return STATUS_SUCCESS (0), or a NTSTATUS error code
  {$ifdef USERECORDWITHMETHODS}
  TWinBCryptApi = record
  {$else}
  TWinBCryptApi = object
  {$endif USERECORDWITHMETHODS}
  private
    /// if the presence of this API has been tested
    Tested: boolean;
    /// if this API has been loaded
    Handle: THandle;
    /// used when inlining Available method
    procedure Resolve;
  public
    /// load a CNG algorithm provider
    // - the returned handle should be released by CloseAlgorithmProvider()
    OpenAlgorithmProvider: function(var phAlgorithm: BCRYPT_ALG_HANDLE;
      pszAlgId, pszImplementation: PWideChar; dwFlags: DWord): integer; stdcall;
    /// release a CNG algorithm provider
    CloseAlgorithmProvider: function(hAlgorithm: BCRYPT_ALG_HANDLE;
      dwFlags: DWord): integer; stdcall;
    /// create an empty key pair
    // - call SetProperty() as needed, then FinalizeKeyPair() before using the key
    GenerateKeyPair: function(hAlgorithm: BCRYPT_ALG_HANDLE;
      var phKey: BCRYPT_KEY_HANDLE; dwLength, dwFlags: DWord): integer; stdcall;
    /// set a property on a CNG algorithm provider or key
    SetProperty: function(hObject: BCRYPT_HANDLE; pszProperty: PWideChar;
      pbInput: pointer; cbInput, dwFlags: DWord): integer; stdcall;
    /// compute the key pair created by GenerateKeyPair()
    FinalizeKeyPair: function(hKey: BCRYPT_KEY_HANDLE;
      dwFlags: DWord): integer; stdcall;
    /// import a public key or a key pair from a key blob
    // - the returned key should be released by DestroyKey()
    ImportKeyPair: function(hAlgorithm: BCRYPT_ALG_HANDLE;
      hImportKey: BCRYPT_KEY_HANDLE; pszBlobType: PWideChar;
      var phKey: BCRYPT_KEY_HANDLE; pbInput: pointer;
      cbInput, dwFlags: DWord): integer; stdcall;
    /// export a key into a key blob
    // - pbOutput = nil returns the expected size in pcbResult
    ExportKey: function(hKey, hExportKey: BCRYPT_KEY_HANDLE;
      pszBlobType: PWideChar; pbOutput: pointer; cbOutput: DWord;
      var pcbResult: DWord; dwFlags: DWord): integer; stdcall;
    /// release a CNG key
    DestroyKey: function(hKey: BCRYPT_KEY_HANDLE): integer; stdcall;
    /// create a signature of a hash - or of the message itself for ML-DSA
    SignHash: function(hKey: BCRYPT_KEY_HANDLE; pPaddingInfo, pbInput: pointer;
      cbInput: DWord; pbOutput: pointer; cbOutput: DWord;
      var pcbResult: DWord; dwFlags: DWord): integer; stdcall;
    /// verify a signature of a hash - or of the message itself for ML-DSA
    VerifySignature: function(hKey: BCRYPT_KEY_HANDLE;
      pPaddingInfo, pbHash: pointer; cbHash: DWord; pbSignature: pointer;
      cbSignature, dwFlags: DWord): integer; stdcall;
    /// retrieve a property from an algorithm provider or key
    GetProperty: function(hObject: BCRYPT_HANDLE; pszProperty: PWideChar;
      pbOutput: pointer; cbOutput: DWord; var pcbResult: DWord;
      dwFlags: DWord): integer; stdcall;
    /// create a symmetric key from supplied secret bytes
    GenerateSymmetricKey: function(hAlgorithm: BCRYPT_ALG_HANDLE;
      var phKey: BCRYPT_KEY_HANDLE; pbKeyObject: pointer; cbKeyObject: DWord;
      pbSecret: pointer; cbSecret, dwFlags: DWord): integer; stdcall;
    /// decrypt using a symmetric key; pbIV may be modified in-place
    Decrypt: function(hKey: BCRYPT_KEY_HANDLE; pbInput: pointer;
      cbInput: DWord; pPaddingInfo, pbIV: pointer; cbIV: DWord;
      pbOutput: pointer; cbOutput: DWord; var pcbResult: DWord;
      dwFlags: DWord): integer; stdcall;
    /// derive a password-based key (Windows 7+)
    DeriveKeyPBKDF2: function(hPrf: BCRYPT_ALG_HANDLE; pbPassword: pointer;
      cbPassword: DWord; pbSalt: pointer; cbSalt: DWord; cIterations: Int64;
      pbDerivedKey: pointer; cbDerivedKey, dwFlags: DWord): integer; stdcall;
    /// generate a shared secret and its encapsulation for a public key
    // - is nil before Windows 11 24H2
    Encapsulate: function(hKey: BCRYPT_KEY_HANDLE; pbSecretKey: pointer;
      cbSecretKey: DWord; var pcbSecretKey: DWord; pbCipherText: pointer;
      cbCipherText: DWord; var pcbCipherText: DWord;
      dwFlags: DWord): integer; stdcall;
    /// retrieve a shared secret from its encapsulation with a private key
    // - is nil before Windows 11 24H2
    Decapsulate: function(hKey: BCRYPT_KEY_HANDLE; pbCipherText: pointer;
      cbCipherText: DWord; pbSecretKey: pointer; cbSecretKey: DWord;
      var pcbSecretKey: DWord; dwFlags: DWord): integer; stdcall;

    /// try to load the CNG primitives API on this system
    function Available: boolean;
      {$ifdef HASINLINE}inline;{$endif}
  end;

var
  /// direct access to the Windows CNG primitives API - with late binding
  WinBCrypt: TWinBCryptApi;

type
  // define various CNG handles as abstract pointers
  NCRYPT_HANDLE             = pointer;
  NCRYPT_PROV_HANDLE        = type NCRYPT_HANDLE;
  NCRYPT_KEY_HANDLE         = type NCRYPT_HANDLE;
  NCRYPT_DESCRIPTOR_HANDLE  = type NCRYPT_HANDLE;
  PNCRYPT_DESCRIPTOR_HANDLE = ^NCRYPT_DESCRIPTOR_HANDLE;

  /// native NCryptBuffer / NCryptBufferDesc ABI
  TWinNCryptBuffer = record
    cbBuffer, BufferType: cardinal;
    pvBuffer: pointer;
  end;
  TWinNCryptBufferDesc = record
    ulVersion, cBuffers: cardinal;
    pBuffers: ^TWinNCryptBuffer;
  end;
  PWinNCryptBufferDesc = ^TWinNCryptBufferDesc;

const
  MS_KEY_STORAGE_PROVIDER = 'Microsoft Software Key Storage Provider';
  NCRYPT_SILENT_FLAG = $00000040;
  NCRYPT_MACHINE_KEY_FLAG = $00000020;
  NCRYPTBUFFER_PKCS_KEY_NAME = 45;
  BCRYPT_ALG_HANDLE_HMAC_FLAG = 8;
  BCRYPT_BLOCK_PADDING = 1;
  X509_ASN_ENCODING = $00000001;
  PKCS_7_ASN_ENCODING = $00010000;
  CERT_KEY_PROV_INFO_PROP_ID = 2;
  CERT_NCRYPT_KEY_SPEC = $ffffffff;
  CRYPT_ACQUIRE_COMPARE_KEY_FLAG = $00000004;
  CRYPT_ACQUIRE_SILENT_FLAG = $00000040;
  CRYPT_ACQUIRE_ONLY_NCRYPT_KEY_FLAG = $00040000;
  CRYPT_VERIFY_CERT_SIGN_SUBJECT_CERT = 2;
  CRYPT_VERIFY_CERT_SIGN_ISSUER_CERT = 2;
  PKCS_PRIVATE_KEY_INFO = 44;
  PKCS_ENCRYPTED_PRIVATE_KEY_INFO = 45;
  X509_SEQUENCE_OF_ANY = 34;
  X509_ALGORITHM_IDENTIFIER = 74;
  X509_OCTET_STRING = 25;
  X509_INTEGER = 27;

type
  /// dynamically loaded raw ncrypt.dll key storage API (Vista+)
  // - higher-level CNG helpers in mormot.lib.sspi.TNCrypt inherit this class
  TWinNCryptApi = class(TSynLibrary)
  public
    /// open a CNG Key Storage Provider
    // - pszProviderName may be e.g. MS_KEY_STORAGE_PROVIDER
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    // - the returned provider handle should be released by FreeObject()
    OpenStorageProvider: function(var phProvider: NCRYPT_PROV_HANDLE;
      pszProviderName: PWideChar; dwFlags: cardinal): integer; stdcall;
    /// open an existing CNG key from a Key Storage Provider
    // - the returned key should be released by FreeObject()
    OpenKey: function(hProvider: NCRYPT_PROV_HANDLE;
      var phKey: NCRYPT_KEY_HANDLE; pszKeyName: PWideChar;
      dwLegacyKeySpec, dwFlags: cardinal): integer; stdcall;
    /// create a new persisted or ephemeral CNG key
    // - pszAlgId may be e.g. NCRYPT_RSA_ALGORITHM or NCRYPT_ECDSA_P256_ALGORITHM
    // - pszKeyName=nil creates an ephemeral key, otherwise a persisted key
    // - dwLegacyKeySpec is usually 0, or AT_KEYEXCHANGE/AT_SIGNATURE if needed
    // - call SetProperty() as needed, then FinalizeKey() before using the key
    // - the returned key handle should be released by FreeObject() or DeleteKey()
    CreatePersistedKey: function(hProvider: NCRYPT_PROV_HANDLE;
      var phKey: NCRYPT_KEY_HANDLE; pszAlgId, pszKeyName: PWideChar;
      dwLegacyKeySpec, dwFlags: cardinal): integer; stdcall;
    /// retrieve a property from a CNG provider or key object
    GetProperty: function(hObject: NCRYPT_HANDLE; pszProperty: PWideChar;
      pbOutput: pointer; cbOutput: cardinal; var pcbResult: cardinal;
      dwFlags: cardinal): integer; stdcall;
    /// set a property on a CNG provider or key object
    // - pszProperty identifies the property, e.g. NCRYPT_LENGTH_PROPERTY
    // - pbInput/cbInput contain the property value
    // - some key properties should be set before FinalizeKey()
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    SetProperty: function(hObject: NCRYPT_HANDLE; pszProperty: PWideChar;
      pbInput: pointer; cbInput, dwFlags: cardinal): integer; stdcall;
    /// finalize a newly created or imported CNG key
    // - applies the configured key properties and makes the key usable
    // - should be called once after CreatePersistedKey() and SetProperty()
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    FinalizeKey: function(hKey: NCRYPT_KEY_HANDLE;
      dwFlags: cardinal): integer; stdcall;
    /// delete a persisted CNG key and release its handle
    // - removes the key from its Key Storage Provider
    // - the supplied handle should not be used after a successful call
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    DeleteKey: function(hKey: NCRYPT_KEY_HANDLE;
      dwFlags: cardinal): integer; stdcall;
    /// release a CNG provider or key handle
    // - accepts handles returned by OpenStorageProvider(), CreatePersistedKey()
    // and other NCrypt* functions
    // - does not delete a persisted key from its provider
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    FreeObject: function(hObject: NCRYPT_HANDLE): integer; stdcall;
    /// sign a hash (RSA/ECDSA), or a message (pure ML-DSA)
    SignHash: function(hKey: NCRYPT_KEY_HANDLE; pPaddingInfo: pointer;
      pbHashValue: PByte; cbHashValue: cardinal; pbSignature: PByte;
      cbSignature: cardinal; var pcbResult: cardinal;
      dwFlags: cardinal): integer; stdcall;
    /// decrypt one asymmetric encrypted block
    Decrypt: function(hKey: NCRYPT_KEY_HANDLE; pbInput: PByte;
      cbInput: cardinal; pPaddingInfo: pointer; pbOutput: PByte;
      cbOutput: cardinal; var pcbResult: cardinal;
      dwFlags: cardinal): integer; stdcall;
    /// protect an in-memory secret using a CNG protection descriptor
    // - hDescriptor defines how the secret is protected
    // - pbData/cbData contain the clear-text input buffer
    // - returns an allocated protected blob in ppbProtectedBlob/pcbProtectedBlob
    // - release the returned buffer with LocalFree()
    // - returns ERROR_SUCCESS on success, or a NTE_* / Win32 error code
    ProtectSecret: function(hDescriptor: NCRYPT_DESCRIPTOR_HANDLE; dwFlags: cardinal;
      pbData: pointer; cbData: cardinal; pMemPara: pointer; hWnd: HWND;
      var ppbProtectedBlob: pointer; var pcbProtectedBlob: cardinal): integer; stdcall;
    /// unprotect a blob previously generated by ProtectSecret()
    // - returns the associated protection descriptor in phDescriptor
    // - pbProtectedBlob/cbProtectedBlob contain the encrypted input blob
    // - returns an allocated clear-text buffer in ppbData/pcbData
    // - release the returned buffer with LocalFree()
    // - close phDescriptor with CloseProtectionDescriptor() when done
    // - returns ERROR_SUCCESS on success, or a NTE_* / Win32 error code
    UnprotectSecret: function(phDescriptor: PNCRYPT_DESCRIPTOR_HANDLE; dwFlags: cardinal;
      pbProtectedBlob: pointer; cbProtectedBlob: cardinal; pMemPara: pointer;
      hWnd: HWND; var ppbData: pointer; var pcbData: cardinal): integer; stdcall;
    /// release a CNG protection descriptor handle
    // - accepts handles returned by protection descriptor APIs or UnprotectSecret()
    // - the supplied handle should not be used after a successful call
    // - returns ERROR_SUCCESS on success, or a NTE_* / Win32 error code
    CloseProtectionDescriptor: function(
      hDescriptor: NCRYPT_DESCRIPTOR_HANDLE): integer; stdcall;
    /// import a key, optionally into a named CNG key container
    ImportKey: function(hProvider: NCRYPT_PROV_HANDLE; hImportKey: NCRYPT_KEY_HANDLE;
      BlobType: PWideChar; Parameters: PWinNCryptBufferDesc;
      var hKey: NCRYPT_KEY_HANDLE; Data: pointer; DataLen, Flags: cardinal): integer; stdcall;
    /// retrieve a shared secret from its encapsulation using a KSP private key
    // - optional Windows 11 PQC API, first documented for Insider Preview
    // - dwFlags is reserved and must be 0
    Decapsulate: function(hKey: NCRYPT_KEY_HANDLE; pbCipherText: pointer;
      cbCipherText: cardinal; pbSecretKey: pointer; cbSecretKey: cardinal;
      var pcbSecretKey: cardinal; dwFlags: cardinal): integer; stdcall;
    /// resolve the ncrypt.dll API; false on old Windows or incomplete Wine CNG
    function Load(RaiseExceptionOnFailure: ExceptionClass = nil): boolean;
  end;

const
  crypt32 = 'crypt32.dll';

function CertOpenSystemStoreW(hProv: HCRYPTPROV;
  szSubsystemProtocol: PWideChar): HCERTSTORE ;
    stdcall; external crypt32;

function CertOpenStore(lpszStoreProvider: PAnsiChar; dwEncodingType: cardinal;
  hCryptProv: HCRYPTPROV; dwFlags: cardinal; pvPara: pointer): HCERTSTORE;
  stdcall; external crypt32;

function CertEnumCertificatesInStore(hCertStore: HCERTSTORE;
  pPrevCertContext: PCCERT_CONTEXT): PCCERT_CONTEXT;
    stdcall; external crypt32;

function CertFreeCertificateContext(pCertContext: PCCERT_CONTEXT): BOOL;
  stdcall; external crypt32;

function CertDuplicateCertificateContext(pCertContext: PCCERT_CONTEXT): PCCERT_CONTEXT;
  stdcall; external crypt32;

function CryptBinaryToStringA(pBinary: PByte; cbBinary, dwFlags: DWord;
  pszString: PAnsiChar; var pchString: DWord): BOOL;
    stdcall; external crypt32;

function CryptStringToBinaryA(pszString: PAnsiChar; cchString, dwFlags: cardinal;
  pbBinary: PByte; var pcbBinary: cardinal; pdwSkip, pdwFlags: PCardinal): BOOL;
    stdcall; external crypt32;

function CertCloseStore(hCertStore: HCERTSTORE; dwFlags: DWord): BOOL;
    stdcall; external crypt32;

// WinCrypt API for importing native identities; declarations of the existing
// CertAddEncodedCertificateToStore/CryptAcquireCertificatePrivateKey exports
// in mormot.lib.sspi remain for source compatibility

function CertAddEncodedCertificateToStore(hCertStore: HCERTSTORE;
  dwCertEncodingType: cardinal; pbCertEncoded: PByte; cbCertEncoded,
  dwAddDisposition: cardinal; ppCertContext: PPCCERT_CONTEXT): BOOL;
    stdcall; external crypt32;

function CertSetCertificateContextProperty(pCertContext: PCCERT_CONTEXT;
  dwPropId, dwFlags: cardinal; pvData: pointer): BOOL;
    stdcall; external crypt32;

function CryptAcquireCertificatePrivateKey(pCert: PCCERT_CONTEXT; dwFlags: cardinal;
  pvReserved: pointer; var phCryptProv: HCRYPTPROV; var pdwKeySpec: cardinal;
  var pfCallerFreeProv: BOOL): BOOL;
    stdcall; external crypt32;

function CryptDecodeObjectEx(Encoding: cardinal; StructType: PAnsiChar;
  Encoded: pointer; EncodedLen, Flags: cardinal; DecodePara, StructInfo: pointer;
  var StructLen: cardinal): BOOL;
    stdcall; external crypt32;

function CryptEncodeObjectEx(Encoding: cardinal; StructType: PAnsiChar;
  StructInfo: pointer; Flags: cardinal; EncodePara, Encoded: pointer;
  var EncodedLen: cardinal): BOOL;
    stdcall; external crypt32;

function CertCompareCertificateName(Encoding: cardinal;
  Name1, Name2: pointer): BOOL;
    stdcall; external crypt32;

function CryptVerifyCertificateSignatureEx(Provider: HCRYPTPROV;
  Encoding, SubjectType: cardinal; Subject: pointer; IssuerType: cardinal;
  Issuer: pointer; Flags: cardinal; Extra: pointer): BOOL;
    stdcall; external crypt32;

type
  /// identify the location of a Windows system certificate store
  TWinCertStoreLocation = (
    wcslCurrentUser,
    wcslLocalMachine);
  /// select one or several Windows certificate store locations
  TWinCertStoreLocations = set of TWinCertStoreLocation;

  /// enumerate certificates from one Windows system certificate store
  // - owns the HCERTSTORE and current enumeration PCCERT_CONTEXT
  // - Context is valid until the next call to Next() or until destruction
  // - call Duplicate() if the current context should survive this instance
  TWinCertStore = class
  private
    fHandle: HCERTSTORE;
    fContext: PCCERT_CONTEXT;
    fCertStore: TSystemCertificateStore;
    fLocation: TWinCertStoreLocation;
  public
    /// open a Windows certificate store for read-only enumeration
    constructor Create(CertStore: TSystemCertificateStore;
      Location: TWinCertStoreLocation = wcslCurrentUser); reintroduce;
    /// release the current certificate context and store handle
    destructor Destroy; override;
    /// move to the next certificate
    // - automatically releases the previous Context
    // - returns false when no more certificate is available
    function Next: boolean;
    /// duplicate the current certificate context
    // - caller should eventually call CertFreeCertificateContext()
    function Duplicate: PCCERT_CONTEXT;
    /// export the current certificate context as PEM text
    function ToPem: RawUtf8;
    /// underlying certificate store handle
    property Handle: HCERTSTORE
      read fHandle;
    /// current enumerated certificate
    property Context: PCCERT_CONTEXT
      read fContext;
    /// logical certificate store, e.g. scsMY or scsRoot
    property CertStore: TSystemCertificateStore
      read fCertStore;
    /// Windows store location
    property Location: TWinCertStoreLocation
      read fLocation;
  end;

/// convert binary data using the Windows CryptBinaryToStringA() API
// - default Flags are CRYPT_STRING_BASE64HEADER for PEM output
// - leaves Text unchanged on conversion failure
procedure WinCryptBinaryAppendAsText(Data: pointer; DataLen: cardinal;
  var Text: RawUtf8; Flags: cardinal = CRYPT_STRING_BASE64HEADER);

/// convert text data into binary using the Windows CryptStringToBinaryA() API
// - default Flags are CRYPT_STRING_BASE64HEADER for PEM input
// - returns returns empty Der on invalid input
function WinCryptTextToBinary(const Pem: RawUtf8;
  Flags: cardinal = CRYPT_STRING_BASE64HEADER): RawByteString;

/// decode one PEM block at Pos using CryptStringToBinaryA()
// - start with Pos=1, advances to the end of the block, false at end of input
// - raises EOSSecurity on malformed PEM; caller should wipe private key DER
function WinCryptPemNext(const Pem: RawByteString; var Pos: PtrInt;
  out LabelText: RawUtf8; out Der: RawByteString): boolean;

/// decrypt a PBES2/PBKDF2/AES-CBC encrypted PKCS#8 blob via BCrypt
// - requires Windows 7+; raises EOSSecurity on invalid data or password
// - caller should wipe the returned clear private key
function WinCryptDecryptPkcs8(const Der: RawByteString;
  const Password: SpiUtf8): RawByteString;

/// normalize a PEM private key to unencrypted PKCS#8 using Windows APIs
// - Cert supplies algorithm parameters for legacy PKCS#1/SEC1 input
// - caller should wipe the returned clear private key
function WinCryptPemPrivateKey(const Pem: RawByteString; const Password: SpiUtf8;
  Cert: PCCERT_CONTEXT): RawByteString;

type
  /// owns a Windows TLS identity imported from a PEM leaf/chain and private key
  // - requires Windows 7+ with Microsoft Software KSP
  // - owns a unique persisted current-user CNG key and a private memory store
  // - keeps the supplied chain in the private store, never in system stores
  // - Schannel callers should set SCH_CRED_MEMORY_STORE_CERT
  // - free only after all CredHandles/CtxtHandles using Certificate are released
  // - Certificate and Store are borrowed; callers must not close them
  TWinCertIdentity = class
  protected
    fCertificate: PCCERT_CONTEXT;
    fStore: HCERTSTORE;
    fApi: TWinNCryptApi;
    fProvider: NCRYPT_PROV_HANDLE;
    fKey: NCRYPT_KEY_HANDLE;
  public
    constructor CreatePem(const CertificateChain, PrivateKey: RawByteString;
      const Password: SpiUtf8 = '');
    destructor Destroy; override;
    property Certificate: PCCERT_CONTEXT
      read fCertificate;
    property Store: HCERTSTORE
      read fStore;
  end;

type
  /// TSynWindowsPrivileges enumeration synchronized with WinAPI
  // - see https://docs.microsoft.com/en-us/windows/desktop/secauthz/privilege-constants
  TWinSystemPrivilege = (
    wspCreateToken,
    wspAssignPrimaryToken,
    wspLockMemory,
    wspIncreaseQuota,
    wspUnsolicitedInput,
    wspMachineAccount,
    wspTCB,
    wspSecurity,
    wspTakeOwnership,
    wspLoadDriver,
    wspSystemProfile,
    wspSystemTime,
    wspProfSingleProcess,
    wspIncBasePriority,
    wspCreatePageFile,
    wspCreatePermanent,
    wspBackup,
    wspRestore,
    wspShutdown,
    wspDebug,
    wspAudit,
    wspSystemEnvironment,
    wspChangeNotify,
    wspRemoteShutdown,
    wspUndock,
    wspSyncAgent,
    wspEnableDelegation,
    wspManageVolume,
    wspImpersonate,
    wspCreateGlobal,
    wspTrustedCredmanAccess,
    wspRelabel,
    wspIncWorkingSet,
    wspTimeZone,
    wspCreateSymbolicLink);

  /// TSynWindowsPrivileges set synchronized with WinAPI
  TWinSystemPrivileges = set of TWinSystemPrivilege;

  /// define which WinAPI token is to be retrieved
  // - define the execution context, i.e. if the token is used for the current
  // process or the current thread, and wttProcessUnLock if lock is not needed
  // - used e.g. by TSynWindowsPrivileges or mormot.core.os.security
  TWinTokenType = (
    wttProcess,
    wttProcessUnLock,
    wttThread);

  /// state machine used to open a Windows Security token for process or thread
  {$ifdef USERECORDWITHMETHODS}
  TOpenToken = record
  {$else}
  TOpenToken = object
  {$endif USERECORDWITHMETHODS}
  public
    TokenType: TWinTokenType;
    Flag: (fNone, fImpersonified, fLocked);
    Handle: THandle; // last for proper structure alignment
    /// calls OpenProcessToken() or OpenThreadToken() to get the current token
    // - raises an EOSException on failure
    // - caller should then run RawTokenClose() once done with the Token handle
    // - also locks a global mutex for wttProcess but not for wttProcessUnLock
    procedure Open(wtt: TWinTokenType; access: cardinal);
    /// call CloseHandle(), then UnLock or RevertToSelf if needed
    procedure Close;
  end;

  /// manage available privileges on Windows platform
  // - not all available privileges are active for all process
  // - for usage of more advanced WinAPI, explicit enabling of privilege is
  // sometimes needed
  {$ifdef USERECORDWITHMETHODS}
  TSynWindowsPrivileges = record
  {$else}
  TSynWindowsPrivileges = object
  {$endif USERECORDWITHMETHODS}
  private
    fAvailable: TWinSystemPrivileges;
    fEnabled: TWinSystemPrivileges;
    fDefEnabled: TWinSystemPrivileges;
    fToken: TOpenToken;
    function SetPrivilege(wsp: TWinSystemPrivilege; on: boolean): boolean;
    function LoadPrivileges: boolean;
  public
    /// initialize the object dedicated to management of available privileges
    // - should eventually call Done() to release any resource
    // - default wttThread seems faster and safer for most local calls
    // - wttProcess will lock a critical section until Done() is called
    // - wttProcessUnLock is by design refused
    procedure Init(aTokenType: TWinTokenType = wttThread;
      aLoadPrivileges: boolean = true);
    /// finalize the object and relese Token handle
    // - aRestoreInitiallyEnabled parameter can be used to restore initially
    // state of enabled privileges
    procedure Done(aRestoreInitiallyEnabled: boolean = true);
    /// enable privilege
    // - if aPrivilege is already enabled return true, if operation is not
    // possible (required privilege doesn't exist or API error) return false
    function Enable(aPrivilege: TWinSystemPrivilege): boolean; overload;
    /// enable one or several privilege(s) from a set
    // - if aPrivilege is already enabled return true, if operation is not
    // possible (required privilege doesn't exist or API error) return false
    function Enable(aPrivilege: TWinSystemPrivileges): boolean; overload;
    /// disable privilege
    // - if aPrivilege is already disabled return true, if operation is not
    // possible (required privilege doesn't exist or API error) return false
    function Disable(aPrivilege: TWinSystemPrivilege): boolean;
    /// set of available privileges for current process/thread
    property Available: TWinSystemPrivileges
      read fAvailable;
    /// set of enabled privileges for current process/thread
    property Enabled: TWinSystemPrivileges
      read fEnabled;
    /// low-level access to the privileges token handle
    property Token: THandle
      read fToken.Handle;
    /// low-level access to the privileges token type
    property TokenType: TWinTokenType
      read fToken.TokenType;
  end;

  /// which information was returned by GetProcessInfo() overloaded functions
  // - wpaiPID is set when PID was retrieved
  // - wpaiBasic with ParentPID/BasePriority/ExitStatus/PEBBaseAddress/AffinityMask
  // - wpaiPEB with SessionID/BeingDebugged
  // - wpaiCommandLine and wpaiImagePath when CommandLine and ImagePath are set
  TWinProcessAvailableInfos = set of (
    wpaiPID,
    wpaiBasic,
    wpaiPEB,
    wpaiCommandLine,
    wpaiImagePath);

  /// information returned by GetProcessInfo() overloaded functions
  TWinProcessInfo = record
    /// which information was returned within this structure
    AvailableInfo: TWinProcessAvailableInfos;
    /// the Process ID
    PID: cardinal;
    /// the Parent Process ID
    ParentPID: cardinal;
    /// Terminal Services session identifier associated with this process
    SessionID: cardinal;
    /// points to the low-level internal PEB structure
    // - you can not directly access this memory, unless ReadProcessMemory()
    // with proper wspDebug priviledge API is called
    PEBBaseAddress: pointer;
    /// GetProcessAffinityMask-like value
    AffinityMask: cardinal;
    /// process priority
    BasePriority: integer;
    /// GetExitCodeProcess-like value
    ExitStatus: integer;
    /// indicates whether the specified process is currently being debugged
    BeingDebugged: byte;
    /// command-line string passed to the process
    CommandLine: SynUnicode;
    /// path of the image file for the process
    ImagePath: SynUnicode;
  end;

  PWinProcessInfo = ^TWinProcessInfo;
  TWinProcessInfoDynArray = array of TWinProcessInfo;

function ToTextU(w: TWinSystemPrivilege): PUtf8Char; overload;

/// low-level retrieveal of raw binary information for a given token
// - on success, returns the number of bytes retrieved into buf.buf
// - this function never raise an exception but return 0 on error
// - caller should eventually run buf.Done to release the buf result memory
function RawTokenGetInfo(tok: THandle; tic: TTokenInformationClass;
  var buf: TSynTempBuffer): cardinal;

/// retrieve low-level process information, from the Windows API
// - will set the needed wspDebug / SE_DEBUG_NAME priviledge during the call
procedure GetProcessInfo(aPid: cardinal; out aInfo: TWinProcessInfo); overload;

/// retrieve low-level process(es) information, from the Windows API
// - will set the needed wspDebug / SE_DEBUG_NAME priviledge during the call
procedure GetProcessInfo(const aPidList: TCardinalDynArray;
  out aInfo: TWinProcessInfoDynArray); overload;

/// set the current system time as UTC timestamp
// - we define two functions with diverse signature to circumvent the FPC RTL
// TSystemTime field order inconsistency - POSIX version is in mormot.core.os
// - warning: do not call this function directly, but rather mormot.core.datetime
// TSynSystemTime.ChangeOperatingSystemTime cross-platform method instead
function SetSystemTime(const utctime: TSystemTime): boolean;


{ netapi32.dll API calls - see also mormot.lib.sspi.pas }

const
  netapi32 = 'netapi32.dll';

  NERR_Success = 0;

  DSROLE_PRIMARY_DS_RUNNING          = $00000001;
  DSROLE_PRIMARY_DS_MIXED_MODE       = $00000002;
  DSROLE_UPGRADE_IN_PROGRESS         = $00000004;
  DSROLE_PRIMARY_DS_READONLY         = $00000008;
  DSROLE_PRIMARY_DOMAIN_GUID_PRESENT = $01000000;

type
  TNetApiStatus = cardinal;

  /// define the join status of a computer for WinJoinStatus()
  TJoinStatus = (
    jsUnknown,
    jsUnjoined,
    jsWorkgroup,
    jsDomain);

type
  /// the role of a computer in its primary domain or workgroup
  TWinDomainRole = (
    wdrStandaloneWorkstation,
    wdrMemberWorkstation,
    wdrStandaloneServer,
    wdrMemberServer,
    wdrBackupDomainController,
    wdrPrimaryDomainController);

  /// the local computer domain information as returned by WinPrimaryDomainInfo()
  // - retrieved from the Windows DsRoleGetPrimaryDomainInformation() API
  // - could also identify a standalone computer or a workgroup member
  TWinDomainInfo = record
    /// the role of the computer within its domain or workgroup
    Role: TWinDomainRole;
    /// the raw DSROLE_PRIMARY_* flags returned by the Windows API
    Flags: cardinal;
    /// the DNS name of the joined Active Directory domain
    // - e.g. 'ad.mycompany.com', or '' if no AD domain is available
    DomainName: RawUtf8;
    /// the NetBIOS name of the domain or workgroup
    // - e.g. 'MYCOMPANY' or 'WORKGROUP'
    NetbiosDomain: RawUtf8;
    /// the DNS name of the Active Directory forest root domain
    // - may differ from DomainName if joined to a child domain
    // - could be used to discover Global Catalog servers
    ForestName: RawUtf8;
    /// the unique identifier of the joined Active Directory domain
    // - is not the computer, domain controller or forest GUID
    // - equals GUID_NULL if DSROLE_PRIMARY_DOMAIN_GUID_PRESENT is not set
    DomainGuid: TGuid;
  end;

/// published raw netapi32.dll function since needed by mormot.lib.sspi
function NetApiBufferFree(Buffer: pointer): TNetApiStatus;
    stdcall; external netapi32;

/// return join status of a given computer, local if server is default ''
// - could return the associated joined workgroup or domain name
// - the value is cached for the current computer (server = '')
function WinJoinStatus(const server: RawUtf8 = ''; name: PRawUtf8 = nil): TJoinStatus;

/// retrieve the local computer domain membership information
// - returns false if the DsRol*() Windows API is unavailable or failed
// - may return true on a standalone computer with no AD domain
function WinPrimaryDomainInfo(var Info: TWinDomainInfo): boolean;

/// retrieve the DNS name of the joined Active Directory domain
// - returns '' if unavailable or not joined to an AD domain
function WinPrimaryAdDomainName: RawUtf8;


{ some Windows API redefined here for Delphi and FPC consistency }

type
  TTimeZoneName = array[0..31] of WideChar;
  TTimeZoneInformation = record
    Bias: integer;
    StandardName: TTimeZoneName;
    StandardDate: TSystemTime;
    StandardBias: integer;
    DaylightName: TTimeZoneName;
    DaylightDate: TSystemTime;
    DaylightBias: integer;
  end;

  TDynamicTimeZoneInformation = record
    TimeZone: TTimeZoneInformation; // XP information
    TimeZoneKeyName: array[0..127] of WideChar;
    DynamicDaylightTimeDisabled: boolean;
  end;

function GetTimeZoneInformation(var info: TTimeZoneInformation): DWord;
  stdcall; external kernel32;

/// allow to change the current system time zone on Windows
// - don't use this low-level function but the high-level mormot.core.search
// TSynTimeZone.ChangeOperatingSystemTimeZone method
// - will set the needed wspSystemTime / SE_SYSTEMTIME_NAME priviledge
// - will select the proper API before and after Vista, if needed
// - raise EOSException on failure
procedure SetSystemTimeZone(const info: TDynamicTimeZoneInformation);

type
  /// the SID types, as recognized by LookupSid() and LookupName()
  TSidType = (
    stUndefined,
    stTypeUser,
    stTypeGroup,
    stTypeDomain,
    stTypeAlias,
    stTypeWellKnownGroup,
    stTypeDeletedAccount,
    stTypeInvalid,
    stTypeUnknown,
    stTypeComputer,
    stTypeLabel,
    stTypeLogonSession);
  /// pointer to a SID type for LookupName() optional parameter
  PSidType = ^TSidType;

/// return the SID of a given token, nil if none found
// - the returned PSid is located within buf temporary buffer
// - so caller should call buf.Done once this PSid value is not needed any more
function RawTokenSid(tok: THandle; var buf: TSynTempBuffer): PSid;

/// return the group SIDs of a given token, nil if none found
// - the returned PSid is located within buf temporary buffer
// - so caller should call buf.Done once this PSid value is not needed any more
function RawTokenGroups(tok: THandle; var buf: TSynTempBuffer): PSids;

/// return the group SIDs of a given token as text dynamic array
function TokenGroupsText(tok: THandle): TRawUtf8DynArray;

/// check if a group SID is part of a given token
function TokenHasGroup(tok: THandle; sid: PSid): boolean;

/// check if any group SID is part of a given token
function TokenHasAnyGroup(tok: THandle; const sid: RawSidDynArray): boolean;

/// return the SID of the current user, from process or thread, as text
// - e.g. 'S-1-5-21-823746769-1624905683-418753922-1000'
// - optionally returning the name and domain via LookupSid()
function CurrentSid(wtt: TWinTokenType = wttProcessUnLock;
  name: PRawUtf8 = nil; domain: PRawUtf8 = nil): RawUtf8;

/// return the SID of the current user, from process or thread, as raw binary
procedure CurrentRawSid(out sid: RawSid; wtt: TWinTokenType = wttProcessUnLock;
  name: PRawUtf8 = nil; domain: PRawUtf8 = nil);

/// return the SID of the domain or the current user, as raw binary
function CurrentDomain: RawSid;

/// return the SID of the current user groups, from process or thread, as text
function CurrentGroupsSid(wtt: TWinTokenType = wttProcessUnLock): TRawUtf8DynArray;

/// recognize the well-known SIDs from the current user, from process or thread
// - for instance, for an user with administrator rights on Windows, returns
// $ [wksWorld, wksLocal, wksConsoleLogon, wksIntegrityHigh, wksInteractive,
// $  wksAuthenticatedUser, wksThisOrganisation, wksBuiltinAdministrators,
// $  wksBuiltinUsers, wksNtlmAuthentication]
function CurrentKnownGroups(wtt: TWinTokenType = wttProcessUnLock): TWellKnownSids;

/// fast check if the current user, from process or thread, has a well-known group SID
// - e.g. CurrentUserHasGroup(wksLocalSystem) returns true for LOCAL_SYSTEM user
function CurrentUserHasGroup(wks: TWellKnownSid;
  wtt: TWinTokenType = wttProcessUnLock): boolean; overload;

/// fast check if the current user, from process or thread, has a given group SID
function CurrentUserHasGroup(const sid: RawUtf8;
  wtt: TWinTokenType = wttProcessUnLock): boolean; overload;

/// fast check if the current user, from process or thread, has a given group SID
function CurrentUserHasGroup(sid: PSid;
  wtt: TWinTokenType = wttProcessUnLock): boolean; overload;

/// fast check if the current user, from process or thread, has any given group SID
function CurrentUserHasAnyGroup(const sid: RawSidDynArray;
  wtt: TWinTokenType = wttProcessUnLock): boolean;

/// fast check if the current user, from process or thread, match a group by name
// - calls LookupSid() on each group SID of this user, and filter with name/domain
function CurrentUserHasGroup(const name, domain, server: RawUtf8;
  wtt: TWinTokenType = wttProcessUnLock): boolean; overload;

/// check enabled Administrators membership in the current process token
// - unlike CurrentUserHasGroup(), excludes deny-only or disabled groups
function CurrentUserIsAdmin: boolean;

/// retrieve the name and domain of a given SID
// - returns stUndefined if the SID could not be resolved by LookupAccountSid()
function LookupSid(sid: PSid; out name, domain: RawUtf8;
  const server: RawUtf8 = ''): TSidType; overload;

/// retrieve the name and domain of a given SID, encoded from text
// - returns stUndefined if the SID could not be resolved by LookupAccountSid()
function LookupSid(const sid: RawUtf8; out name, domain: RawUtf8;
  const server: RawUtf8 = ''): TSidType; overload;

/// retrieve the name and domain of a given Token
function LookupToken(tok: THandle; out name, domain: RawUtf8;
  const server: RawUtf8 = ''): boolean; overload;

/// retrieve the 'domain\name' combined value of a given Token
function LookupToken(tok: THandle; const server: RawUtf8 = ''): RawUtf8; overload;

/// retrieve the 'domain\name' combined value of a given Token
procedure LookupTokenVar(tok: THandle; const server: RawUtf8; var result: RawUtf8);

/// retrieve the binary SID and type of a given account by name
// - use fully qualified account names (for example, domain_name\user_name)
function LookupName(const system, account: RawUtf8;
  out domain: RawUtf8; out sid: TSid): TSidType; overload;

/// retrieve the text SID of a given account by name
// - use fully qualified account names (for example, domain_name\user_name)
// instead of isolated names (for example, user_name); fully qualified names are
// unambiguous and provide better performance when the lookup is performed. This
// function also supports fully qualified DNS names (for example,
// example.example.com\user_name) and user principal names (UPN) (for example,
// someone@example.com)
function LookupName(const system, account: RawUtf8;
  domain: PRawUtf8 = nil; st: PSidType = nil): RawUtf8; overload;

type
  /// select a type of output for the WinComputerName() function
  // - cnfNetbios may be truncated so return e.g. 'corporate-mail-'
  // - cnfHostname is e.g. 'corporate-mail-server'
  // - cnfDomain is e.g. 'microsoft.com'
  // - cnfFqn is e.g. 'corporate-mail-server.microsoft.com'
  // - cnfLocalNetbios, cnfLocalHostname, cnfLocalDomain and
  // cnfLocalFqn return the local/physical node name on a cluster
  TComputerNameFormat = (
    cnfNetbios,
    cnfHostname,
    cnfDomain,
    cnfFqn,
    cnfLocalNetbios,
    cnfLocalHostname,
    cnfLocalDomain,
    cnfLocalFqn);

  /// extended type output for WinComputerName() and WinUserName() functions
  // - enfFqdn is e.g. 'CN=Jeff Smith,OU=Users,DC=Engineering,DC=Microsoft,DC=Com'
  // - enfSam is e.g. 'Engineering\JSmith'
  // - enfDisplay is e.g. 'Jeff Smith'
  // - enfGuid is e.g. '{4fa050f0-f561-11cf-bdd9-00aa003a77b6}'
  // - enfUuid is e.g. '4fa050f0-f561-11cf-bdd9-00aa003a77b6'
  // - enfCanonical is e.g. 'engineering.microsoft.com/software/someone'
  // - enfUserPrincipal is e.g. 'someone@example.com'
  // - enfServicePrincipal is e.g. 'www/www.microsoft.com@microsoft.com'
  // - enfDnsDomain is e.g. 'engineering.microsoft.com/software\JSmith'
  // - enfGivenname (only for WinUserName) is e.g. 'Jeff'
  // - enfSurname (only for WinUserName) is e.g. 'Smith'
  TExtendedNameFormat = (
    enfFqdn,
    enfSam,
    enfDisplay,
    enfGuid,
    enfUuid,
    enfCanonical,
    enfUserPrincipal,
    enfServicePrincipal,
    enfDnsDomain,
    enfGivenname,
    enfSurname);

/// retrieves a NetBIOS or DNS name associated with the local computer
function WinComputerName(fmt: TComputerNameFormat = cnfFqn): RawUtf8; overload;

/// retrieves an extended name associated with the local computer
function WinComputerName(fmt: TExtendedNameFormat): RawUtf8; overload;

/// retrieves an extended name associated with the current user
function WinUserName(fmt: TExtendedNameFormat): RawUtf8;

type
  /// define the kind of resource access by GetFileSecurityDescriptor()
  // - match the SE_OBJECT_TYPE low-level Windows definition
  // - nrtFile is a relative, absolute or UNC file name e.g. 'c:\toto\titi.txt'
  // - nrtService expects a local 'ServiceName' or '\\ComputerName\ServiceName'
  // - nrtPrinter expects a local 'PrinterName' or '\\ComputerName\PrinterName'
  // - nrtRegistryKey expects local 'CURRENT_USER\SomePath', 'MACHINE\SomePath',
  // 'USERS\SomePath' or remote '\\ComputerName\CLASSES_ROOT\SomePath'
  // - nrtNetworkShare is e.g. 'ShareName' or '\\ComputerName\ShareName'
  // - nrtKernelObject are e.g. named semaphore, event, mutex or file mapping
  // - nrtWindowObject is not applicable
  // - nrtDsObject indicates a directory entry, in X.500 form, e.g.
  // 'CN=SomeObject,OU=ou2,OU=ou1,DC=DomainName,DC=CompanyName,DC=com,O=internet'
  // - nrtDsObjectAll indicates a directory entry and all its properties
  // - other fields are less used and somewhat undocumented
  TNamedResourceType = (
    nrtUnknown,
    nrtFile,
    nrtService,
    nrtPrinter,
    nrtRegistryKey,
    nrtNetworkShare,
    nrtKernelObject,
    nrtWindowObject,
    nrtDsObject,
    nrtDsObjectAll,
    nrtProviderDefinedObjet,
    nrtWmiGuidObject,
    nrtWow64RegistryKey32,
    nrtWow64RegistryKey64);

/// retrieve the security descriptor information from a given file or named resource
// - will also set the wspSecurity priviledge, unless privileges is [], e.g. to
// reuse a single TSynWindowsPrivileges.Enable() instance between several calls
function GetSystemSecurityDescriptor(const fn: TFileName;
  out dest: TSecurityDescriptor;
  info: TSecurityDescriptorInfos = [sdiOwner, sdiGroup, sdiDacl];
  kind: TNamedResourceType = nrtFile;
  privileges: TWinSystemPrivileges = [wspSecurity]): boolean;

/// change the security descriptor information of a given file or named resource
// - info covers the extent of dest fields to be updated in the system - its
// default [] value will use dest.Modified flags
// - may require ownership to the resource, or the wspTakeOwnership privilege
// - wspSecurity privilege may also be needed, e.g. for DACL
function SetSystemSecurityDescriptor(const fn: TFileName;
  const dest: TSecurityDescriptor; info: TSecurityDescriptorInfos = [];
  kind: TNamedResourceType = nrtFile;
  privileges: TWinSystemPrivileges = [wspSecurity]): boolean;

/// check the Windows registry to see if AIA automatic retrieval has been disabled
// - in HKLM:Software\Policies\Microsoft\SystemCertificates\ChainEngine\Config as documented in
// https://learn.microsoft.com/en-us/windows-server/security/authority-information-access-retrieval
function IsAiaDisabledInWindowsRegistry: boolean;

type
  /// the result of WinVerifyExeSignature()
  // - wvsValid: the signature is valid and its certificates chain is trusted
  // - wvsUnsupported: this operating system does not support wintrust.dll
  // - wvsNotSigned: the file has no (embedded) signature
  // - wvsBadDigest: the file content has been tampered after signing
  // - wvsUntrustedRoot: certificate chain ends with an untrusted root
  // - wvsExpired: a certificate of the chain has expired (and no timestamp)
  // - wvsRevoked: a certificate of the chain has been revoked
  // - wvsDistrust: a certificate is explicitly distrusted by the user/admin
  // - wvsNotTrusted: the subject is not trusted for the specified action, or
  // the local security policy forbids it
  // - wvsNoRevocationCheck: revocation could not be checked (e.g. offline)
  // - wvsError: the file can't be read, or any other WinVerifyTrust() error
  TWinVerifyStatus = (
    wvsValid,
    wvsUnsupported,
    wvsNotSigned,
    wvsBadDigest,
    wvsUntrustedRoot,
    wvsExpired,
    wvsRevoked,
    wvsDistrust,
    wvsNotTrusted,
    wvsNoRevocationCheck,
    wvsError);

function ToText(st: TWinVerifyStatus): PShortString; overload;

/// verify the Authenticode digital signature of a file using the Windows API
// - calls WinVerifyTrust(WINTRUST_ACTION_GENERIC_VERIFY_V2) without any UI
// - by default, no revocation check is done, so no network access occurs: set
// CheckRevocation=true to validate the whole certificates chain (with a
// possible slow network access to the CRL/OCSP servers)
// - ErrorCode, if not nil, will contain the raw HRESULT of WinVerifyTrust()
// - only the embedded signature is checked: catalog-signed files (e.g. most
// Windows system files) will return wvsNotSigned
function WinVerifyExeSignature(const FileName: TFileName;
  CheckRevocation: boolean = false; ErrorCode: PCardinal = nil): TWinVerifyStatus;

/// return true if WinVerifyExeSignature() returns wvsValid
// - a convenient wrapper to check the Authenticode signature of a file
function IsExeSignatureValid(const FileName: TFileName;
  CheckRevocation: boolean = false): boolean;


{$endif OSWINDOWS}


implementation


{ ****************** Security IDentifier (SID) Definitions }

function SidLength(sid: PSid): PtrInt;
begin
  if sid = nil then
    result := 0
  else
    result := PtrInt(sid^.SubAuthorityCount) shl 2 + SID_MINLEN;
end;

function SidCompare(a, b: PSid): integer;
var
  l: PtrInt;
begin
  l := SidLength(a);
  result := l - SidLength(b);
  if result = 0 then
    result := MemCmp(pointer(a), pointer(b), l);
end;

procedure ToRawSid(sid: PSid; out result: RawSid);
begin
  if sid <> nil then
    FastSetRawByteString(RawByteString(result), sid, SidLength(sid));
end;

procedure FillZero(var sid: TSid);
begin
  PInt64(@sid)^ := 0;
end;

procedure SidAppendShort(sid: PSid; var s: ShortString);
var
  a: PSidAuth;
  i: PtrInt;
begin // faster than ConvertSidToStringSidA(), and cross-platform
  if (sid = nil ) or
     (sid^.Revision <> 1) then // invalid SID
    exit;
  a := @sid^.IdentifierAuthority;
  if (a^[0] <> 0) or
     (a^[1] <> 0) then
  begin
    AppendShort('S-1-0x', s);
    for i := 0 to 5 do // hexa 48-bit IdentifierAuthority, i.e. S-1-0x######-..
      AppendShortByteHex(a^[i], s)
  end
  else
  begin
    AppendShort('S-1-', s);
    AppendShortCardinal(bswap32(PCardinal(@a^[2])^), s);
  end;
  for i := 0 to PtrInt(sid^.SubAuthorityCount) - 1 do
  begin
    AppendShortCharSafe('-', s);
    AppendShortCardinal(sid^.SubAuthority[i], s);
  end;
end;

function SidToText(sid: PSid): RawUtf8;
begin
  SidToText(sid, result);
end;

procedure SidToText(sid: PSid; var text: RawUtf8);
var
  tmp: ShortString;
begin
  tmp[0] := #0;
  SidAppendShort(sid, tmp);
  FastSetString(text, @tmp[1], ord(tmp[0]));
end;

function SidsToText(sids: PSids): TRawUtf8DynArray;
var
  i: PtrInt;
begin
  result := nil;
  SetLength(result, length(sids));
  for i := 0 to length(sids) - 1 do
    SidToText(sids[i], result[i]);
end;

function IsValidRawSid(const sid: RawSid): boolean;
var
  l: PtrInt;
begin
  l := length(sid) - SID_MINLEN;
  result := (l >= 0) and
            (PtrInt(PSid(sid)^.SubAuthorityCount) shl 2 = l); // SidLength()
end;

function HasSid(const sids: PSids; sid: PSid): boolean;
var
  i: PtrInt;
begin
  result := true;
  if sid <> nil then
    for i := 0 to length(sids) - 1 do
      if SidCompare(sid, sids[i]) = 0 then
        exit;
  result := false;
end;

function HasAnySid(const sids: PSids; const sid: RawSidDynArray): boolean;
var
  i: PtrInt;
begin
  result := true;
  for i := 0 to length(sid) - 1 do
    if HasSid(sids, pointer(sid[i])) then
      exit;
  result := false;
end;

procedure AddRawSid(var sids: RawSidDynArray; sid: PSid);
var
  n: PtrInt;
begin
  if sid = nil then
    exit;
  n := length(sids);
  SetLength(sids, n + 1);
  ToRawSid(sid, sids[n]);
end;

function RawSidToText(const sid: RawSid): RawUtf8;
begin
  if IsValidRawSid(sid) then
    SidToText(pointer(sid), result)
  else
    FastAssignNew(result);
end;

function GetNextUInt32(var P: PUtf8Char): cardinal;
  {$ifdef HASINLINE} inline; {$endif}
var
  c: cardinal;
  u: PUtf8Char;
begin
  result := 0;
  u := P;
  if u = nil then
    exit;
  repeat
    c := ord(u^) - 48;
    if c > 9 then
      break
    else
      result := result * 10 + c;
    inc(u);
  until false;
  while u^ in ['.', '-', ' '] do
    inc(u);
  P := u;
end;

function TextToSid(var P: PUtf8Char; out sid: TSid): boolean;
begin
  result := false;
  if (P = nil) or
     (PCardinal(P)^ <> SID_REV32) then
    exit;
  inc(P, 4);
  if not (P^ in ['0'..'9']) then
    exit;
  PInt64(@sid)^ := 1; // initialize TSid structure
  PCardinal(@sid.IdentifierAuthority[2])^ := bswap32(GetNextUInt32(P));
  while P^ in ['0'..'9'] do
  begin
    sid.SubAuthority[sid.SubAuthorityCount] := GetNextUInt32(P);
    inc(sid.SubAuthorityCount);
    if sid.SubAuthorityCount = 0 then
      exit; // avoid any overflow
  end;
  result := true; // P^ is likely to be #0
end;

function TextToRawSid(const text: RawUtf8): RawSid;
begin
  TextToRawSid(text, result);
end;

function TextToRawSid(const text: RawUtf8; out sid: RawSid): boolean;
var
  tmp: TSid; // maximum size possible on stack (1032 bytes)
  p: PUtf8Char;
begin
  p := pointer(text);
  result := TextToSid(p, tmp) and
            (p^ = #0);
  if result then
    ToRawSid(@tmp, sid);
end;

function TextToRawSidArray(const text: array of RawUtf8; out sid: RawSidDynArray): boolean;
var
  i, n: PtrInt;
begin
  n := length(Text);
  SetLength(sid, n);
  for i := 0 to n - 1 do
    if not TextToRawSid(text[i], sid[i]) then
    begin
      sid := nil;
      result := false;
      exit;
    end;
  result := true;
end;

function SidIsDomain(s: PSid): boolean;
begin
  result := (s <> nil) and
            ((PCardinal(s)^ = SID_DOM_MASKRID) or   // SubAuthorityCount in [4,5]
             (PCardinal(s)^ = SID_DOM_MASKSID)) and // to allow domain or rid
            (s^.SubAuthority[0] = 21) and
            (PCardinalArray(s)[1] = SID_DOM_MASKAUT);
end;

function SidToDomain(var Sid: RawSid): boolean;
begin
  result := (length(Sid) >= SID_DOMAINLEN) and
            SidIsDomain(pointer(Sid));
  if not result then
    exit;
  SetLength(Sid, SID_DOMAINLEN);     // in-place truncate
  PSid(Sid)^.SubAuthorityCount := 4; // adjust length
end;

function TryDomainTextToSid(const Domain: RawUtf8; out Dom: RawSid): boolean;
var
  tmp: TSid;
  p: PUtf8Char;
begin
  result := true;
  if Domain = '' then
    exit; // no Domain involved: continue
  p := pointer(Domain);
  result := TextToSid(p, tmp) and // expects S-1-5-21-xx-xx-xx[-rid]
            (p^ = #0) and
            SidIsDomain(@tmp);
  if not result then
    exit; // this Domain text is no valid domain SID
  tmp.SubAuthorityCount := 5; // reserve place for WKR_RID[wkr] trailer
  tmp.SubAuthority[4] := 0;
  ToRawSid(@tmp, Dom);        // output Dom as S-1-5-21-xx-xx-xx-RID
end;

function SidSameDomain(sid, dom: PSid): boolean;
begin
  result := (PCardinal(sid)^ = SID_DOM_MASKRID) and         // rid
            (PCardinalArray(sid)[1] = SID_DOM_MASKAUT) and  // S-1-5
            (PInt64Array(sid)[1] = PInt64Array(dom)[1]) and // auth[0..1]
            (PInt64Array(sid)[2] = PInt64Array(dom)[2]);    // auth[2..3]
            // so sid.SubAuthority[4] will contain any RID
end;

function SidReplaceDomain(OldDomain, NewDomain: PSid; maxRid: cardinal;
  var Sid: RawSid): integer;
begin
  if (length(Sid) <> SID_RIDLEN) or
     not SidSameDomain(pointer(Sid), OldDomain) or
     (PSid(Sid)^.SubAuthority[4] > maxRid) then
  begin
    result := 0;
    exit;
  end;
  if GetRefCount(Sid) <> 1 then
    UniqueString(AnsiString(Sid)); // paranoid
  MoveFast(pointer(NewDomain)^, pointer(Sid)^, SID_DOMAINLEN); // overwrite
  result := 1;
end;

function SidReplaceAny(const OldSid, NewSid: RawSidDynArray; var Sid: RawSid): integer;
var
  i: PtrInt;
begin
  for i := 0 to length(OldSid) - 1 do
    if OldSid[i] = Sid then
    begin
      Sid := NewSid[i];
      result := 1;
      exit;
    end;
  result := 0;
end;

function SidReplaceAny(const OldSid, NewSid: RawSidDynArray;
  var Sid: TSid; SidLen: PtrInt): integer;
var
  i: PtrInt;
begin
  for i := 0 to length(OldSid) - 1 do
    {$ifdef ASMX64}
    if MemCmp(pointer(OldSid[i]), @Sid, SidLen) = 0 then // use SSE2 asm
    {$else}
    if mormot.core.base.CompareMem(pointer(OldSid[i]), @Sid, SidLen) then
    {$endif ASMX64}
    begin
      MoveFast(pointer(NewSid[i])^, Sid, SidLen); // in-place overwrite
      result := 1;
      exit;
    end;
  result := 0;
end;

procedure SddlInitialize; forward;
var
  SddlInitialized: boolean; // delayed initialization of those lookup constants
  KNOWN_SID: array[TWellKnownSid] of RawSid;
  KNOWN_SID_TEXT: array[TWellKnownSid] of TShort23;

const
  INTEGRITY_SID:
      array[wksIntegrityUntrusted .. wksIntegritySecureProcess] of word = (
    0, 4096, 8192, 8448, 12288, 16384, 20480, 28672); // S-1-16-x known values
  AUTH_SID: array[wksNtlmAuthentication .. wksDigestAuthentication] of byte = (
    10, 14, 21); // S-1-5-64-x

procedure ComputeKnownSid(wks: TWellKnownSid);
var
  sid: TSid;
begin
  PInt64(@sid)^ := $0101; // sid.Revision=1, sid.SubAuthorityCount=1
  if wks <= wksLocal then
  begin // S-1-1-0
    sid.IdentifierAuthority[5] := ord(wks);
    sid.SubAuthority[0] := 0;
  end
  else if wks = wksConsoleLogon then
  begin // S-1-2-1
    sid.IdentifierAuthority[5] := 2;
    sid.SubAuthority[0] := 1;
  end
  else if wks <= wksCreatorOwnerRights then
  begin // S-1-3-0
    sid.IdentifierAuthority[5] := 3;
    sid.SubAuthority[0] := ord(wks) - ord(wksCreatorOwner);
  end
  else if wks <= high(INTEGRITY_SID) then
  begin
    sid.IdentifierAuthority[5] := 16; // S-1-16-x
    sid.SubAuthority[0] := INTEGRITY_SID[wks];
  end
  else if wks <= wksAuthenticationKeyPropertyAttestation then
  begin // S-1-18-1
    sid.IdentifierAuthority[5] := 18;
    sid.SubAuthority[0] := ord(wks) - (ord(wksAuthenticationAuthorityAsserted) - 1)
  end
  else
  begin // S-1-5-x
    sid.IdentifierAuthority[5] := 5;
    if wks = wksNtAuthority then
      sid.SubAuthorityCount := 0
    else if wks <= wksInteractive then
      sid.SubAuthority[0] := ord(wks) - ord(wksNtAuthority)
    else if wks <= wksThisOrganisation then
      sid.SubAuthority[0] := ord(wks) - (ord(wksNtAuthority) - 1)
    else if wks <= wksNetworkService then
      sid.SubAuthority[0] := ord(wks) - (ord(wksNtAuthority) - 2)
    else if wks <= wksLocalAccountAndAdministrator then //  S-1-5-113
      sid.SubAuthority[0] := ord(wks) - (ord(wksLocalAccount) - 113)
    else if wks = wksBuiltinWriteRestrictedCode then
      sid.SubAuthority[0] := 33
    else if wks = wksBuiltinUserModeDriver then // S-1-5-84-0-0-0-0-0
    begin
      sid.SubAuthorityCount := 6;
      sid.SubAuthority[0] := 84;
      sid.SubAuthority[1] := 0;
      sid.SubAuthority[2] := 0;
      sid.SubAuthority[3] := 0;
      sid.SubAuthority[4] := 0;
      sid.SubAuthority[5] := 0;
    end
    else
    begin
      sid.SubAuthority[0] := 32;
      if wks <> wksBuiltinDomain then
      begin
        sid.SubAuthorityCount := 2; // S-1-5-32-###
        if wks <= wksBuiltinDcomUsers then
          sid.SubAuthority[1] := ord(wks) - (ord(wksBuiltinAdministrators) - 544)
        else if wks <= wksBuiltinDeviceOwners then
          sid.SubAuthority[1] := ord(wks) - (ord(wksBuiltinIUsers) - 568)
        else if wks <= wksCapabilityContacts then
        begin // S-1-15-3-1
          sid.IdentifierAuthority[5] := 15;
          sid.SubAuthority[0] := 3;
          sid.SubAuthority[1] := ord(wks) - (ord(wksCapabilityInternetClient) - 1)
        end
        else if wks <= wksBuiltinAnyRestrictedPackage then
        begin // S-1-15-2-1
          sid.IdentifierAuthority[5] := 15;
          sid.SubAuthority[0] := 2;
          sid.SubAuthority[1] := ord(wks) - (ord(wksBuiltinAnyPackage) - 1)
        end
        else if wks <= high(AUTH_SID) then
        begin
          sid.SubAuthority[0] := 64;
          sid.SubAuthority[1] := AUTH_SID[wks]; // S-1-5-64-x
        end;
      end;
    end;
  end;
  ToRawSid(@sid, KNOWN_SID[wks]);
  SidAppendShort(@sid, KNOWN_SID_TEXT[wks]);
end;

function KnownRawSid(wks: TWellKnownSid): RawSid;
begin
  KnownRawSid(wks, result);
end;

procedure KnownRawSid(wks: TWellKnownSid; var sid: RawSid);
begin
  if not SddlInitialized then
    SddlInitialize;
  sid := KNOWN_SID[wks];
end;

procedure KnownRawSid(wks: TWellKnownSid; var sid: TSid);
var
  s: PSid;
begin
  if not SddlInitialized then
    SddlInitialize;
  s := pointer(KNOWN_SID[wks]);
  MoveFast(s^, sid, SidLength(s));
end;

function KnownSidToText(wks: TWellKnownSid): PShortString;
begin
  if not SddlInitialized then
    SddlInitialize;
  result := @KNOWN_SID_TEXT[wks];
end;

// https://learn.microsoft.com/en-us/windows/win32/secauthz/well-known-sids
// https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-dtyp/81d92bba-d22b-4a8c-908a-554ab29148ab

function SidToKnown(sid: PSid): TWellKnownSid;
var
  c: integer;
begin
  result := wksNull; // not recognized
  if (sid = nil) or
     (sid.Revision <> 1) or
     (PCardinal(@sid.IdentifierAuthority)^ <> 0) or
     (sid.IdentifierAuthority[4] <> 0) then
    exit;
  case sid.SubAuthorityCount of // very fast O(1) SID binary recognition
    0:
      if sid.IdentifierAuthority[5] = 5 then
        result := wksNtAuthority; // S-1-5
    1:
      begin
        c := sid.SubAuthority[0];
        case sid.IdentifierAuthority[5] of
          1:
            if c = 0 then
              result := wksWorld; // S-1-1-0
          2:
            if c in [0 .. 1] then // S-1-2-x
              result := TWellKnownSid(ord(wksLocal) + c);
          3:
            if c in [0 .. 4] then // S-1-3-x
              result := TWellKnownSid(ord(wksCreatorOwner) + c);
          5:
            case c of // S-1-5-x
              1 .. 4:
                result := TWellKnownSid((ord(wksDialup) - 1) + c);
              6 .. 15:
                result := TWellKnownSid((ord(wksService) - 6) + c);
              17 .. 20:
                result := TWellKnownSid((ord(wksIisUser) - 17) + c);
              32:
                result := wksBuiltinDomain;
              33:
                result := wksBuiltinWriteRestrictedCode;
              113 .. 114:
                result := TWellKnownSid(integer(ord(wksLocalAccount) - 113) + c);
            end;
          16:
            begin // S-1-16-x
              c := WordScanIndex(@INTEGRITY_SID, length(INTEGRITY_SID), c);
              if c >= 0 then
                result := TWellKnownSid(ord(wksIntegrityUntrusted) + c);
            end;
          18:
            if c in [1 .. 6] then // S-1-18-x
              result :=
                TWellKnownSid((ord(wksAuthenticationAuthorityAsserted) - 1) + c);
        end;
      end;
    2:
      begin
        c := sid.SubAuthority[1];
        case sid.IdentifierAuthority[5] of
          5:
            case sid.SubAuthority[0] of
              32: // S-1-5-32-544
                case c of
                  544 .. 562:
                    result := TWellKnownSid(ord(wksBuiltinAdministrators) + c - 544);
                  568 .. 583:
                    result := TWellKnownSid(ord(wksBuiltinIUsers) + c - 568);
                end;
              64: // S-1-5-64-10
                case c of
                  10:
                    result := wksNtlmAuthentication;
                  14:
                    result := wksSChannelAuthentication;
                  21:
                    result := wksDigestAuthentication;
                end;
            end;
          15:
            case sid.SubAuthority[0] of
              2:
                if c in [1 .. 2] then // S-1-15-2-x
                  result := TWellKnownSid(ord(pred(wksBuiltinAnyPackage)) + c);
              3:
                if c in [1 .. 12] then // S-1-15-3-x
                  result := TWellKnownSid(ord(pred(wksCapabilityInternetClient)) + c);
            end;
        end;
      end;
    6:
      case sid.SubAuthority[0] of
        84:
          if (sid.SubAuthority[1] = 0) and
             (sid.SubAuthority[2] = 0) and
             (sid.SubAuthority[3] = 0) and
             (sid.SubAuthority[4] = 0) and
             (sid.SubAuthority[5] = 0) then
           result := wksBuiltinUserModeDriver; // S-1-5-84-0-0-0-0-0
      end;
  end;
end;

function SidToKnown(const text: RawUtf8): TWellKnownSid;
var
  sid: TSid;
  p: PUtf8Char;
begin
  p := pointer(text);
  if TextToSid(p, sid) and
     (p^ = #0) then
    result := SidToKnown(@sid)
  else
    result := wksNull;
end;

function SidToKnownGroups(const sids: PSids): TWellKnownSids;
var
  k: TWellKnownSid;
  i: PtrInt;
begin
  result := [];
  for i := 0 to length(sids) - 1 do
  begin
    k := SidToKnown(sids[i]);
    if k <> wksNull then
      include(result, k);
  end;
end;

function KnownSidToText(wkr: TWellKnownRid; const Domain: RawUtf8): RawUtf8;
begin
  SidToText(pointer(KnownRawSid(wkr, Domain)), result);
end;

function KnownRawSid(wkr: TWellKnownRid; const Domain: RawUtf8): RawSid;
begin
  if TryDomainTextToSid(Domain, result) then
    PSid(result)^.SubAuthority[4] := WKR_RID[wkr];
end;

procedure KnownRidSid(wkr: TWellKnownRid; dom: PSid; var result: TSid);
begin
  MoveFast(dom^, result, SID_MINLEN + 4 * 4); // copy domain fields
  result.SubAuthorityCount := 5; // if dom was a pure domain SID, not a RID
  result.SubAuthority[4] := WKR_RID[wkr]; // append the RID
end;

procedure KnownRidSid(wkr: TWellKnownRid; dom: PSid; var result: RawSid);
begin
  FastNewRawByteString(RawByteString(result), SID_MINLEN + 5 * 4);
  KnownRidSid(wkr, dom, PSid(result)^);
end;

function ToText(w: TWellKnownSid): PShortString;
begin
  result := GetEnumNameRtti(TypeInfo(TWellKnownSid), ord(w));
end;

function ToText(w: TWellKnownRid): PShortString;
begin
  result := GetEnumNameRtti(TypeInfo(TWellKnownRid), ord(w));
end;


{ ****************** Security Descriptor Self-Relative Binary Structures }

function BinToSecAcl(p: PByteArray; offset: cardinal; var res: TSecAcl): boolean;
var
  hdr: PRawAcl;
  ace: PRawAce;
  max: pointer;
  a: ^TSecAce;
  i: integer;
begin
  result := offset = 0;
  if result then
    exit; // no DACL/SACL
  hdr := @p[offset];
  if (hdr^.Sbz1 <> 0) or
     not (hdr^.AclRevision in [2, 3, 4]) then // rev3 do exist in the wild!
    exit;
  if hdr^.AceCount <> 0 then
  begin
    max := @p[offset + hdr^.AclSize];
    SetLength(res, hdr^.AceCount);
    a := pointer(res);
    ace := @p[offset + SizeOf(hdr^)];
    for i := 1 to hdr^.AceCount do
    begin
      if not a^.FromBinary(pointer(ace), max) then
        exit;
      inc(PByte(ace), ace^.AceSize);
      inc(a);
    end;
  end;
  result := true;
end;

const
  // TRawAcl.AclRevision should be ACL_REVISION, unless the ACL contains an
  // object-specific ACE, in which case this value must be ACL_REVISION_DS
  ACL_REVISION    = 2;
  ACL_REVISION_DS = 4;
  // see https://learn.microsoft.com/en-us/windows/win32/api/winnt/ns-winnt-acl
  satRevisionNew = satObject + satConditional + [satMandatoryLabel];

function SecAclToBin(p: PAnsiChar; const acl: TSecAcl): PtrInt;
var
  hdr: PRawAcl;
  a: ^TSecAce;
  i, len: PtrInt;
  types: TSecAceTypes;
begin
  result := 0;
  if acl = nil then
    exit;
  hdr := pointer(p); // can be called with p=nil just to compute the length
  result := SizeOf(hdr^);
  if hdr <> nil then // need to write ACL header
    inc(p, result);
  types := [];
  a := pointer(acl);
  for i := 1 to length(acl) do
  begin
    include(types, a^.AceType);
    len := a^.ToBinary(p);
    inc(result, len);
    if hdr <> nil then
      inc(p, len);
    inc(a);
  end;
  if hdr = nil then
    exit;
  if types * satRevisionNew <> [] then
    hdr^.AclRevision := ACL_REVISION_DS
  else
    hdr^.AclRevision := ACL_REVISION; // Win2K-compatible basic ACEs
  hdr^.Sbz1 := 0;
  hdr^.AceCount := length(acl);
  hdr^.Sbz2 := 0;
  hdr^.AclSize := result;
end;

function SecAclToBinary(const acl: TSecAcl): RawByteString;
begin
  SecAclToBin(FastNewRawByteString(result, SecAclToBin({dest=}nil, acl)), acl);
end;

function AclReplaceDomainRaw(old, new: PSid; maxRid: cardinal;
  var acl: TSecAcl): integer;
var
  a: ^TSecAce;
  i: PtrInt;
begin
  result := 0;
  if acl = nil then
    exit;
  a := pointer(acl);
  for i := 1 to length(acl) do
  begin
    inc(result, a^.ReplaceDomainRaw(old, new, maxRid));
    inc(a);
  end;
end;

function AclReplaceAny(const OldSid, NewSid: RawSidDynArray;
  var acl: TSecAcl): integer;
var
  a: ^TSecAce;
  i: PtrInt;
begin
  result := 0;
  if acl = nil then
    exit;
  a := pointer(acl);
  for i := 1 to length(acl) do
  begin
    inc(result, a^.ReplaceAnySid(OldSid, NewSid));
    inc(a);
  end;
end;


{ ****************** Active Directory Definitions }

function ToText(a: TAdsKnownAttribute): PShortString;
begin
  result := GetEnumNameRtti(TypeInfo(TAdsKnownAttribute), ord(a));
end;

function UuidToKnownAttribute(const u: TGuid): TAdsKnownAttribute;
begin
  result := TAdsKnownAttribute(FastFindBinarySorted( // branchless O(log(n))
    @ATTR_UUID[succ(kaNull)], @u, SizeOf(u), length(ATTR_UUID) - 2) + 1);
end;

procedure AppendShortKnownUuid(const u: TGuid; var s: ShortString);
var
  a: TAdsKnownAttribute;
begin
  a := UuidToKnownAttribute(u); // fast branchless O(log(n)) binary search
  if a = kaNull then
    AppendShortUuid(u, s) // append as regular UUID hexadecimal text
  else
    AppendShortAnsi7String(ATTR_TXT[a], s); // append the Ldap-Display-Name
end;

procedure ObjectUuidToText({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif}
  guid: TGuid; uuid: TAppendShortUuid; var Text: RawUtf8);
var
  s: ShortString;
begin
  s[0] := #0;
  if not Assigned(@uuid) then
    uuid := @AppendShortUuid; // default append as UUID hexadecimal text
  uuid(guid, s);
  ShortStringToAnsi7String(s, Text);
end;

function TextToKnownAttribute(p: PUtf8Char; len: TStrLen): TAdsKnownAttribute;
begin
  if len < 4 then
    result := kaNull
  else
    result := TAdsKnownAttribute(FindNonVoidRawUtf8I( // brute force search
      @ATTR_TXT[succ(kaNull)], p, len, length(ATTR_TXT) - 1) + 1);
end;

function ShortToKnownUuid(const text: ShortString; out uuid: TGuid): boolean;
var
  a: TAdsKnownAttribute;
begin
  result := false;
  if text[0] = #36 then
    // decode '3F2504E0-4F89-11D3-9A0C-0305E82C3301' standard encoding
    result := ShortToUuid(text, uuid) // using the RTL or mormot.core.text
  else
  begin
    // case-insensitive ATTR_TXT[] text search
    a := TextToKnownAttribute(@text[1], ord(text[0]));
    if a = kaNull then
      exit;
    uuid := ATTR_UUID[a];
    result := true;
  end;
end;

const
  OID_CERT: array[0 .. 14] of RawUtf8 = (
    '1.2.840.113549.1.1.4',   // Md5Rsa
    '1.2.840.113549.1.1.5',   // Sha1Rsa
    '1.2.840.113549.1.1.11',  // Sha256Rsa
    '1.2.840.113549.1.1.12',  // Sha384Rsa
    '1.2.840.113549.1.1.13',  // Sha512Rsa
    '1.2.840.113549.1.1.14',  // Sha224Rsa
    '2.16.840.1.101.3.4.2.1', // Sha256RsaPss
    '2.16.840.1.101.3.4.2.2', // Sha384RsaPss
    '2.16.840.1.101.3.4.2.3', // Sha512RsaPss
    '1.2.840.10045.4.1',      // Sha1Ecc
    '1.2.840.10045.4.3.1',    // Sha224Ecc
    '1.2.840.10045.4.3.2',    // Sha256Ecc
    '1.2.840.10045.4.3.3',    // Sha384Ecc
    '1.2.840.10045.4.3.4',    // Sha512Ecc
    '1.3.101.112');           // Sha512EdDSA
  OID_CERT_NAME: array[-1 .. high(OID_CERT)] of RawUtf8 = (
    '',
    'md5RSA',        // Md5Rsa
    'sha1RSA',       // Sha1Rsa
    'sha256RSA',     // Sha256Rsa
    'sha384RSA',     // Sha384Rsa
    'sha512RSA',     // Sha512Rsa
    'sha224RSA',     // Sha224Rsa
    'sha256PSS',     // Sha256RsaPss
    'sha384PSS',     // Sha384RsaPss
    'sha512PSS',     // Sha512RsaPss
    'sha1ECC',       // Sha1Ecc
    'sha224ECC',     // Sha224Ecc
    'sha256ECC',     // Sha256Ecc
    'sha384ECC',     // Sha384Ecc
    'sha512ECC',     // Sha512Ecc
    'sha512EDDSA');  // Sha512EdDSA
  OID_CERT_HASH: array[-1 .. high(OID_CERT)] of RawUtf8 = (
    '',
    'MD5',           // Md5Rsa
    'SHA1',          // Sha1Rsa
    'SHA256',        // Sha256Rsa
    'SHA384',        // Sha384Rsa
    'SHA512',        // Sha512Rsa
    'SHA224',        // Sha224Rsa
    'SHA256',        // Sha256RsaPss
    'SHA384',        // Sha384RsaPss
    'SHA512',        // Sha512RsaPss
    'SHA1',          // Sha1Ecc
    'SHA224',        // Sha224Ecc
    'SHA256',        // Sha256Ecc
    'SHA384',        // Sha384Ecc
    'SHA512',        // Sha512Ecc
    'SHA512');       // Sha512EdDSA

function CertAlgoIndex(const OID: RawUtf8): PtrInt;
begin
  if OID = '' then
    result := -1
  else
    result := FindNonVoidRawUtf8(@OID_CERT, pointer(OID), length(OID), length(OID_CERT));
end;

function CertAlgoName(const OID: RawUtf8): RawUtf8;
begin
  result := OID_CERT_NAME[CertAlgoIndex(OID)];
end;

function CertAlgoHash(const OID: RawUtf8): RawUtf8;
begin
  result := OID_CERT_HASH[CertAlgoIndex(OID)];
end;


{ ****************** Security Descriptor Definition Language (SDDL) }

const
  // defined as a packed array of chars for fast SSE2 brute force search
  SID_SDDL: array[1 .. (high(SDDL_WKS) + high(SDDL_WKR)) * 2] of AnsiChar =
    // TWellKnownSid in SDDL_WKS[] order
    'WDCOCGOWLWMEMPHISISSNUIUSUANEDPSAURCSYLSNSBABUBGPUAOSOPOBORERURDNOMULU'+
    'ISCYERCDRAESMSHAAARMWRUDAC'+
    // TWellKnownRid in SDDL_WKR[] order
    'ROLALGDADUDGDCDDCASAEAPACNAPKAEKRSHO';
var
  OsSecSafe: TLightLock; // global lock shared by this unit
  SDDL_WKS_INDEX: array[TWellKnownSid] of byte; // into 1..48
  SDDL_WKR_INDEX: array[TWellKnownRid] of byte; // into 49..66
  SID_SDDLW: TByteToWord absolute SID_SDDL;

procedure SddlInitialize;
var
  wks: TWellKnownSid;
  wkr: TWellKnownRid;
  sam: TSecAccess;
  i: PtrInt;
begin
  OsSecSafe.Lock;
  try
    if SddlInitialized then
      exit;
    for wks := succ(low(wks)) to high(wks) do
      ComputeKnownSid(wks);
    for i := low(SDDL_WKS) to high(SDDL_WKS) do
    begin
      wks := SDDL_WKS[i];
      include(wksWithSddl, wks);
      SDDL_WKS_INDEX[wks] := i;
    end;
    for i := low(SDDL_WKR) to high(SDDL_WKR) do
    begin
      wkr := SDDL_WKR[i];
      include(wkrWithSddl, wkr);
      SDDL_WKR_INDEX[wkr] := i + high(SDDL_WKS);
    end;
    for i := low(SDDL_OPER) to high(SDDL_OPER) do
      SDDL_OPER_INDEX[SDDL_OPER[i]] := i;
    for sam := low(sam) to high(sam) do
      if SAM_SDDL[sam][0] <> #0  then
        include(samWithSddl, sam);
    SddlInitialized := true; // should be last
  finally
    OsSecSafe.UnLock;
  end;
end;

function KnownSidToSddl(wks: TWellKnownSid): RawUtf8;
var
  i: PtrInt;
begin
  if not SddlInitialized then
    SddlInitialize;
  FastAssignNew(result);
  i := SDDL_WKS_INDEX[wks];
  if i <> 0 then
    FastSetString(result, @SID_SDDLW[i - 1], 2);
end;

function KnownRidToSddl(wkr: TWellKnownRid): RawUtf8;
var
  i: PtrInt;
begin
  if not SddlInitialized then
    SddlInitialize;
  FastAssignNew(result);
  i := SDDL_WKR_INDEX[wkr];
  if i <> 0 then
    FastSetString(result, @SID_SDDLW[i - 1], 2);
end;

function SddlToKnownSid(const sddl: RawUtf8; out wks: TWellKnownSid): boolean;
var
  i: PtrInt;
begin
  result := false;
  if length(sddl) <> 2 then
    exit;
  i := WordScanIndex(@SID_SDDLW, high(SDDL_WKS), PWord(sddl)^);
  if i < 0 then
    exit;
  wks := SDDL_WKS[i + 1];
  result := true;
end;

function SddlToKnownRid(const sddl: RawUtf8; out wkr: TWellKnownRid): boolean;
var
  i: PtrInt;
begin
  result := false;
  if length(sddl) <> 2 then
    exit;
  i := WordScanIndex(@SID_SDDLW[high(SDDL_WKS)], high(SDDL_WKR), PWord(sddl)^);
  if i < 0 then
    exit;
  wkr := SDDL_WKR[i + 1];
  result := true;
end;

function SddlNextSid(var p: PUtf8Char; var sid: RawSid; dom: PSid): boolean;
var
  tmp: TSid;
begin
  result := SddlNextSid(p, tmp, dom);
  if result then
    ToRawSid(@tmp, sid);
end;

function SddlNextSid(var p: PUtf8Char; out sid: TSid; dom: PSid): boolean;
var
  i: PtrInt;
begin
  while p^ = ' ' do
    inc(p);
  if PCardinal(p)^ = SID_REV32 then
  begin
    result := TextToSid(p, sid); // parse e.g. S-1-5-32-544
    while p^ = ' ' do
      inc(p);
    exit;
  end;
  result := false;
  if not (p^ in ['A' .. 'Z']) then
    exit;
  i := WordScanIndex(@SID_SDDL, SizeOf(SID_SDDL) shr 1, PWord(p)^);
  if i < 0 then
    exit
  else if i < high(SDDL_WKS) then
    KnownRawSid(SDDL_WKS[i + 1], sid)
  else if dom = nil then
    exit // no RID support
  else
    KnownRidSid(SDDL_WKR[i - pred(high(SDDL_WKS))], dom, sid);
  inc(p, 2);
  while p^ = ' ' do
    inc(p);
  result := true;
end;

procedure SddlAppendSid(var s: ShortString; sid, dom: PSid);
var
  k: TWellKnownSid;
  i: PtrInt;
begin
  if sid = nil then
    exit;
  if not SddlInitialized then
    SddlInitialize;
  k := SidToKnown(sid);
  i := SDDL_WKS_INDEX[k];
  if i <> 0 then
  begin
    AppendShortTwoCharsSafe(SID_SDDLW[i - 1], s); // e.g. WD SY
    exit;
  end
  else if (k = wksNull) and
          (dom <> nil) and
          SidSameDomain(sid, dom) and
          (sid^.SubAuthority[4] <= WKR_RID_MAX) then
  begin
    i := WordScanIndex(@WKR_RID, length(WKR_RID), sid^.SubAuthority[4]);
    if i >= 0 then
    begin
      i := SDDL_WKR_INDEX[TWellKnownRid(i)];
      if i <> 0 then
      begin
        AppendShortTwoCharsSafe(SID_SDDLW[i - 1], s); // e.g. DA DU
        exit;
      end;
    end
  end;
  SidAppendShort(sid, s); // if not known, append as 'S-1-x....' standard text
end;

function SddlNextPart(var p: PUtf8Char; out u: ShortString): boolean;
var
  s: PUtf8Char;
begin
  s := p;
  while s^ = ' ' do
    inc(s);
  p := s;
  while not (s^ in [#0, ' ', ';', ')']) do
    inc(s);
  SetString(u, p, s - p);
  while s^ = ' ' do
    inc(s);
  result := s^ = ';';
  p := s;
end;

function SddlNextTwo(var p: PUtf8Char; u: PAnsiChar): boolean;
var
  s: PUtf8Char;
begin
  result := false;
  s := p;
  while s^ = ' ' do
    inc(s);
  if not (s[0] in ['A' .. 'Z']) or
     not (s[1] in ['A' .. 'Z']) then
    exit;
  u[0] := #2;
  PWord(@u[1])^ := PWord(s)^;
  inc(s, 2);
  while s^ = ' ' do
    inc(s);
  p := s;
  result := true;
end;

function SddlNextUuid(var p: PUtf8Char; read: TShortToUuid; out uuid: TGuid): boolean;
var
  u: ShortString;
begin
  result := SddlNextPart(p, u) and
            ((u[0] = #0) or
             read(u, uuid)); // use RTL or mormot.core.text
  repeat
    inc(p);
  until p^ <> ' ';
end;

function SddlNext0xInteger(var p: PUtf8Char; out c: integer): boolean;
begin
  c := ParseHex0x(PAnsiChar(p)); // p^ is '0x####'
  repeat
    inc(p);
  until p^ in [#0, ';'];
  result := c <> 0;
end;

function SddlNextMask(var p: PUtf8Char; var mask: TSecAccessMask): boolean;
var
  r: TSecAccessRight;
  a: TSecAccess;
  m: integer absolute mask;
  one: integer;
  u: TShort3;
begin
  result := false;
  m := 0;
  if p = nil then
    exit;
  while p^ = ' ' do
    inc(p);
  while not (p^ in [#0, ';']) do
  begin
    if PWord(p)^ = ord('0') + ord('x') shl 8 then
      if SddlNext0xInteger(p, m) then
        break // we got the mask as a 32-bit hexadecimal value
      else
        exit;
    if not SddlNextTwo(p, @u) then
      exit;
    one := 0;
    for r := low(r) to high(r) do
      if SAR_SDDL[r] = u then
      begin
        one := SAR_MASK[r];
        break;
      end;
    if one = 0 then
      for a := low(a) to high(a) do
        if SAM_SDDL[a] = u then
        begin
          one := 1 shl ord(a);
          break;
        end;
    if one = 0 then
      exit; // unrecognized
    m := m or one;
  end;
  result := m <> 0;
end;

procedure SddlAppendMask(var s: ShortString; mask: TSecAccessMask);
var
  a: TSecAccess;
  i: PtrInt;
begin
  if cardinal(mask) = 0 then
    exit;
  if not SddlInitialized then
    SddlInitialize;
  i := IntegerScanIndex(@SAR_MASK, length(SAR_MASK), cardinal(mask));
  if i >= 0 then
    AppendShortTwoCharsSafe(PWord(@SAR_SDDL[TSecAccessRight(i)][1])^, s)
  else if mask - samWithSddl <> [] then
  begin
    AppendShortTwoCharsSafe(ord('0') + ord('x') shl 8, s);  // missing token
    AppendShortIntHex(cardinal(mask), s); // stored as @x##### hexadecimal
  end
  else
    for a := low(a) to high(a) do
      if a in mask then // store as SDDL pairs
        AppendShortTwoCharsSafe(PWord(@SAM_SDDL[a][1])^, s);
end;

function SddlNextOpaque(var p: PUtf8Char; var ace: TSecAce): TAceTextParse;
var
  s: PUtf8Char;
  parent: integer;
  tree: TAceTextTree;
begin
  ace.Opaque := '';
  if p <> nil then
    while p^ = ' ' do
      inc(p);
  s := p;
  if s <> nil then
  begin
    parent := 0;
    if (ace.AceType in satConditional) and
       (s^ = '(') then // conditional ACE expression
    begin
      result := atpMissingFinal;
      repeat
        case s^ of
          #0:
            exit; // premature end
          '(':
            inc(parent); // count nested parenthesis
          '"':
            repeat
              inc(s);
              if s^ = #0 then
                exit;
            until s^ = '"'; // ignore any ( ) within "unicode" blocks
          ')':
            if parent = 0 then
              break // ending ACE parenthesis
            else
              dec(parent);
        end;
        inc(s);
      until false;
      tree.Storage := p;
      tree.StorageSize := s - p;
      if tree.FromText = atpSuccess then
        ace.Opaque := tree.ToBinary;
      if ace.Opaque = '' then
      begin
        result := tree.Error; // return the detailed parsing error
        exit;
      end;
    end
    else // fallback to hexadecimal output
    begin
      while not (s^ in [#0, ')']) do // retrieve everything until ending ')'
        inc(s);
      FastNewRawByteString(ace.Opaque, (s - p) shr 1);
      result := atpInvalidContent;
      if ParseHex(PAnsiChar(p),
           pointer(ace.Opaque), length(ace.Opaque)) <> PAnsiChar(s) then
        exit;
    end;
  end;
  p := s;
  result := atpSuccess;
end;

procedure SddlAppendOpaque(var s: TSynTempAdder; const ace: TSecAce; dom: PSid);
var
  tree: TAceBinaryTree;
  tmp: ShortString absolute tree;
begin
  if ace.Opaque <> '' then
    if (ace.AceType in satConditional) and
       tree.FromBinary(ace.Opaque) then
      // append conditional ACE expression using recursive SDDL generation
      s.Add(tree.ToText(dom))
    else
    begin
      // fallback to hexadecimal (not standard, but good enough for display)
      tmp[0] := #0;
      AppendShortHex(pointer(ace.Opaque), length(ace.Opaque), tmp);
      s.AddShort(tmp);
    end;
end;

procedure SddlOperandToText(v: PRawAceOperand; dom: PSid; out u: RawUtf8);
var
  s: ShortString;
begin
  s[0] := #0;
  if SddlAppendOperand(s, v, dom) then
    FastSetString(u, @s[1], ord(s[0]));
end;

procedure SddlUnaryToText(tok: TSecConditionalToken; var l, u: RawUtf8);
var
  op: PRawUtf8;
begin
  if not SddlInitialized then
    SddlInitialize;
  op := @SDDL_OPER_TXT[SDDL_OPER_INDEX[tok]];
  if tok = sctNot then
    // inner parenth for '!(..)'
    Join([op^, '(', l, ')'], u)
  else
    // e.g. '(Member_of{SID(BA)})'
    Join(['(', op^, l, ')'], u);
  FastAssignNew(l); // release param
end;

procedure SddlBinaryToText(tok: TSecConditionalToken; var l, r, u: RawUtf8);
var
  op: PRawUtf8;
begin
  if not SddlInitialized then
    SddlInitialize;
  op := @SDDL_OPER_TXT[SDDL_OPER_INDEX[tok]];
  if tok in [sctContains, sctAnyOf, sctNotContains, sctNotAnyOf] then
    if (r <> '') and
       (r[1] <> '{') then
      // e.g. '(@User.Project Any_of @Resource.Project)'
      Join(['(', l, ' ', op^, ' ', r, ')'], u)
    else
      // e.g. '(@Resource.dept Any_of{"Sales","HR"})'
      Join(['(', l, ' ', op^, r, ')'], u)
  else
    // e.g. '(Title=="VP")'
    Join(['(', l, op^, r, ')'], u);
  FastAssignNew(l); // release params
  FastAssignNew(r);
end;

function SddlAppendOperand(var s: ShortString; v: PRawAceOperand; dom: PSid): boolean;
var
  utf8: ShortString;
  c: PRawAceOperand;
  singleComposite: boolean;
  i, comp, clen: PtrUInt;
begin
  result := true;
  case v^.Token of
    sctInt8,
    sctInt16,
    sctInt32,
    sctInt64:
      if v^.Int.Base <> scbDecimal then // scbOctal does fallback to hexa
      begin
        AppendShortTwoCharsSafe(ord('0') + ord('x') shl 8, s);
        AppendShortIntHex(v^.Int.Value, s);
      end
      else if v^.Int.Sign = scsNegative then
        AppendShortInt64(v^.Int.Value, s)
      else
        AppendShortQWord(v^.Int.Value, s);
    sctUnicode:
      begin
        AppendShortCharSafe('"', s);
        Unicode_WideToShort(@v^.Unicode, v^.UnicodeBytes shr 1, CP_UTF8, utf8);
        if ord(s[0]) + ord(utf8[0]) > 250 then
          result := false // we don't like to be truncated
        else
          AppendShort(utf8, s);
        AppendShortCharSafe('"', s);
      end;
    sctLocalAttribute,
    sctUserAttribute,
    sctResourceAttribute,
    sctDeviceAttribute:
      begin
        AppendShort(ATTR_SDDL[v^.Token], s);
        Unicode_WideToShort(@v^.Unicode, v^.UnicodeBytes shr 1, CP_UTF8, utf8);
        for i := 1 to ord(utf8[0]) do
          if ord(s[0]) > 250 then
            result := false
          else if PosExChar(utf8[i], '!"&()<=>|%') <> 0 then  // see attr-char2
          begin
            AppendShort('%00', s); // needs escape
            AppendShortByteHex(ord(utf8[i]), s);
          end
          else
            AppendShortChar(utf8[i], @s);
      end;
    sctOctetString:
      begin
        AppendShortCharSafe('#', s);
        if ord(s[0]) + v^.OctetBytes shl 1 > 250 then
          result := false // we don't like to be truncated
        else
          AppendShortHex(@v^.Octet, v^.OctetBytes, s);
      end;
    sctComposite: // e.g. '{"Sales","HR"}'
      begin
        result := false;
        comp := v^.CompositeBytes;
        if comp = 0 then
          exit; // should not be void
        c := @v.Composite;
        singleComposite := comp = AceTokenLength(c);
        if singleComposite then
          if c^.Token = sctSid then
            // e.g. '(Member_of{SID(BA)}))'
            singleComposite := false
          else
            // e.g. '(@User.Project Any_of 1)'
            AppendShortCharSafe(' ', s);
        if not singleComposite then
          AppendShortCharSafe('{', s);
        repeat
          clen := AceTokenLength(c);
          if clen > comp then
            exit; // avoid buffer overflow
          if (c^.Token in sctAttribute) or
             not SddlAppendOperand(s, c, dom) then
            exit; // unsupported or truncated/overflow content
          dec(comp, clen);
          if comp = 0 then
            break;
          inc(PByte(c), clen);
          AppendShortCharSafe(',', s);
        until false;
        if not singleComposite then
          AppendShortCharSafe('}', s);
        result := true;
      end;
    sctSid:
      if PtrInt(v^.SidBytes) >= SidLength(@v^.Sid) then
      begin
        AppendShort('SID(', s);
        SddlAppendSid(s, @v^.Sid, dom);
        AppendShortCharSafe(')', s);
      end
      else
        exit; // should not be void
  else
    result := false; // unsupported content
  end;
end;

function SddlNextOperand(var p: PUtf8Char): TSecConditionalToken;
var
  s: PUtf8Char;
  i: PtrInt;
  sct: TSecConditionalToken;
begin
  result := sctPadding; // unknown
  s := p;
  case ord(s^) of // use ord() to circumvent Delphi XE2 compiler issue
    0:
      result := sctInternalFinal;
    ord('-'), ord('0') .. ord('9'):
      begin
        repeat
          inc(s);
        until not (s^ in ['0' .. '9']);
        result := sctInt64;
      end;
    ord('"'):
      begin
        repeat
          inc(s);
          if s^ = #0 then
            exit;
        until s^ = '"'; // nested double quotes support is not needed
        inc(s);
        result := sctUnicode;
      end;
    ord('#'):
      begin
        repeat
          inc(s);
        until not (s^ in ['#', '0' .. '9', 'A' .. 'Z', 'a' .. 'z']);
        result := sctOctetString;
      end;
    ord('{'):
       begin
         repeat
           inc(s);
           if s^ = #0 then
             exit;
         until s^ = '}';
         inc(s);
         result := sctComposite;
       end;
    ord('='):
      begin
        if s[1] <> '=' then
          exit;
        inc(s, 2);
        result := sctEqual;
      end;
    ord('!'):
      if s[1] = '=' then
      begin
        inc(s, 2);
        result := sctNotEqual;
      end
      else
      begin
        inc(s);
        result := sctNot;
      end;
    ord('<'):
      if s[1] = '=' then
      begin
        inc(s, 2);
        result := sctLessThanOrEqual;
      end
      else
      begin
        inc(s);
        result := sctLessThan;
      end;
    ord('>'):
      if s[1] = '=' then
      begin
        inc(s, 2);
        result := sctGreaterThanOrEqual;
      end
      else
      begin
        inc(s);
        result := sctGreaterThan;
      end;
    ord('A') .. ord('Z'),
    ord('a') .. ord('z'),
    $80 .. $ff: // allow any UTF-8 identifier without any decoding
      begin
        if not SddlInitialized then
          SddlInitialize;
        result := sctLocalAttribute;
        repeat
          inc(s);
        until s^ in SDDL_END_IDENT;
        case p^ of
          'A', 'C', 'D', 'E', 'M', 'N', 'a', 'c', 'd', 'e', 'm', 'n':
            for i := SDDL_OPER_INDEX[sctContains] to
                     SDDL_OPER_INDEX[sctNotDeviceMemberOfAny] do
              if PropNameEquals(SDDL_OPER_TXT[i], PAnsiChar(p), s - p) then
              begin
                result := SDDL_OPER[i];
                break;
              end;
          'S', 's': // e.g. 'SID(BA)'
            if PCardinal(p)^ and $ffdfdfdf =
                 ord('S') + ord('I') shl 8 + ord('D') shl 16 + ord('(') shl 24 then
            begin
              repeat
                inc(s);
                if s^ = #0 then
                  exit;
              until s^ = ')';
              inc(s);
              result := sctSid;
            end;
        end;
      end;
    ord('&'):
      begin
        if s[1] <> '&' then
          exit;
        inc(s, 2);
        result := sctAnd;
      end;
    ord('|'):
      begin
        if s[1] <> '|' then
          exit;
        inc(s, 2);
        result := sctOr;
      end;
    ord('@'):
      begin
        repeat
          inc(s);
          if s^ = #0 then
            exit;
        until s^ = '.';
        inc(s);
        for sct := sctUserAttribute to sctDeviceAttribute do
          if PropNameEquals(@ATTR_SDDL[sct], PAnsiChar(p), s - p) then
          begin
            result := sct;
            break;
          end;
        if result = sctPadding then
          exit; // unknown @Reference
        p := s;
        while not (s^ in SDDL_END_IDENT) do
          inc(s);
        if s = p then
          exit; // no attribute name
      end;
    // for internal SDDL text parsing use only
    ord('('):
      begin
        inc(s);
        result := sctInternalParenthOpen;
      end;
    ord(')'):
      begin
        inc(s);
        result := sctInternalParenthClose;
      end;
  end;
  p := s;
end;


{ ****************** Access Control List (DACL/SACL) Definitions }

{ TSecAce }

procedure TSecAce.Clear;
begin
  Finalize(self);
  FillCharFast(self, SizeOf(self), 0);
end;

function TSecAce.IsEqual(const ace: TSecAce): boolean;
begin
  result := (AceType = ace.AceType) and
            (RawType = ace.RawType) and
            (Flags = ace.Flags) and
            (Mask = ace.Mask) and
            (Sid = ace.Sid) and
            (Opaque = ace.Opaque) and
            IsEqualGuid(ObjectType, ace.ObjectType) and
            IsEqualGuid(InheritedObjectType, ace.InheritedObjectType);
end;

function TSecAce.SidText(dom: PSid): RawUtf8;
var
  s: ShortString;
begin
  s[0] := #0;
  SddlAppendSid(s, pointer(Sid), dom);
  ShortStringToAnsi7String(s, result);
end;

function TSecAce.SidParse(const sidSddl: RawUtf8; dom: PSid): boolean;
var
  p: PUtf8Char;
begin
  p := pointer(sidSddl);
  result := SddlNextSid(p, Sid, dom);
end;

function TSecAce.MaskText: RawUtf8;
var
  s: ShortString;
begin
  s[0] := #0;
  SddlAppendMask(s, Mask);
  ShortStringToAnsi7String(s, result);
end;

function TSecAce.MaskParse(const maskSddl: RawUtf8): boolean;
var
  p: PUtf8Char;
begin
  p := pointer(maskSddl);
  result := SddlNextMask(p, Mask);
end;

function TSecAce.ObjectText(uuid: TAppendShortUuid): RawUtf8;
begin
  ObjectUuidToText(ObjectType, uuid, result);
end;

function TSecAce.InheritedText(uuid: TAppendShortUuid): RawUtf8;
begin
  ObjectUuidToText(InheritedObjectType, uuid, result);
end;

function TSecAce.FlagsText: RawUtf8;
var
  f: TSecAceFlag;
  s: ShortString;
begin
  s[0] := #0;
  if Flags <> [] then
    for f := low(f) to high(f) do
      if f in Flags then
        AppendShort(SAF_SDDL[f], s);
  ShortStringToAnsi7String(s, result);
end;

function TSecAce.ConditionalExpression(dom: PSid): RawUtf8;
var
  tmp: TSynTempAdder;
begin
  tmp.Init;
  SddlAppendOpaque(tmp, self, dom);
  tmp.Done(result);
end;

function TSecAce.ConditionalExpressionParse(
  const condExp: RawUtf8; dom: PSid): TAceTextParse;
var
  p: PUtf8Char;
begin
  p := pointer(condExp);
  result := SddlNextOpaque(p, self);
end;

function TSecAce.ReplaceDomainRaw(old, new: PSid; maxRid: cardinal): integer;
begin
  result := SidReplaceDomain(old, new, maxRid, Sid);
  if (Opaque <> '') and
     (PCardinal(Opaque)^ = ACE_CONDITION_SIGNATURE) then
    inc(result, AceReplaceDomain(old, new, maxRid, Opaque));
end;

function TSecAce.ReplaceAnySid(const OldSid, NewSid: RawSidDynArray): integer;
begin
  result := SidReplaceAny(OldSid, NewSid, Sid);
  if (Opaque <> '') and
     (PCardinal(Opaque)^ = ACE_CONDITION_SIGNATURE) then
    inc(result, AceReplaceAnySid(OldSid, NewSid, Opaque));
end;

function TSecAce.Fill(sat: TSecAceType; const sidSddl, maskSddl: RawUtf8;
  dom: PSid; const condExp: RawUtf8; saf: TSecAceFlags): boolean;
begin
  Clear;
  result := false;
  if (sat = satUnknown) or
     not SidParse(sidSddl, dom) or
     not MaskParse(maskSddl) or
     (ConditionalExpressionParse(condExp) <> atpSuccess) then
    exit;
  AceType := sat;
  RawType := ord(sat) + 1;
  Flags := saf;
  result := true;
end;

procedure TSecAce.AppendAsText(var s: ShortString; var sddl: TSynTempAdder;
  dom: PSid; uuid: TAppendShortUuid);
var
  f: TSecAceFlag;
begin
  AppendShortCharSafe('(', s);
  if SAT_SDDL[AceType][0] <> #0 then
    AppendShort(SAT_SDDL[AceType], s)
  else
  begin
    AppendShortTwoCharsSafe(ord('0') + ord('x') shl 8, s);
    AppendShortIntHex(RawType, s); // fallback to lower hex - paranoid
  end;
  AppendShortCharSafe(';', s);
  if Flags <> [] then
    for f := low(f) to high(f) do
      if f in Flags then
        AppendShort(SAF_SDDL[f], s);
  AppendShortCharSafe(';', s);
  SddlAppendMask(s, Mask);
  if AceType in satObject then
  begin
    AppendShortCharSafe(';', s);
    if not IsNullGuid(ObjectType) then
      uuid(ObjectType, s); // RTL or mormot.core.text
    AppendShortCharSafe(';', s);
    if not IsNullGuid(InheritedObjectType) then
      uuid(InheritedObjectType, s);
    AppendShortCharSafe(';', s);
  end
  else
    AppendShort(';;;', s);
  SddlAppendSid(s, pointer(Sid), dom);
  if Opaque <> '' then
  begin
    AppendShortCharSafe(';', s);
    sddl.AddShort(s);
    s[0] := #0;
    SddlAppendOpaque(sddl, self, dom); // direct expression write in sddl
  end;
  AppendShortCharSafe(')', s);
  sddl.AddShort(s);
  s[0] := #0;
end;

function TSecAce.FromText(var p: PUtf8Char; dom: PSid; uuid: TShortToUuid): TAceTextParse;
var
  u: ShortString;
  t: TSecAceType;
  f: TSecAceFlag;
  i: integer;
begin
  result := atpInvalidType;
  while p^ = ' ' do
    inc(p);
  if PWord(p)^ = ord('0') + ord('x') shl 8 then // our own fallback format
    if SddlNext0xInteger(p, i) then
      RawType := i
    else
      exit
  else
  begin
    if not SddlNextPart(p, u) or
       not (u[0] in [#1, #2]) then
      exit;
    for t := succ(low(t)) to high(t) do
      if SAT_SDDL[t] = u then
      begin
        AceType := t;
        break;
      end;
    if AceType = satUnknown then
      exit;
    RawType := ord(AceType) - 1;
  end;
  if p^ <> ';' then
    exit;
  repeat
    inc(p);
  until p^ <> ' ';
  result := atpInvalidFlags;
  while p^ <> ';' do
  begin
    if not SddlNextTwo(p, @u) then
      exit;
    for f := low(f) to high(f) do
      if SAF_SDDL[f] = u then
      begin
        include(Flags, f);
        break;
      end;
  end;
  inc(p);
  result := atpInvalidMask;
  if not SddlNextMask(p, Mask) or
     (p^ <> ';') then
    exit;
  repeat
    inc(p);
  until p^ <> ' ';
  result := atpInvalidUuid;
  if not SddlNextUuid(p, uuid, ObjectType) or
     not SddlNextUuid(p, uuid, InheritedObjectType) then // satObject or nothing
    exit;
  result := atpInvalidSid;
  if not SddlNextSid(p, Sid, dom) then // entries always end with a SID/RID
    exit;
  if p^ = ';' then // optional additional/opaque parameter
  begin
    inc(p);
    result := SddlNextOpaque(p, self);
    if result <> atpSuccess then
      exit;
  end;
  result := atpMissingParenthesis;
  if p^ = ')' then // ACE should end with a parenthesis
    result := atpSuccess;
end;

function TSecAce.ToBinary(dest: PAnsiChar): PtrInt;
var
  hdr: PRawAce; // ACE binary header
  f: cardinal;
  pf: PCardinal;
begin
  hdr := pointer(dest); // can be called with dest=nil to compute the length
  inc(dest, 8); // ACE header + Mask
  if AceType in satObject then
  begin
    pf := pointer(dest);
    inc(PCardinal(dest));
    f := 0;
    if not IsNullGuid(ObjectType) then
    begin
      f := ACE_OBJECT_TYPE_PRESENT;
      if hdr <> nil then
        PGuid(dest)^ := ObjectType;
      inc(PGuid(dest));
    end;
    if not IsNullGuid(InheritedObjectType) then
    begin
      f := f or ACE_INHERITED_OBJECT_TYPE_PRESENT;
      if hdr <> nil then
        PGuid(dest)^ := InheritedObjectType;
      inc(PGuid(dest));
    end;
    if hdr <> nil then
      pf^ := f;
  end;
  if hdr <> nil then
    MoveFast(pointer(Sid)^, dest^, length(Sid));
  inc(dest, length(Sid));
  if hdr <> nil then
    MoveFast(pointer(Opaque)^, dest^, length(Opaque));
  inc(dest, length(Opaque));
  result := dest - pointer(hdr);
  if hdr = nil then
    exit; // nothing to write
  if AceType <> satUnknown then
    hdr^.AceType := ord(AceType) - 1
  else
    hdr^.AceType := RawType;
  hdr^.AceFlags := Flags;
  hdr^.AceSize := dest - pointer(hdr);
  hdr^.Mask := Mask;
end;

function TSecAce.FromBinary(p, max: PByte): boolean;
var
  ace: PRawAce;
  opaquelen, sidlen: integer;
  psid: pointer;
begin
  result := false;
  ace := pointer(p);
  if (max <> nil) and
     (PtrUInt(ace) + ace^.AceSize > PtrUInt(max)) then
    exit; // avoid buffer overflow
  RawType := ace^.AceType;
  AceType := TSecAceType(ace^.AceType + 1); // range is checked below
  Flags := ace^.AceFlags;
  Mask := ace^.Mask;
  psid := nil;
  if AceType in satCommon then
    psid := @ace^.CommonSid
  else if AceType in satObject then
  begin
    psid := @ace^.ObjectStart;
    if ace^.ObjectFlags and ACE_OBJECT_TYPE_PRESENT <> 0 then
    begin
      ObjectType := PGuid(psid)^;
      inc(PGuid(psid));
    end;
    if ace^.ObjectFlags and ACE_INHERITED_OBJECT_TYPE_PRESENT <> 0 then
    begin
      InheritedObjectType := PGuid(psid)^;
      inc(PGuid(psid));
    end;
  end
  else if AceType > high(TSecAceType) then
    AceType := satUnknown; // unsupported or out of range RawType
  if psid = nil then
    exit;
  sidlen := SidLength(psid) + (PAnsiChar(psid) - pointer(ace));
  opaquelen := integer(ace^.AceSize) - sidlen;
  if opaquelen < 0 then
    exit; // invalid SidLength()
  ToRawSid(psid, Sid);
  result := true;
  if opaquelen = 0 then
    exit;
  inc(PByte(psid), sidlen - 8);
  FastSetRawByteString(Opaque, psid, opaquelen);
end;


{ ******************* Conditional ACE Expressions SDDL and Binary Support }

function AceTokenLength(v: PRawAceOperand): PtrUInt;
begin
  case v^.Token of // literal or attribute
    sctInt8,
    sctInt16,
    sctInt32,
    sctInt64:
      result := SizeOf(v^.Token) + SizeOf(v^.Int);
    sctUnicode,     // need to append UnicodeBytes
    sctLocalAttribute,
    sctUserAttribute,
    sctResourceAttribute,
    sctDeviceAttribute,
    sctOctetString, // OctetBytes     = UnicodeBytes
    sctComposite,   // CompositeBytes = UnicodeBytes
    sctSid:         // SidBytes       = UnicodeBytes
      result := v^.UnicodeBytes + (SizeOf(v^.Token) + SizeOf(v^.UnicodeBytes));
  else
    result := SizeOf(v^.Token); // operation stored as a single token byte
  end;
end;

function AceReplaceDomain(olddom, newdom: PSid; maxRid: cardinal;
  var opaque: RawByteString): integer;
var
  v, c: PRawAceOperand;
  opaquesize, size, len, comp, clen: PtrUInt;
begin
  result := 0;
  opaquesize := length(opaque);
  size := opaquesize;
  if (size = 0) or
     (size and 3 <> 0) or
     (PCardinal(opaque)^ <> ACE_CONDITION_SIGNATURE) then
    exit;
  v := @PCardinalArray(opaque)[1];
  repeat
    len := AceTokenLength(v);
    if len > size then
      exit; // avoid buffer overflow
    case v^.Token of
      sctSid:
        if SidSameDomain(@v^.Sid, olddom) and
           (v^.Sid.SubAuthority[4] <= maxRid) then
        begin
          MoveFast(newdom^, v^.Sid, SID_DOMAINLEN); // in-place overwrite
          inc(result);
        end;
      sctComposite: // check for any nested SID
        begin
          c := @v^.Composite;
          comp := v^.CompositeBytes;
          if comp <> 0 then
            repeat
              clen := AceTokenLength(c);
              if clen > comp then
                exit;
              if (c^.Token = sctSid) and
                 SidSameDomain(@c^.Sid, olddom) and
                 (c^.Sid.SubAuthority[4] <= maxRid) then
              begin
                MoveFast(newdom^, c^.Sid, SID_DOMAINLEN); // in-place overwrite
                inc(result);
              end;
              inc(PByte(c), clen);
              dec(comp, clen);
            until comp = 0;
        end;
    end;
    inc(PByte(v), len);
    dec(size, len);
  until size = 0;
end;

function AceReplaceAnySid(const old, new: RawSidDynArray;
  var opaque: RawByteString): integer;
var
  v, c: PRawAceOperand;
  opaquesize, size, oldlen, len, comp, clen: PtrUInt;
begin
  result := 0;
  opaquesize := length(opaque);
  size := opaquesize;
  if (old = nil) or
     (size = 0) or
     (size and 3 <> 0) or
     (PCardinal(opaque)^ <> ACE_CONDITION_SIGNATURE) then
    exit;
  oldlen := length(old[0]); // all old[] should have the same length
  v := @PCardinalArray(opaque)[1];
  repeat
    len := AceTokenLength(v);
    if len > size then
      exit; // avoid buffer overflow
    case v^.Token of
      sctSid:
        if v^.SidBytes = oldlen then
          inc(result, SidReplaceAny(old, new, v^.Sid, oldlen));
      sctComposite: // check for any nested SID
        begin
          c := @v^.Composite;
          comp := v^.CompositeBytes;
          if comp <> 0 then
            repeat
              clen := AceTokenLength(c);
              if clen > comp then
                exit;
              if (c^.Token = sctSid) and
                 (c^.SidBytes = oldlen) then
                inc(result, SidReplaceAny(old, new, c^.Sid, oldlen));
              inc(PByte(c), clen);
              dec(comp, clen);
            until comp = 0;
        end;
    end;
    inc(PByte(v), len);
    dec(size, len);
  until size = 0;
end;


{ TAceBinaryTree }

function TAceBinaryTree.FromBinary(const Input: RawByteString): boolean;
var
  v: PRawAceOperand;
  position, len, stCount: PtrUInt;
  st: array[0 .. 31] of byte; // local stack of last few operands
begin
  result := false;
  Storage := pointer(Input);
  StorageSize := length(Input);
  Count := 0;
  if (Storage = nil) or
     (StorageSize and 3 <> 0) or // should be DWord-aligned
     (StorageSize >= MAX_TREE_BYTES) or
     (PCardinal(Storage)^ <> ACE_CONDITION_SIGNATURE) then
    exit;
  stCount := 0;
  position := 4; // tokens start after 'artx' header
  repeat
    v := @Storage[position];
    len := AceTokenLength(v);
    if (position + len > StorageSize) then // avoid buffer overflow
      exit;
    if v^.Token <> sctPadding then
    begin
      // parse the next non-void operand or operation
      if v^.Token in sctOperand then
      begin
        if not AddNode(position, 255, 255) then
          exit;
      end
      else if v^.Token in sctUnary then
      begin
        if stCount < 1 then
          exit;
        dec(stCount); // unstack one operand
        if not AddNode(position, st[stCount], 255) then
          exit;
      end
      else if v^.Token in sctBinary then
      begin
        if stCount < 2 then
          exit;
        dec(stCount, 2); // unstack two operands
        if not AddNode(position, st[stCount], st[stCount + 1]) then
          exit;
      end
      else
        exit; // invalid token
      // stack this operand
      if stCount > high(st) then
        exit; // paranoid
      st[stCount] := Count - 1;
      inc(stCount);
    end;
    inc(position, len);
  until position = StorageSize;
  result := (Count > 0) and
            (stCount = 1); // should end with no pending operand
end;

function TAceBinaryTree.AddNode(position, left, right: cardinal): boolean;
var
  n: PAceBinaryTreeNode;
begin
  result := (Count < high(Nodes)) and
            (position < StorageSize);
  if not result then
    exit;
  n := @Nodes[Count];
  n^.Position := position;
  n^.Left := left;
  n^.Right := right;
  inc(Count);
end;

procedure TAceBinaryTree.GetNodeText(index: byte; var u: RawUtf8);
var
  n: PAceBinaryTreeNode;
  v: PRawAceOperand;
  l, r: pointer; // store actual RawUtf8 variables
begin
  if index >= Count then
  begin
    FastAssignNew(u);
    exit;
  end;
  n := @Nodes[index];
  l := nil;
  r := nil;
  if n^.Left < Count then
    GetNodeText(n^.Left, RawUtf8(l)); // recursive resolution
  if n^.Right < Count then
    GetNodeText(n^.Right, RawUtf8(r));
  v := @Storage[n^.Position];
  if l <> nil then
    if r <> nil then
      SddlBinaryToText(v^.Token, RawUtf8(l), RawUtf8(r), u) // and release l+r
    else
      SddlUnaryToText(v^.Token, RawUtf8(l), u) // and release l
  else
    SddlOperandToText(v, ToTextDom, u);
end;

function TAceBinaryTree.ToBinary: RawByteString;
begin
  FastSetRawByteString(result, Storage, StorageSize); // FromBinary() value
end;

function TAceBinaryTree.ToText(dom: PSid): RawUtf8;
begin
  ToTextDom := dom;
  GetNodeText(Count - 1, result); // simple recursive generation
  ToTextDom := nil;
end;


{ TAceTextTree }

function TAceTextTree.AddNode(position, len: cardinal): integer;
var
  n: ^TAceTextTreeNode;
begin
  n := @Nodes[Count];
  n^.Token := TokenCurrent;
  n^.Position := position;
  n^.Length := len;
  n^.Left := 255;
  n^.Right := 255;
  result := Count;
  inc(Count);
end;

function TAceTextTree.ParseNextToken: integer;
var
  start: PUtf8Char;
  len: PtrUInt;
begin
  result := -1;
  if Count = MAX_TREE_NODE then
  begin
    Error := atpTooManyExpressions;
    exit;
  end;
  start := TextCurrent;
  while start^ = ' ' do
    inc(start);
  TextCurrent := start;
  if PtrUInt(start - Storage) >= StorageSize then // reached of input text
  begin
    TokenCurrent := sctInternalFinal; // SDDL may be within another expression
    exit;
  end;
  TokenCurrent := SddlNextOperand(TextCurrent);
  len := TextCurrent - start;
  if len > 255 then
    Error := atpTooBigExpression
  else
    case TokenCurrent of
      sctPadding:  // error parsing
        Error := atpInvalidExpression;
      sctInternalFinal .. high(TSecConditionalToken):
        ; // internal tokens are never serialized nor added to Nodes[]
    else
      result := AddNode(start - Storage, len);
    end;
end;

function TAceTextTree.ParseExpr: integer;
var
  t, l, r: integer;
begin
  result := -1;
  t := ParseNextToken;
  while Error = atpSuccess do
  begin
    case TokenCurrent of
      sctInternalFinal:
        exit;
      sctInternalParenthOpen:
        if ParentCount = 255 then
          Error := atpTooManyParenthesis
        else
        begin
          inc(ParentCount);
          result := ParseExpr;
        end;
      sctInternalParenthClose:
        if ParentCount = 0 then
          Error := atpMissingParenthesis
        else
        begin
          dec(ParentCount);
          exit;
        end;
      sctNot: // !( .... ) token has always parenthesis
        if ParentCount = 255 then
          Error := atpTooManyParenthesis
        else
        begin
          ParseNextToken;
          if TokenCurrent <> sctInternalParenthOpen then
            Error := atpMissingParenthesis
          else
          begin
            result := t;
            inc(ParentCount);
            Nodes[t].Left := ParseExpr;
          end;
        end;
    else
      if TokenCurrent in sctUnary then
      begin
        result := t;
        l := ParseNextToken; // sctAttribute, sctSid or sctComposite
        if l < 0 then
          Error := atpInvalidExpression
        else
          Nodes[t].Left := l;
      end
      else if TokenCurrent in sctLiteral + sctAttribute then
      begin
        l := t;
        result := ParseNextToken;
        r := -1;
        if TokenCurrent in sctBinaryOperator then
          r := ParseNextToken // sctAttribute, sctSid or sctComposite
        else if TokenCurrent in sctBinaryLogicalOperator then
          r := ParseExpr     // could be another expression
        else if TokenCurrent in [sctInternalFinal, sctInternalParenthClose] then
        begin
          result := t;       // e.g. '&& @Device.Bitlocker'
          continue;
        end
        else
          Error := atpInvalidExpression;
        if (Error = atpSuccess) and
           (r >= 0) then
          with Nodes[result] do
          begin
            Left := l;
            Right := r;
          end;
      end else if TokenCurrent in sctBinaryLogicalOperator then
        if result < 0 then
          Error := atpInvalidExpression
        else
        begin
          l := result;
          r := ParseExpr;
          result := t;
          if (Error = atpSuccess) and
             (r >= 0) then
            with Nodes[result] do
            begin
              Left := l;
              Right := r;
            end;
        end
      else
        Error := atpInvalidExpression;
    end;
    if (TokenCurrent = sctInternalFinal) or
       (Error <> atpSuccess) then
      break;
    t := ParseNextToken;
  end;
end;

function TAceTextTree.FromText(const Input: RawUtf8): TAceTextParse;
begin
  Storage := pointer(Input);
  StorageSize := length(Input);
  result := FromText;
end;

function TAceTextTree.FromText: TAceTextParse;
var
  r: integer;
begin
  result := atpNoExpression;
  Root := 255;
  Count := 0;
  ParentCount := 0;
  if (Storage = nil) or
     (Storage[0] <> '(') or
     (Storage[StorageSize - 1] <> ')') or
     (StorageSize >= MAX_TREE_BYTES) or
     (cardinal(StrLen(Storage)) < StorageSize) then
    exit; // not a valid SDDL text input for sure
  TextCurrent := Storage;
  TokenCurrent := sctPadding;
  Error := atpSuccess;
  r := ParseExpr;
  Root := r;
  if Error = atpSuccess then
    if r < 0 then
      Error := atpInvalidExpression
    else if ParentCount <> 0 then
      Error := atpMissingParenthesis;
  result := Error;
end;

function TAceTextTree.RawAppendBinary(var bin: TSynTempAdder;
  const node: TAceTextTreeNode): boolean;

  procedure DoBytes(b: pointer; blen: PtrInt);
  var
    v: PRawAceOperand;
  begin
    if (blen = 0) and
       (node.Token <> sctUnicode) then
    begin
      Error := atpMissingExpression; // those tokens could not have length = 0
      exit;
    end;
    v := bin.Add(5 + blen);
    v^.Token := node.Token;
    v^.UnicodeBytes := blen;        // also v^.CompositeBytes/v^.SidBytes
    MoveFast(b^, v^.Unicode, blen); // also v^.Composite/v^.Sid
    result := true; // success
  end;

  // sub-functions to minimize stack usage on recursive RawAppendBinary() calls

  procedure DoComposite(p: PUtf8Char);
  var
    s: PUtf8Char;
    one: TAceTextTreeNode;
    items: TSynTempAdder;
  begin
    items.Init;
    s := p + 1; // ignore trailing '{'
    repeat
      while s^ = ' ' do
        inc(s);
      one.Position := s - Storage;
      p := s;
      one.Token := SddlNextOperand(p);
      one.Length := p - s;
      if not (one.Token in sctLiteral) then
        Error := atpInvalidComposite
      else if not RawAppendBinary(items, one) then // allow recursive {..,{..}}
        break;
      s := p;
      while s^ = ' ' do
        inc(s);
      if s^ = '}' then
        break // end of sctComposite text block
      else if s^ <> ',' then
        Error := atpInvalidComposite
      else
        inc(s);
    until Error <> atpSuccess;
    if Error = atpSuccess then
      DoBytes(items.Buffer, items.Size);
    items.Store.Done;
  end;

  procedure DoSid(p: PUtf8Char);
  var
    sid: TSid;
  begin
    inc(p, 4); // ignore trailing 'SID(' chars
    if SddlNextSid(p, sid, ToBinaryDom) then
      DoBytes(@sid, SidLength(@sid))
    else
      Error := atpInvalidSid;
  end;

  procedure DoUnicode(p: PUtf8Char);
  var
    l: PtrInt;
    w: PWideChar;
    tmpw: TSynTempBuffer;
  begin
    l := node.Length;
    case node.Token of
      sctUnicode:
        begin
          inc(p);
          dec(l, 2); // trim "...." double quotes
        end;
     sctUserAttribute,
     sctResourceAttribute,
     sctDeviceAttribute:
       begin
         l := ord(ATTR_SDDL[node.Token][0]); // ignore e.g. trailing '@User.'
         inc(p, l); // no double quotes on identifiers
         l := node.Length - l;
       end;
    end;
    w := Unicode_FromUtf8(p, l, tmpw);
    if w = nil then
      Error := atpInvalidUnicode // invalid UTF-8 input
    else
      DoBytes(w, tmpw.len * 2);  // length in bytes
    tmpw.Done; // paranoid, since node.Length <= 255
  end;

var
  v: PRawAceOperand;
  p: pointer;
  b: PtrUInt;
begin
  result := false;
  p := Storage + node.Position;
  case node.Token of
    // sctLiteral tokens
    sctInt64:
      begin
        v := bin.Add(SizeOf(v^.Token) + SizeOf(v^.Int));
        v^.Token := node.Token;
        v^.Int.Value := GetInt64(p);
        v^.Int.Sign := scsNone;
        if v^.Int.Value < 0 then
          v^.Int.Sign := scsNegative;
        v^.Int.Base := scbDecimal;
        result := true;
      end;
    sctOctetString:
      begin
        b := node.Length shr 1;
        v := bin.Add((SizeOf(v^.Token) + SizeOf(v^.OctetBytes)) + b);
        v^.Token := node.Token;
        inc(PAnsiChar(p)); // ignore trailing '#'
        v^.OctetBytes := ParseHex(p, @v^.Octet, b) - p;
        if v^.OctetBytes = b then
          result := true
        else
          Error := atpInvalidOctet;
      end;
    sctComposite:  // e.g. '{"Sales","HR"}'
      DoComposite(p);
    sctSid:        // e.g. 'SID(BA)'
      DoSid(p);
    sctUnicode,
    // sctAttribute tokens
    sctLocalAttribute,
    sctUserAttribute,
    sctResourceAttribute,
    sctDeviceAttribute:
      DoUnicode(p);
  else
    if node.Token in sctOperator then // expect only single-byte token here
    begin
      PSecConditionalToken(bin.Add(1))^ := node.Token;
      result := true;
    end
    else
      Error := atpUnexpectedToken;
  end;
end;

function TAceTextTree.AppendBinary(var bin: TSynTempAdder; node: integer): boolean;
var
  n: ^TAceTextTreeNode;
begin
  result := false;
  if cardinal(node) > cardinal(Count) then
    exit;
  n := @Nodes[node];
  if n^.Token >= sctInternalFinal then
    exit; // paranoid
  if n^.Left <> 255 then
    if not AppendBinary(bin, n^.Left) then
      exit;
  if n^.Right <> 255 then
    if not AppendBinary(bin, n^.Right) then
      exit;
  result := RawAppendBinary(bin, n^); // stored in reverse Polish order
end;

function TAceTextTree.ToBinary(dom: PSid): RawByteString;
var
  pad: PtrUInt;
  bin: TSynTempAdder; // no temporary allocation needed
begin
  FastAssignNew(result);
  if (Count = 0) or
     (Error <> atpSuccess) or
     (Root >= Count) then
    exit;
  ToBinaryDom := dom;
  bin.Init;
  PCardinal(bin.Add(4))^ := ACE_CONDITION_SIGNATURE;
  if AppendBinary(bin, Root) then // recursive generation
  begin
    pad := bin.Size and 3;
    if pad <> 0 then
      PCardinal(bin.Add(4 - pad))^ := 0; // should be DWORD-padded with zeros
    FastSetRawByteString(result, bin.Buffer, bin.Size);
  end
  else if Error = atpSuccess then
    Error := atpInvalidContent; // if no Error was specified
  bin.Store.Done;
  ToBinaryDom := nil;
end;

function TAceTextTree.ToText: RawUtf8;
begin
  FastSetString(result, Storage, StorageSize); // FromText() value
end;


{ ****************** TSecurityDescriptor Wrapper Object }

function IsValidSecurityDescriptor(p: PByteArray; len: cardinal): boolean;
begin
  result :=
    // main buffer coherency
    (p <> nil) and
    (len > SizeOf(TRawSD)) and
    (len and 3 = 0) and // should be DWORD-aligned
    // header
    (PRawSD(p)^.Revision = 1) and
    (PRawSD(p)^.Sbz1 = 0) and
    (scSelfRelative in PRawSD(p)^.Control) and
    // owner SID consistency
    (PRawSD(p)^.Owner < len) and
    (cardinal(SidLength(@p[PRawSD(p)^.Owner])) + PRawSD(p)^.Owner <= len) and
    // group SID consistency
    (PRawSD(p)^.Group < len) and
    (cardinal(SidLength(@p[PRawSD(p)^.Group])) + PRawSD(p)^.Group  <= len) and
    // DACL consistency
    (PRawSD(p)^.Dacl < len) and
    ((PRawSD(p)^.Dacl <> 0) = (scDaclPresent in PRawSD(p)^.Control)) and
    ((PRawSD(p)^.Dacl = 0) or
     (PRawAcl(@p[PRawSD(p)^.Dacl])^.AclSize + PRawSD(p)^.Dacl <= len)) and
    // SACL consistency
    (PRawSD(p)^.Sacl < len) and
    ((PRawSD(p)^.Sacl <> 0) = (scSaclPresent in PRawSD(p)^.Control)) and
    ((PRawSD(p)^.Sacl = 0) or
     (PRawAcl(@p[PRawSD(p)^.Sacl])^.AclSize + PRawSD(p)^.Sacl <= len));
end;

function SecurityDescriptorToText(const sd: RawSecurityDescriptor;
  var text: RawUtf8; dom: PSid; uuid: TAppendShortUuid): boolean;
var
  tmp: TSecurityDescriptor;
  buf: TSynTempAdder;
begin
  result := tmp.FromBinary(sd);
  if not result then
    exit; // returns false, and don't change the text value on rendering error
  buf.Init;
  tmp.AppendAsText(buf, dom, uuid);
  buf.Done(text);
end;


{ TSecurityDescriptor }

procedure TSecurityDescriptor.Clear;
begin
  if not SddlInitialized then
    SddlInitialize;
  Finalize(self);
  Flags := [scSelfRelative];
  Modified := [];
end;

function TSecurityDescriptor.IsEqual(const sd: TSecurityDescriptor): boolean;
var
  i: PtrInt;
begin
  result := false;
  if (Owner <> sd.Owner) or
     (Group <> sd.Group) or
     (Flags <> sd.Flags) or
     (length(Dacl) <> length(sd.Dacl)) or
     (length(Sacl) <> length(sd.Sacl)) then
    exit;
  for i := 0 to high(Dacl) do
    if not Dacl[i].IsEqual(sd.Dacl[i]) then
      exit;
  for i := 0 to high(Sacl) do
    if not Sacl[i].IsEqual(sd.Sacl[i]) then
      exit;
  result := true;
end;

function TSecurityDescriptor.FromBinary(const Bin: RawSecurityDescriptor): boolean;
begin
  result := FromBinary(pointer(Bin), length(Bin));
end;

function TSecurityDescriptor.FromBinary(p: PByteArray; len: cardinal): boolean;
begin
  Clear;
  result := IsValidSecurityDescriptor(p, len) and
            FromBinary(p);
end;

function TSecurityDescriptor.FromBinary(p: PByteArray): boolean;
begin
  Clear;
  result := false;
  if p = nil then
    exit;
  if PRawSD(p)^.Owner <> 0 then
    ToRawSid(@p[PRawSD(p)^.Owner], Owner);
  if PRawSD(p)^.Group <> 0 then
    ToRawSid(@p[PRawSD(p)^.Group], Group);
  Flags := PRawSD(p)^.Control;
  result := BinToSecAcl(p, PRawSD(p)^.Sacl, Sacl) and
            BinToSecAcl(p, PRawSD(p)^.Dacl, Dacl);
end;

function TSecurityDescriptor.ToBinary: RawSecurityDescriptor;
var
  p: PAnsiChar;
  hdr: PRawSD;
begin
  p := FastNewRawByteString(RawByteString(result),
    SizeOf(hdr^) + length(Owner) + length(Group) +
    SecAclToBin(nil, Sacl) + SecAclToBin(nil, Dacl)); // nil to compute length
  hdr := pointer(p);
  FillCharFast(hdr^, SizeOf(hdr^), 0);
  hdr^.Revision := 1;
  hdr^.Control := Flags + [scSelfRelative];
  inc(PRawSD(p));
  // regular layout seems to be header + SACL + DACL + Owner + Group
  if Sacl <> nil then
  begin
    include(hdr^.Control, scSaclPresent);
    hdr^.Sacl := p - pointer(result);
    inc(p, SecAclToBin(p, Sacl));
  end;
  if Dacl <> nil then
  begin
    include(hdr^.Control, scDaclPresent);
    hdr^.Dacl := p - pointer(result);
    inc(p, SecAclToBin(p, Dacl));
  end;
  if Owner <> '' then
  begin
    hdr^.Owner := p - pointer(result);
    MoveFast(pointer(Owner)^, p^, length(Owner));
    inc(p, length(Owner));
  end;
  if Group <> '' then
  begin
    hdr^.Group := p - pointer(result);
    MoveFast(pointer(Group)^, p^, length(Group));
    inc(p, length(Group));
  end;
  if p - pointer(result) <> length(result) then
    raise EOSSecurity.Create('TSecurityDescriptor.ToBinary') // paranoid
    {$ifdef FPC} at get_caller_addr(get_frame), get_caller_frame(get_frame) {$endif}
end;

const
  SCOPE_SDDL: array[TSecAceScope] of TShort3 = (
    'D:', 'S:');
  SCOPE_P: array[TSecAceScope] of TSecControl = (
    scDaclProtected, scSaclProtected);
  SCOPE_AR: array[TSecAceScope] of TSecControl = (
    scDaclAutoInheritReq, scSaclAutoInheritReq);
  SCOPE_AI: array[TSecAceScope] of TSecControl = (
    scDaclAutoInherit, scSaclAutoInherit);
  SCOPE_FLAG: array[TSecAceScope] of TSecControl = (
    scDaclPresent, scSaclPresent);

function TSecurityDescriptor.NextAclFromText(var p: PUtf8Char; dom: PSid;
  uuid: TShortToUuid; scope: TSecAceScope): TAceTextParse;
var
  acl: PSecAcl;
begin
  while p^ = ' ' do
    inc(p);
  if p^ = 'P' then
  begin
    include(Flags, SCOPE_P[scope]);
    inc(p);
  end;
  while p^ = ' ' do
    inc(p);
  if PWord(p)^ = ord('A') + ord('R') shl 8 then
  begin
    include(Flags, SCOPE_AR[scope]);
    inc(p, 2);
  end;
  while p^ = ' ' do
    inc(p);
  if PWord(p)^ = ord('A') + ord('I') shl 8 then
  begin
    include(Flags, SCOPE_AI[scope]);
    inc(p, 2);
  end;
  while p^ = ' ' do
    inc(p);
  result := atpMissingParenthesis;
  if p^ <> '(' then
    exit;
  repeat
    inc(p);
    result := InternalAdd(scope, acl).FromText(p, dom, uuid);
    if result <> atpSuccess then
      exit;
    inc(p); // p^ = ')'
  until p^ <> '(';
end;

procedure TSecurityDescriptor.AclToText(var sddl: TSynTempAdder;
  dom: PSid; uuid: TAppendShortUuid; scope: TSecAceScope);
var
  tmp: ShortString;
  acl: PSecAcl;
  i: Ptrint;
begin
  PCardinal(@tmp)^ := PCardinal(@SCOPE_SDDL[scope])^;
  if SCOPE_P[scope] in Flags then
    AppendShortChar('P', @tmp);
  if SCOPE_AR[scope] in Flags then
    AppendShortTwoCharsSafe(ord('A') + ord('R') shl 8, tmp);
  if SCOPE_AI[scope] in Flags then
    AppendShortTwoCharsSafe(ord('A') + ord('I') shl 8, tmp);
  acl := @Dacl;
  if scope = sasSacl then
    acl := @Sacl;
  for i := 0 to length(acl^) - 1 do
    acl^[i].AppendAsText(tmp, sddl, dom, uuid);
end;

function TSecurityDescriptor.FromText(var p: PUtf8Char;
  dom: PSid; uuid: TShortToUuid; endchar: AnsiChar): TAceTextParse;
begin
  Clear;
  result := atpMissingExpression;
  if p = nil then
    exit;
  if not Assigned(@uuid) then
    uuid := @ShortToUuid; // default UUID standard text parsing
  repeat
    while p^ = ' ' do
      inc(p);
    result := atpMissingExpression;
    if p[1] <> ':' then
      exit;
    inc(p, 2);
    result := atpSuccess;
    case p[-2] of
      'O':
        if not SddlNextSid(p, Owner, dom) then
          result := atpInvalidOwner
        else if (dom = nil) and
                SidIsDomain(pointer(Owner)) then
          dom := pointer(Owner); // try the Owner domain if none specified
      'G':
        if not SddlNextSid(p, Group, dom) then
          result := atpInvalidGroup
        else if (dom = nil) and
                SidIsDomain(pointer(Owner)) then
          dom := pointer(Owner); // try the Group domain if none specified
      'D':
        result := NextAclFromText(p, dom, uuid, sasDacl);
      'S':
        result := NextAclFromText(p, dom, uuid, sasSacl);
    else
      result := atpInvalidContent;
    end;
    if result <> atpSuccess then
      exit;
    while p^ = ' ' do
      inc(p);
  until (p^ = #0) or
        (p^ = endchar);
  if Dacl <> nil then
    include(Flags, scDaclPresent);
  if Sacl <> nil then
    include(Flags, scSaclPresent);
end;

function TSecurityDescriptor.FromText(
  const SddlText, RidDomain: RawUtf8; uuid: TShortToUuid): TAceTextParse;
var
  p: PUtf8Char;
  dom: RawSid;
begin
  p := pointer(SddlText);
  result := atpInvalidSid;
  if TryDomainTextToSid(RidDomain, dom) then
    result := FromText(p, pointer(dom), uuid);
end;

function TSecurityDescriptor.ToText(const RidDomain: RawUtf8;
  uuid: TAppendShortUuid): RawUtf8;
var
  dom: RawSid;
  tmp: TSynTempAdder;
begin
  FastAssignNew(result);
  if not TryDomainTextToSid(RidDomain, dom) then
    exit;
  tmp.Init;
  AppendAsText(tmp, pointer(dom), uuid);
  tmp.Done(result);
end;

procedure TSecurityDescriptor.AppendAsText(var sddl: TSynTempAdder;
  dom: PSid; uuid: TAppendShortUuid);
var
  tmp: ShortString;
begin
  tmp[0] := #0;
  if Owner <> '' then
  begin
    AppendShortTwoCharsSafe(ord('O') + ord(':') shl 8, tmp);
    SddlAppendSid(tmp, pointer(Owner), dom);
  end;
  if Group <> '' then
  begin
    AppendShortTwoCharsSafe(ord('G') + ord(':') shl 8, tmp);
    SddlAppendSid(tmp, pointer(Group), dom);
  end;
  sddl.AddShort(tmp);
  if not Assigned(@uuid) then
    uuid := @AppendShortUuid; // default append as UUID hexadecimal text
  AclToText(sddl, dom, uuid, sasDacl);
  AclToText(sddl, dom, uuid, sasSacl);
end;

function TSecurityDescriptor.InternalAdd(scope: TSecAceScope;
  out acl: PSecAcl): PSecAce;
var
  n: PtrInt;
begin
  acl := @Dacl;
  if scope = sasSacl then
    acl := @Sacl;
  n := length(acl^);
  SetLength(acl^, n + 1); // append
  result := @acl^[n];
end;

function TSecurityDescriptor.InternalAdded(scope: TSecAceScope; ace: PSecAce;
  acl: PSecAcl; success: boolean): PSecAce;
begin
  if success then
  begin
    include(Flags, SCOPE_FLAG[scope]);
    if scope = sasSacl then
      include(Modified, sdiSacl)
    else
      include(Modified, sdiDacl);
    result := ace;
  end
  else
  begin
    SetLength(acl^, length(acl^) - 1); // abort
    if acl^ = nil then
      exclude(Flags, SCOPE_FLAG[scope]);
    result := nil;
  end;
end;

function TSecurityDescriptor.Add(sat: TSecAceType;
  const sidText, maskSddl: RawUtf8; dom: PSid; const condExp: RawUtf8;
  scope: TSecAceScope; saf: TSecAceFlags): PSecAce;
var
  acl: PSecAcl;
begin
  result := InternalAdd(scope, acl);
  result := InternalAdded(scope, result, acl,
    result^.Fill(sat, sidText, maskSddl, dom, condExp, saf));
end;

function TSecurityDescriptor.Add(const sddl: RawUtf8; dom: PSid;
  uuid: TShortToUuid; scope: TSecAceScope): PSecAce;
var
  p: PUtf8Char;
  acl: PSecAcl;
begin
  result := nil;
  p := pointer(sddl);
  if (p = nil) or
     (p^ <> '(') then
    exit;
  inc(p);
  result := InternalAdd(scope, acl);
  result := InternalAdded(scope, result, acl,
    result^.FromText(p, dom, uuid) = atpSuccess);
end;

procedure TSecurityDescriptor.Delete(index: PtrUInt; scope: TSecAceScope);
var
  dest: PSecAcl;
  n: PtrUInt;
begin
  dest := @Dacl;
  if scope = sasSacl then
    dest := @Sacl;
  n := length(dest^);
  if index >= n then
    exit;
  Finalize(dest^[index]); // avoid GPF
  dec(n);
  if n = 0 then
  begin
    dest^ := nil;
    exclude(Flags, SCOPE_FLAG[scope]);
  end
  else
    DynArrayFakeDelete(dest^, index, n, SizeOf(dest^[0]));
  if scope = sasSacl then
    include(Modified, sdiSacl)
  else
    include(Modified, sdiDacl);
end;

function TSecurityDescriptor.ReplaceDomain(const OldDomain, NewDomain: RawUtf8;
  maxRid: cardinal): integer;
var
  old, new: RawSid;
begin
  if TryDomainTextToSid(OldDomain, old) and
     TryDomainTextToSid(NewDomain, new) then
     if OldDomain = NewDomain then
       result := 0
     else
       result := ReplaceDomainRaw(pointer(old), pointer(new), maxRid)
  else
    result := -1;
end;

procedure Apply(var modified: TSecurityDescriptorInfos;
  sdi: TSecurityDescriptorInfo; var result: integer; new: integer);
  {$ifdef HASINLINE} inline; {$endif}
begin
  if new = 0 then
    exit;
  inc(result, new);
  include(modified, sdi);
end;

function TSecurityDescriptor.ReplaceDomainRaw(OldDomain, NewDomain: PSid;
  maxRid: cardinal): integer;
begin
  result := -1;
  if not SidIsDomain(OldDomain) or
     not SidIsDomain(NewDomain) then
    exit;
  result := 0;
  Apply(Modified, sdiOwner, result,
    SidReplaceDomain(OldDomain, NewDomain, maxRid, Owner));
  Apply(Modified, sdiGroup, result,
    SidReplaceDomain(OldDomain, NewDomain, maxRid, Group));
  Apply(Modified, sdiDacl, result,
    AclReplaceDomainRaw(OldDomain, NewDomain, maxRid, Dacl));
  Apply(Modified, sdiSacl, result,
    AclReplaceDomainRaw(OldDomain, NewDomain, maxRid, Sacl));
end;

function TSecurityDescriptor.ReplaceSid(const OldSid, NewSid: RawUtf8): integer;
begin
  result := ReplaceSid([OldSid], [NewSid]);
end;

function TSecurityDescriptor.ReplaceSid(const OldSid, NewSid: array of RawUtf8): integer;
var
  old, new: RawSidDynArray;
begin
  result := -1;
  if (length(OldSid) <> length(NewSid)) or
     not TextToRawSidArray(OldSid, old) or
     not TextToRawSidArray(NewSid, new) then
    exit;
  result := ReplaceSidRaw(old, new)
end;

function TSecurityDescriptor.ReplaceSidRaw(const OldSid, NewSid: RawSidDynArray): integer;
var
  i: PtrInt;
begin
  result := -1;
  if length(OldSid) <> length(NewSid) then
    exit;
  for i := 0 to length(OldSid) - 1 do
    if length(OldSid[i]) <> length(NewSid[i]) then
      exit; // old/new SID lengths should match for in-place Opaque replacement
  result := 0;
  Apply(Modified, sdiOwner, result, SidReplaceAny(OldSid, NewSid, Owner));
  Apply(Modified, sdiGroup, result, SidReplaceAny(OldSid, NewSid, Group));
  Apply(Modified, sdiDacl,  result, AclReplaceAny(OldSid, NewSid, Dacl));
  Apply(Modified, sdiSacl,  result, AclReplaceAny(OldSid, NewSid, Sacl));
end;


{ ****************** Kerberos KeyTab File Support }

type
  // cut-down version of TFastReader for TKerberosKeyTab and ccache parsing
  {$ifdef USERECORDWITHMETHODS}
  TKerberosReader = record
  {$else}
  TKerberosReader = object
  {$endif USERECORDWITHMETHODS}
    P, PEnd: PAnsiChar;
    bigendian, decodestr: boolean;
    function Has(len: PtrInt): boolean;  {$ifdef HASINLINE} inline; {$endif}
    function Skip(len: PtrInt): boolean; {$ifdef HASINLINE} inline; {$endif}
    function Read8(var v: integer): boolean;
    function Read16(var v: integer): boolean;
    function Read32(var v: integer): boolean;
    function ReadOctStr(var dest: RawUtf8; len32: boolean = false): boolean;
    function ReadPrincipal(var dest, realm: RawUtf8; count: integer;
      len32: boolean): boolean;
  end;

function TKerberosReader.Has(len: PtrInt): boolean;
begin
  result := PtrUInt(P + len) <= PtrUInt(PEnd);
end;

function TKerberosReader.Skip(len: PtrInt): boolean;
begin
  inc(P, len);
  result := PtrUInt(P) <= PtrUInt(PEnd);
end;

function TKerberosReader.Read8(var v: integer): boolean;
begin
  v := PByte(P)^;
  result := Skip(1);
end;

function TKerberosReader.Read16(var v: integer): boolean;
begin
  v := PWord(P)^;
  if bigendian then
    v := bswap16(v);
  result := Skip(2);
end;

function TKerberosReader.Read32(var v: integer): boolean;
begin
  result := Has(4);
  if not result then
    exit;
  v := PCardinal(P)^;
  inc(P, 4);
  if bigendian then
    v := bswap32(v);
end;

function TKerberosReader.ReadOctStr(var dest: RawUtf8; len32: boolean): boolean;
var
  len: integer; // not PtrInt
begin
  if len32 then
    result := Read32(len)
  else
    result := Read16(len);
  if not result or
     not Has(len) then
    exit;
  if decodestr then // no transient memory alloc from BufferIsKeyTab()
    FastSetString(dest, P, len);
  inc(P, len);
  result := true;
end;

function TKerberosReader.ReadPrincipal(var dest, realm: RawUtf8; count: integer;
  len32: boolean): boolean;
var
  c: RawUtf8;
begin
  result := false;
  if (count = 0) or
     not ReadOctStr(realm, len32) or
     not ReadOctStr(dest, len32) then // component 1
    exit;
  repeat
    dec(count);
    if count = 0 then
      break;
    if not ReadOctStr(c, len32) then // component 2..n
      exit;
    if decodestr then
      dest := Join([dest, '/', c]);
  until false;
  if decodestr then
    dest := Join([dest, '@', realm]);
  result := true;
end;

function AddKerberosPrincipal(var dest: TSynTempAdder; principal: PUtf8Char;
  len32: boolean): boolean;
var
  start: PUtf8Char;
  compn, len, i: PtrInt;
  comp: array[0 .. 31] of PUtf8Char; // 31 seems big enough
  clen: array[0 .. high(comp)] of integer;

  procedure AddLen(len: integer); {$ifdef FPC}inline;{$endif}
  begin
    if len32 then
      dest.Add32BigEndian(len)
    else
      dest.Add16BigEndian(len);
  end;

begin // serialize comp1/comp2@realm into binary
  result := false;
  compn := 0;
  start := principal;
  repeat
    case principal^ of
      #0:
        exit;
      '/',
      '@':
        begin
          if compn > high(comp) then
            exit;
          comp[compn] := start;
          clen[compn] := principal - start;
          inc(compn);
          if principal^ = '@' then
            break;
          start := principal + 1;
        end;
    end;
    inc(principal);
  until false;
  AddLen(compn);
  inc(principal); // @realm
  len := StrLen(principal);
  AddLen(len);
  dest.Add(principal, len);
  for i := 0 to compn - 1 do
  begin
    AddLen(clen[i]);
    dest.Add(comp[i], clen[i]);
  end;
  result := true;
end;

function CompareEntry(const A, B: TKerberosKeyEntry): boolean;
begin
  result := (A.Timestamp  = B.Timestamp) and
            (A.KeyVersion = B.KeyVersion) and
            (A.EncType    = B.EncType) and
            (A.NameType   = B.NameType) and
            (SortDynArrayRawByteString(A.Principal, B.Principal) = 0) and
            (SortDynArrayRawByteString(A.Key, B.Key) = 0);
end;

function BufferIsKeyTab(const aKeytab: RawByteString): boolean;
begin
  result := TKerberosKeyTab(nil).LoadFromBinary(aKeyTab); // fast with self=nil
end;

function FileIsKeyTab(const aKeytab: TFileName): boolean;
begin
  result := TKerberosKeyTab(nil).LoadFromFile(aKeyTab); // fast with self=nil
end;

function FileIsKeyTabMachineAccountPrincipal(const aKeytab: TFileName;
  aFallbackToFirst: boolean): RawUtf8;
var
  kt: TKerberosKeyTab;
begin
  FastAssignNew(result);
  kt := TKerberosKeyTab.Create;
  try
    if kt.LoadFromFile(aKeyTab) then
      result := kt.MachineAccountPrincipal(aFallbackToFirst);
  finally
    kt.Free;
  end;
end;

function FileIsKeyTabEntries(const aKeytab: TFileName): TKerberosKeyEntries;
var
  kt: TKerberosKeyTab;
begin
  result := nil;
  kt := TKerberosKeyTab.Create;
  try
    if kt.LoadFromFile(aKeyTab) then
      result := kt.fEntry;
  finally
    kt.Free;
  end;
end;

// https://web.mit.edu/kerberos/krb5-devel/doc/formats/ccache_file_format.html

function BufferCcachePrincipal(const ccache: RawByteString; realm: PRawUtf8): RawUtf8;
var
  rd: TKerberosReader;
  i, v, n: integer;
  r: RawUtf8;
begin
  FastAssignNew(result);
  if pointer(ccache) = nil then
    exit;
  rd.P := pointer(ccache);
  rd.PEnd := rd.P + length(ccache);
  if not rd.Read8(i) or
     (i <> 5) or
     not rd.Read8(v) or
     not (v in [1 .. 4]) then
    exit; // wrong format
  rd.bigendian := v >= 3;
  rd.decodestr := true;
  if not rd.Read16(i) or
     not rd.Skip(i) then
    exit;
  if v <> 1 then
    if not rd.Skip(4) then // name type (32 bits) [omitted in version 1]
      exit;
  if not rd.Read32(n) then // count of components (32 bits)
    exit;
  if v = 1 then
    dec(n); // count includes realm in v1
  if not rd.ReadPrincipal(result, r, n, {len32=}true) then
    exit;
  if realm <> nil then
    realm^ := r;
end;

function FileCcachePrincipal(const ccache: TFileName; realm: PRawUtf8): RawUtf8;
begin
  result := BufferCcachePrincipal(StringFromFile(ccache), realm);
end;


{ TKerberosKeyTab }

procedure TKerberosKeyTab.Clear;
var
  i: PtrInt;
begin
  if self = nil then
    exit;
  for i := 0 to length(fEntry) - 1 do
    FillZero(fEntry[i].Key); // anti-forensic
  fEntry := nil;
end;

// see https://vfssoft.com/en/blog/mit_kerberos_keytab_file_format and
// https://web.mit.edu/kerberos/krb5-latest/doc/formats/keytab_file_format.html

function TKerberosKeyTab.LoadFromBuffer(PBeg, PEnding: PAnsiChar): boolean;
var
  r: TKerberosReader;
  n, v, siz, ncomp: integer;
  rlm: RawUtf8;
  e: TKerberosKeyEntry;
begin
  // note: may be called with self = nil to implement BufferIsKeyTab()
  Clear;
  result := false;
  r.P := PBeg;
  r.PEnd := PEnding;
  if (PBeg = nil) or
     not r.Read8(v) or
     (v <> 5) or
     not r.Read8(v) or
     not (v in [1, 2]) then
    exit;
  r.bigendian := v = 2;
  r.decodestr := self <> nil; // not from BufferIsKeyTab()
  n := 0;
  repeat
    if not r.Read32(siz) then // entry size
      exit;
    if siz = 0 then
      break; // may happen to notify the end of file (but not from kutil)
    if siz < 0 then // this entry has been deleted
      if r.Skip(-siz) then
        continue
      else
        exit;
    if not r.Has(siz) then
      exit;
    r.PEnd := r.P + siz; // paranoid: avoid overflow above the entry size
    if not r.Read16(ncomp) then
      exit;
    if not r.bigendian then
      inc(ncomp); // minus 1 if version 0x501
    if not r.ReadPrincipal(e.Principal, rlm, ncomp, {len32=}false) then
      exit;
    if r.decodestr then
      fRealm := rlm;
    e.NameType := 0;
    if r.bigendian then
      if not r.Read32(e.NameType) then // not present if version 0x501
        exit;
    if not r.Read32(v) or // e.Timestamp is 64-bit -> use temp 32-bit v
       not r.Read8(e.KeyVersion) or
       not r.Read16(e.EncType) or
       not r.ReadOctStr(RawUtf8(e.Key)) then
      exit;
    e.Timestamp := PCardinal(@v)^; // cardinal is Year-2038-ready (up to 2106)
    if r.Has(4) and
       (PCardinal(r.P)^ <> 0) then
      if not r.Read32(e.KeyVersion) then // optional 32-bit key version
        exit;
    if r.decodestr and          // not from BufferIsKeyTab()
       (e.Principal <> '') then // we expect non void principals
    begin
      if n = length(fEntry) then
        SetLength(fEntry, NextGrow(n));
      fEntry[n] := e;
      inc(n);
      Finalize(e);
    end;
    r.P := r.PEnd;     // prepare the next chunk
    r.PEnd := PEnding; // till the end
  until r.P >= r.PEnd;
  if r.decodestr then // not from BufferIsKeyTab()
    DynArrayFakeLength(fEntry, n);
  result := true;
end;

function TKerberosKeyTab.LoadFromBinary(const Binary: RawByteString): boolean;
var
  p: PAnsiChar;
begin
  Clear;
  p := pointer(Binary);
  result := (p <> nil) and
            LoadFromBuffer(p, p + PStrLen(p - _STRLEN)^);
end;

function TKerberosKeyTab.LoadFromFile(const aFile: TFileName): boolean;
var
  bin: RawByteString;
begin
  if self <> nil then // may be called with self = nil from FileIsKeyTab()
    fFileName := aFile;
  bin := StringFromFile(aFile);
  result := LoadFromBinary(bin);
  FillZero(bin); // anti-forensic
end;

function TKerberosKeyTab.Exists(const aEntry: TKerberosKeyEntry): boolean;
var
  e: ^TKerberosKeyEntry;
  n: integer;
begin
  result := false;
  e := pointer(fEntry);
  if (e = nil) or
     (aEntry.Principal = '') or
     (aEntry.Key = '') then
    exit;
  n := PDALen(PAnsiChar(e) - _DALEN)^ + _DAOFF;
  repeat
    result := CompareEntry(aEntry, e^);
    if result then
      exit;
    inc(e);
    dec(n);
  until n = 0;
end;

function TKerberosKeyTab.Add(const aEntry: TKerberosKeyEntry): boolean;
var
  n: PtrInt;
begin
  result := false;
  if (aEntry.Principal = '') or
     (aEntry.Key = '') or
     (aEntry.EncType = 0) or
     Exists(aEntry) then
    exit;
  n := length(fEntry);
  SetLength(fEntry, n + 1);
  fEntry[n] := aEntry;
  result := true;
end;

function TKerberosKeyTab.AddFrom(Another: TKerberosKeyTab;
  const Principals: array of RawUtf8): integer;
var
  e: ^TKerberosKeyEntry;
  n: integer;
begin
  result := 0;
  if Another = nil then
    exit;
  e := pointer(Another.fEntry);
  if e = nil then
    exit;
  n := PDALen(PAnsiChar(e) - _DALEN)^ + _DAOFF;
  repeat
    if (high(Principals) < 0) or
       (FindPropName(Principals, e^.Principal) >= 0) then
      if Add(e^) then
        inc(result);
    inc(e);
    dec(n);
  until n = 0;
end;

function TKerberosKeyTab.AddFromFile(const aFile: TFileName;
  const Principals: array of RawUtf8): integer;
var
  another: TKerberosKeyTab;
begin
  another := TKerberosKeyTab.Create;
  try
    if another.LoadFromFile(aFile) then
      result := AddFrom(another, Principals)
    else
      result := 0;
  finally
    another.Free;
  end;
end;

function TKerberosKeyTab.Delete(aIndex: PtrUInt): boolean;
var
  n: PtrUInt;
begin
  result := false;
  n := length(fEntry);
  if aIndex >= n then // index out of range
    exit;
  result := true;
  FillZero(fEntry[aIndex].Key); // anti-forensic
  Finalize(fEntry[aIndex]);     // avoid GPF
  dec(n);
  if n = 0 then
    Clear
  else
    DynArrayFakeDelete(fEntry, aIndex, n, SizeOf(fEntry[n]));
end;

function TKerberosKeyTab.MachineAccountPrincipal(FallbackToFirst: boolean): RawUtf8;
var
  n: integer;
  e: ^TKerberosKeyEntry;
begin
  FastAssignNew(result);
  if self = nil then
    exit;
  e := pointer(fEntry);
  if e = nil then
    exit;
  n := PDALen(PAnsiChar(e) - _DALEN)^ + _DAOFF;
  repeat
    if PosEx('$@', e^.Principal) <> 0 then
    begin
      result := e^.Principal;
      exit;
    end;
    inc(e);
    dec(n);
  until n = 0;
  if FallbackToFirst then
    result := fEntry[0].Principal;
end;

function TKerberosKeyTab.SaveToBinary: RawByteString;
var
  e: ^TKerberosKeyEntry;
  n, pos: integer;
  dest: TSynTempAdder;
begin
  FastAssignNew(result);
  e := pointer(fEntry);
  if e = nil then
    exit; // kutil write_kt don't save anything for a void keytab
  dest.Init;
  try
    dest.Add16BigEndian($0502); // only new big-endian format
    n := PDALen(PAnsiChar(e) - _DALEN)^ + _DAOFF;
    repeat
      pos := dest.Size;
      dest.Add32BigEndian(0); // entry size will be filled below
      if not AddKerberosPrincipal(dest, pointer(e^.Principal), {len32=}false) then
        exit; // error parsing the principal name into realm + components
      dest.Add32BigEndian(e^.NameType);
      dest.Add32BigEndian(e^.Timestamp);
      dest.Add(@e^.KeyVersion, 1); // 8-bit
      dest.Add16BigEndian(e^.EncType);
      dest.Add16BigEndian(length(e^.Key));
      dest.Add(e^.Key);
      dest.Add32BigEndian(e^.KeyVersion); // easier to include it (as kutil)
      PCardinal(PAnsiChar(dest.Buffer) + pos)^ := bswap32(dest.Size - pos - 4);
      inc(e);
      dec(n);
    until n = 0;
    FastSetRawByteString(result, dest.Buffer, dest.Size);
  finally
    FillCharFast(dest.Buffer^, dest.Size, 0); // anti-forensic
    dest.Store.Done;
    FillCharFast(dest, SizeOf(dest), 0); // dest.Buffer may have been on heap
  end;
end;

procedure TKerberosKeyTab.SaveToFile(const aFile: TFileName);
var
  bin: RawByteString;
begin
  bin := SaveToBinary;
  FileFromString(bin, aFile);
  FillZero(bin); // anti-forensic
end;


{ **************** Basic ASN.1 Support }

// the longest OID described in the OID repository has 171 chars and 34 arcs
// the greatest number for an OID arc has 39 digits (to store 128-bit UUID),
// but we limit to 32-bit - see https://oid-base.com/faq.htm#size-limitations

procedure AsnEncOidShort(OidText: PUtf8Char; var Dest: ShortString);
var
  r: PByte;
  x, digit, first: cardinal;
  len: PtrInt;
  tmp: THash128; // written in reverse order (big endian)
begin
  Dest[0] := #0;
  if OidText = nil then
    exit;
  // first arc must be 0, 1 or 2
  if not (OidText^ in ['0'..'2']) or
     (OidText[1] <> '.') then
    exit;
  first := ord(OidText^) - ord('0');
  inc(OidText, 2);
  repeat
    if not (OidText^ in ['0'..'9']) then
      break;
    x := 0;
    repeat
      digit := ord(OidText^) - ord('0');
      if (x > 429496729) or
         ((x = 429496729) and
          (digit > 5)) then
      begin
        Dest[0] := #0; // 32-bit documented overflow
        exit;
      end;
      x := x * 10 + digit;
      inc(OidText);
    until not (OidText^ in ['0'..'9']);
    if Dest[0] = #0 then
    begin
      // first subidentifier combines the first two arcs
      if ((first < 2) and
          (x > 39)) or
         (x > cardinal($ffffffff) - first * 40) then
        break;
      inc(x, first * 40);
    end;
    // encode the subidentifier as base-128 big endian
    r := @tmp[14];
    r^ := x and $7f;
    repeat
      x := x shr 7;
      if x = 0 then
        break;
      dec(r);
      r^ := (x and $7f) or $80;
    until false;
    len := PAnsiChar(@tmp[15]) - PAnsiChar(r);
    if len + ord(Dest[0]) > high(Dest) then
      break; // prevent silent truncation
    MoveFast(pointer(r)^, dest[ord(dest[0]) + 1], len);
    inc(dest[0], len);
    if OidText^ = #0 then
      exit
    else if OidText^ <> '.' then
      break;
    inc(OidText);
  until false;
  Dest[0] := #0; // invalid
end;

function AsnEncOid(OidText: PUtf8Char): TAsnObject;
begin
  AsnEncOidVar(OidText, result);
end;

procedure AsnEncOidVar(OidText: PUtf8Char; var Dest: TAsnObject);
var
  tmp: ShortString; // no temporary memory allocation
begin
  AsnEncOidShort(OidText, tmp);
  FastSetRawByteString(Dest, @tmp[1], ord(tmp[0]));
end;

function AsnEncLenHigh(Len: cardinal; var dest: TQWordRec): PtrInt; // inlined
begin
  if Len <= $ffff then
  begin
    dest.B[0] := $82;
    dest.B[1] := Len shr 8;
    dest.B[2] := Len;
    result := 3;
  end
  else if Len <= $ffffff then
  begin
    dest.B[0] := $83;
    dest.B[1] := Len shr 16;
    dest.B[2] := Len shr 8;
    dest.B[3] := Len;
    result := 4;
  end
  else
  begin
    dest.B[0] := $84;
    PCardinal(@dest.B[1])^ := bswap32(Len); // seldom called
    result := 5;
  end;
end;

function AsnEncLen(Len: cardinal; var dest: TQWordRec): PtrInt;
begin
  if Len <= $7f then
  begin
    dest.B[0] := Len; // most simple case
    result := 1;
  end
  else if Len <= $ff then
  begin
    dest.B[0] := $81;
    dest.B[1] := Len;
    result := 2;
  end
  else
    result := AsnEncLenHigh(Len, dest);
end;

function AsnDecLen(var Start: integer; const Buffer: TAsnObject): cardinal;
var
  p: PByteArray;
  len, n: integer;
begin
  result := high(cardinal);
  len := length(Buffer);
  if (Start <= 0) or
     (Start > len) then
    exit;
  p := @PByteArray(Buffer)[Start - 1];
  n := p^[0];
  if n <= $7f then             // most common case
  begin
    result := n;
    inc(Start);
    exit;
  end;
  n := n and $7f;              // $8x means x bytes of length
  if (n > SizeOf(result)) or
     (n > len - Start) then
    exit; // truncated or wider than cardinal
  result := bswapN(@p^[1], n); // preserve historical BER $80 handling
  inc(Start, n + 1);
end;

function AsnEncInt(Value: Int64): TAsnObject;
var
  y: byte;
  neg: boolean;
  n: PtrInt;
  p: PByte;
  tmp: THash128;
begin
  FastAssignNew(result);
  neg := Value < 0;
  Value := Abs(Value);
  if neg then
    dec(Value);
  n := 0;
  repeat
    y := byte(Value);
    if neg then
      y := not y;
    tmp[n] := y;
    inc(n);
    Value := Value shr 8;
  until Value = 0;
  if neg then
  begin
    if y <= $7f then
    begin
      tmp[n] := $ff; // negative numbers start with ff or 8x
      inc(n);
    end;
  end
  else if y > $7F then
  begin
    tmp[n] := 0; // positive numbers start with a 0 or 0x..7x
    inc(n);
  end;
  p := FastNewString(n);
  pointer(result) := p;
  repeat
    dec(n);
    p^ := tmp[n]; // stored as big endian
    inc(p);
  until n = 0;
end;

function AsnEncInt(Value: pointer; ValueLen: PtrUInt): TAsnObject;
begin // same logic as DerAppend() but for any value size
  while (ValueLen > 0) and
        (PByte(Value)^ = 0) do
  begin
    inc(PByte(Value)); // ignore leading zeros
    dec(ValueLen);
  end;
  FastSetRawByteString(result, Value, ValueLen);
  if (result <> '') and
     (PByte(result)^ and $80 <> 0) then
    insert(#0, result, 1); // prevent storage as negative number (not)
  result := Asn(ASN1_INT, [result]);
end;

function AsnDecInt(Buffer: PByte; AsnSize: integer): Int64;
var
  x: byte;
  neg: boolean;
begin
  result := 0;
  if AsnSize <= 0 then
    exit;
  neg := Buffer^ > $7f;
  repeat
    x := Buffer^;
    if neg then
      x := not x;
    result := result shl 8;
    inc(result, x);
    inc(Buffer);
    dec(AsnSize);
  until AsnSize = 0;
  if neg then
    result := -(result + 1);
end;

function Asn(AsnType: integer; const Content: array of TAsnObject): TAsnObject;
var
  tmp: TQWordRec;
  i, len, al: PtrInt;
  p: PByte;
begin
  len := ord(AsnType = ASN1_BITSTR);
  for i := 0 to high(Content) do
    inc(len, length(Content[i]));
  al := AsnEncLen(len, tmp);
  p := FastNewRawByteString(result, al + len + 1);
  p^ := AsnType;         // type
  inc(p);
  MoveFast(tmp, p^, al); // encoded length
  inc(p, al);
  if AsnType = ASN1_BITSTR then
  begin
    p^ := 0; // leading unused bit length
    inc(p);
  end;
  for i := 0 to high(Content) do
  begin
    len := length(Content[i]);
    MoveFast(pointer(Content[i])^, p^, len); // content
    inc(p, len);
  end;
end;

procedure AsnTyped(Data: pointer; DataLen, AsnType: integer; var Bin: TAsnObject);
var
  tmp: TQWordRec;
  len, al: PtrInt;
  p: PByte;
begin
  if Data = nil then
    DataLen := 0;
  len := ord(AsnType = ASN1_BITSTR) + DataLen;
  al := AsnEncLen(len, tmp);
  p := FastNewRawByteString(Bin, al + len + 1);
  p^ := AsnType;         // type
  inc(p);
  MoveFast(tmp, p^, al); // encoded length
  inc(p, al);
  if AsnType = ASN1_BITSTR then
  begin
    p^ := 0; // leading unused bit length
    inc(p);
  end;
  MoveFast(Data^, p^, DataLen); // content
end;

function AsnTyped(const Data: RawByteString; AsnType: integer): TAsnObject;
begin
  AsnTyped(pointer(Data), length(Data), AsnType, result);
end;

function AsnArr(const Data: array of RawUtf8; AsnType: integer): TAsnObject;
var
  i: PtrInt;
begin
  FastAssignNew(result);
  for i := 0 to high(Data) do
    AsnAdd(result, Data[i], AsnType);
end;

function Asn(Value: Int64; AsnType: integer): TAsnObject;
begin
  result := AsnTyped(AsnEncInt(Value), AsnType);
end;

function AsnBigInt(const BigInt: RawByteString; AsnType: integer): TAsnObject;
var
  i, l: PtrInt;
  v: RawByteString;
begin
  l := length(BigInt);
  i := 1;
  while (i < l) and
        (BigInt[i] = #0) do
    inc(i); // trim leading zeros
  if i = l then
    v := ASN1_ZERO_VALUE
  else
  begin
    v := copy(BigInt, i, l); // always make a new string for FillZero() below
    if (v <> '') and
       (ord(v[1]) and $80 <> 0) then
      insert(#0, v, 1); // prepend 0 to ensure not parsed as negative number
  end;
  AsnTyped(pointer(v), length(v), AsnType, result);
  FillZero(v); // anti-forensic
end;

function AsnSeq(const Data: TAsnObject): TAsnObject;
begin
  AsnTyped(pointer(Data), length(Data), ASN1_SEQ, result);
end;

function AsnOctStr(const Data: TAsnObject): TAsnObject;
begin
  AsnTyped(pointer(Data), length(Data), ASN1_OCTSTR, result);
end;

function AsnSeq(const Content: array of TAsnObject): TAsnObject;
begin
  result := Asn(ASN1_SEQ, Content);
end;

function AsnObjId(const Data: TAsnObject): TAsnObject;
begin
  AsnTyped(pointer(Data), length(Data), ASN1_OBJID, result);
end;

function AsnSetOf(const Data: TAsnObject): TAsnObject;
begin
  AsnTyped(pointer(Data), length(Data), ASN1_SETOF, result);
end;

function AsnBitStr(const Data: TAsnObject): TAsnObject;
begin
  AsnTyped(pointer(Data), length(Data), ASN1_BITSTR, result);
end;

function AsnEnum(Data: PtrInt): TAsnObject;
begin
  result := Asn(Data, ASN1_ENUM);
end;

procedure AsnOid(OidText: PUtf8Char; var Dest: TAsnObject);
var
  tmp: ShortString; // no temporary memory allocation
begin
  AsnEncOidShort(OidText, tmp);
  AsnTyped(@tmp[1], ord(tmp[0]), ASN1_OBJID, Dest);
end;

procedure AsnOidSeq(OidText: PUtf8Char; var Oid, Seq: TAsnObject);
begin
  AsnOid(OidText, Oid);
  AsnTyped(pointer(Oid), length(Oid), ASN1_SEQ, Seq);
end;

function AsnOid(OidText: PUtf8Char): TAsnObject;
begin
  AsnOid(OidText, result);
end;

function AsnTypeText(p: PUtf8Char): integer;
begin
  // allow A..Z, a..z, 0..9, ' = ( ) + , - . / : ? but excluding @ & _
  result := ASN1_PRINTSTRING;
  if p = nil then
    exit;
  while true do
    case p^ of
      #0:
        exit; // whole string was printable
      'A'..'Z',
      'a'..'z',
      '0'..'9',
      '''', '=', '(', ')', '+', ',', '-', '.', '/', ':', '?':
        inc(p);
    else
      break;
    end;
  result := ASN1_UTF8STRING; // need UTF-8 encoding
end;

function AsnText(const Text: RawUtf8): TAsnObject;
begin
  AsnTyped(pointer(Text), length(Text), AsnTypeText(pointer(Text)), result);
end;

function AsnIA5(const Text: RawUtf8): TAsnObject;
begin
  AsnTyped(pointer(Text), length(Text), ASN1_IA5STRING, result);
end;

function AsnUtf8(const Text: RawUtf8): TAsnObject;
begin
  AsnTyped(pointer(Text), length(Text), ASN1_UTF8STRING, result);
end;

function AsnBmp(const Text: RawUtf8): TAsnObject;
var
  tmp: TSynTempBuffer;
begin
  Unicode_FromUtf8(pointer(Text), length(Text), tmp);
  bswap16array(tmp.buf, tmp.len); // into BigEndian - tmp.len is in WideChars
  AsnTyped(tmp.buf, tmp.len shl 1, ASN1_BMPSTRING, result);
  tmp.Done;
end;

procedure AsnBmpToUtf8(var Dest: RawUtf8; p: pointer; len: PtrInt);
var
  tmp: TSynTempBuffer;
begin
  if len and 1 <> 0 then // len in bytes
    exit;
  tmp.Init(p, len);
  len := len shr 1;
  bswap16array(tmp.buf, len); // in-place LittleEndian conversion
  Unicode_ToUtf8(tmp.buf, len, Dest);
  tmp.Done;
end;

procedure AsnLatinToUtf8(var Dest: RawUtf8; p: pointer; len: PtrInt);
var
  i: PtrInt;
  tmp: TSynTempBuffer;
begin
  tmp.Init(len * 2); // convert to UTF-16
  for i := 0 to len - 1 do
    PWordArray(tmp.buf)[i] := PByteArray(p)[i]; // CP_LATIN1 maps UTF-16
  Unicode_ToUtf8(tmp.buf, len, Dest);
  tmp.Done;
end;

procedure AsnUnivToUtf8(var Dest: RawUtf8; p: pointer; len: PtrInt);
var
  i, n: PtrInt;
  c: cardinal;
  w: PWordArray;
  tmp: TSynTempBuffer;
begin
  if len and 3 <> 0 then // len in bytes
    exit;
  n := 0;
  w := tmp.Init(len); // max size with only UTF-16 surrogate pairs
  for i := 0 to (len shr 2) - 1 do
  begin
    c := bswap32(PCardinalArray(p)[i]);
    if (c > $10ffff) or
       ((c >= $d800) and
        (c <= $dfff)) then
      c := $fffd // invalid Unicode scalar
    else if c > $ffff then
    begin
      dec(c, $10000);
      w[n] := $d800 or (c shr 10); // encode as surrogate pairs
      inc(n);
      c := $dc00 or (c and $3ff);
    end;
    w[n] := c;
    inc(n);
  end;
  Unicode_ToUtf8(tmp.buf, n, Dest);
  tmp.Done;
end;

procedure SetAsnText(var Dest: RawUtf8; vt: integer; p: pointer; len: PtrInt);
var
  tmp: TTemp24;
begin
  if Dest <> '' then
    FastAssignNew(Dest);
  if len > 0 then
    case vt of
      ASN1_INT,
      ASN1_ENUM,
      ASN1_BOOL:
        FastSetString(Dest, StrInt64(@tmp[23], AsnDecInt(p, len)), @tmp[23]);
      ASN1_NULL:
        ;
      ASN1_BMPSTRING:
        AsnBmpToUtf8(Dest, p, len);
      ASN1_OBJID:
        AsnDecOidBuffer(p, len, Dest);
      ASN1_UNIVERSALSTRING:
        AsnUnivToUtf8(Dest, p, len);
      ASN1_NUMERICSTRING,
      ASN1_PRINTSTRING,
      ASN1_T61STRING,
      ASN1_IA5STRING:
        if IsAnsiCompatible(p, len) then
          FastSetString(Dest, p, len)
        else
          AsnLatinToUtf8(Dest, p, len);
    else
      // ASN1_UTF8STRING, ASN1_OCTSTR or unknown/ASN1_CL_CTR as raw bytes
      FastSetString(Dest, p, len);
    end;
end;

function AsnSafeOct(const Content: array of TAsnObject): TAsnObject;
var
  i: PtrInt;
  seq: RawByteString;
begin
  seq := AsnSeq(Content);
  result := AsnOctStr(seq);
  FillZero(seq);
  for i := 0 to high(Content) do // wipe temporary "const" memory buffers
    FillCharFast(pointer(Content[i])^, length(Content[i]), 0);
end;

procedure AsnAdd(var Data: TAsnObject; const Buffer: TAsnObject; AsnType: integer);
var
  tmp: TAsnObject;
  d: PtrInt;
begin
  AsnTyped(pointer(Buffer), length(Buffer), AsnType, tmp);
  d := length(Data);
  SetLength(Data, d + length(tmp));
  MoveFast(pointer(tmp)^, PByteArray(Data)[d], length(tmp));
end;

procedure AsnDecOidShort(Bin: PByte; Len: PtrInt; var Dest: ShortString);
var
  b: byte;
  x, y: cardinal;
begin // the longest OID described in the standard repository has 171 chars
  PCardinal(@Dest)^ := 0;
  if (Bin = nil) or
     (Len <= 0) then
    exit;
  while Len > 0 do
  begin
    if Bin^ = $80 then
    begin
      PCardinal(@Dest)^ := 0; // non-minimal encoding
      exit;
    end;
    x := 0;
    repeat
      x := x shl 7;
      b := Bin^;
      inc(Bin);
      inc(x, cardinal(b) and $7F);
      dec(Len);
      if (b and $80) = 0 then
        break;
      if (x and $fe000000 = 0) and // avoid 32-bit overflow (UUID are 128-bit!)
         (Len <> 0) then
        continue;
      PCardinal(@Dest)^ := 0; // invalid truncated input
      exit;
    until false;
    if Dest[0] = #0 then
    begin
      y := x div 40; // first byte = two first numbers modulo 40
      if y > 2 then
        y := 2;
      dec(x, y * 40);
      AppendShortByte(y, @Dest); // in range '0'..'39'
    end;
    {%H-}AppendShortCharSafe('.', Dest);
    AppendShortCardinal(x, Dest);
  end;
  if ord(Dest[0]) = high(Dest) then
    PCardinal(@Dest)^ := 0
  else
    Dest[ord(Dest[0]) + 1] := #0; // make ASCIIZ
end;

function AsnDecOidAdd(Bin: PByte; Len: PtrInt; var Dest: TSynTempAdder): boolean;
var
  tmp: ShortString;
begin
  AsnDecOidShort(Bin, Len, tmp);
  Dest.Addshort(tmp);
  result := tmp[0] <> #0;
end;

procedure AsnDecOidBuffer(Bin: PByte; Len: PtrInt; var Dest: RawUtf8);
var
  tmp: ShortString;
begin
  AsnDecOidShort(Bin, Len, tmp);
  FastSetString(Dest, @tmp[1], ord(tmp[0])); // last: Buffer may be = Dest
end;

procedure AsnDecOid(Pos, EndPos: PtrInt; const Buffer: TAsnObject; var Dest: RawUtf8);
begin
  AsnDecOidBuffer(@PByteArray(Buffer)[Pos - 1], EndPos - Pos, Dest);
end;

function AsnDecOidText(const Buffer: TAsnObject): RawUtf8;
begin
  AsnDecOidBuffer(pointer(Buffer), length(Buffer), result);
end;

function AsnDecOctStr(const input: RawByteString): RawByteString;
var
  pos: integer;
begin
  pos := 1;
  if AsnNextRaw(pos, input, result) <> ASN1_OCTSTR then
    result := input;
end;

function AsnDecHeader(var Pos: integer; const Buffer: TAsnObject;
  out AsnType, AsnSize: integer): boolean;
var
  vtype, len, p: integer;
  size: cardinal;
begin
  result := false;
  len := length(Buffer);
  if (Pos <= 0) or
     (Pos >= len) then // at least tag and length
    exit;
  vtype := ord(Buffer[Pos]);
  p := Pos + 1;
  size := AsnDecLen(p, Buffer);
  if (size > cardinal(len - (p - 1))) or
     ((vtype = ASN1_BITSTR) and
      (size = 0)) then
    exit; // no signed overflow or missing BIT STRING unused-bits byte
  Pos := p;
  AsnSize := size;
  AsnType := vtype;
  result := true;
end;

function AsnDecChunk(const der: RawByteString; exptyp: integer): boolean;
var
  pos, typ, siz: integer;
begin
  pos := 1;
  result := (der <> '') and
            AsnDecHeader(pos, der, typ, siz) and
            (typ = exptyp) and
            (pos + siz = length(der) + 1);
end;

function AsnNextInteger(var Pos: integer; const Buffer: TAsnObject;
  out ValueType: integer): Int64;
var
  asnsize: integer;
begin
  if AsnDecHeader(Pos, Buffer, ValueType, asnsize) and
     (ValueType in [ASN1_INT, ASN1_ENUM, ASN1_BOOL]) then
  begin
    result := AsnDecInt(@PByteArray(Buffer)[Pos - 1], asnsize);
    inc(Pos, asnsize);
  end
  else
  begin
    ValueType := ASN1_NULL;
    result := -1;
  end;
end;

function AsnNextInt32(var Pos: integer; const Buffer: TAsnObject;
  out Value: integer): integer;
begin
  Value := AsnNextInteger(Pos, Buffer, result);
end;

function AsnNextRaw(var Pos: integer; const Buffer: TAsnObject;
  var Value: RawByteString; IncludeHeader: boolean): integer;
var
  headpos, asnsize: integer;
begin
  FastAssignNew(Value);
  result := ASN1_NULL;
  headpos := Pos;
  if not AsnDecHeader(Pos, Buffer, result, asnsize) then
    exit;
  if result = ASN1_BITSTR then
  begin
    inc(Pos); // ignore bit length
    dec(asnsize);
  end;
  if IncludeHeader then
    Value := copy(Buffer, headpos, asnsize + Pos - headpos)
  else
    Value := copy(Buffer, Pos, asnsize);
  inc(Pos, asnsize);
end;

function AsnNextBuffer(var Input, Value: TAsnBuffer): integer;
var
  ilen, vlen, n: PtrInt;
  p: PByteArray;
begin // very optimized code
  result := ASN1_NULL;
  ilen := Input.Len;
  if (ilen < 2) or
     (Input.Data = nil) then
    exit;
  dec(ilen, 2);
  p := Input.Data;   // inlined AsnDecHeader()
  vlen := p[1];
  p := @p[2];
  if vlen > $7f then // $8x means x bytes of length
  begin
    vlen := vlen and $7f;
    if vlen <> 0 then
    begin
      if (vlen > SizeOf(n)) or
         (vlen > ilen) then
        exit; // truncated or wider than PtrInt
      dec(ilen, vlen);
      n := p[0];     // inlined bswapN()
      repeat
        p := @p[1];
        dec(vlen);
        if vlen = 0 then
          break;
        n := n shl 8;
        inc(n, p[0]);
      until false;
      vlen := n;
    end;
  end;
  if (PtrUInt(vlen) > PtrUInt(ilen)) or
     ((PByte(Input.Data)^ = ASN1_BITSTR) and
      (vlen = 0)) then
    exit; // avoid overflow or missing BIT STRING unused-bits byte
  dec(ilen, vlen);
  result := PByte(Input.Data)^; // return ASN.1 type on success
  Input.Data := @p[vlen];
  Input.Len := ilen;
  if result = ASN1_BITSTR then
  begin
    p := @p[1];      // ignore bit length
    dec(vlen);
  end;
  Value.Data := p;
  Value.Len := vlen;
end;

function AsnNextDer(var Input, Value: TAsnBuffer): integer;
var
  p: PByteArray;
  n: PtrInt;
begin
  result := ASN1_NULL;
  if (Input.Len < 2) or
     (Input.Data = nil) then
    exit;
  p := Input.Data;
  if p[1] > $7f then
  begin
    n := p[1] and $7f;
    if (n = 0) or
       (n > SizeOf(PtrInt)) or
       (n > Input.Len - 2) or
       (p[2] = 0) or
       ((n = 1) and
        (p[2] < $80)) then
      exit; // DER requires a definite length encoded in the fewest bytes
  end;
  result := AsnNextBuffer(Input, Value);
end;

procedure InitializeAsnName;
var
  a: TXAttrOs;
begin
  for a := succ(low(a)) to high(a) do
    AsnEncOidVar(XA_OID[a], XA_OID_ASN[a]);
end;

function AsnNameAttributeIndex(Bin: pointer; Len: PtrInt): PtrInt;
var
  p: PPUtf8Char;
begin
  p := @XA_OID_ASN[1];
  if Len > 0 then
    for result := 1 to high(XA_OID_ASN) do
      if (PStrLen(p^ - _STRLEN)^ = Len) and
         CompareMemSmall(p^, Bin, Len) then
        exit
      else
        inc(p);
  result := 0;
end;

function AsnSerialToHex(Bin: PByte; Len: PtrInt; Reverse: boolean): RawUtf8;
var
  step: PtrInt;
  tmp: TSynTempAdder;
begin
  result := '';
  if (Bin = nil) or
     (Len <= 0) then
    exit;
  step := 1;
  if Reverse then
  begin
    inc(Bin, Len - 1);
    step := -1;
  end;
  while (Len > 1) and
        (Bin^ = 0) do
  begin
    inc(Bin, step);
    dec(Len);
  end;
  tmp.Init;
  repeat
    tmp.AddByteHexUpper(Bin^);
    inc(Bin, step);
    dec(Len);
  until Len = 0;
  tmp.Done(result);
end;

procedure XNameRfc4514(var tmp: TSynTempAdder; p, pend: PUtf8Char;
  Rfc2253: boolean);
var
  c: AnsiChar;
  trailingspaces: integer;
  first: PUtf8Char;
begin
  if Rfc2253 then
  begin
    // X509_NAME_print_ex(RFC2253 and not ESC_MSB): only the first/last
    // space is escaped, controls use uppercase hex, and UTF-8 is preserved
    first := p;
    while p < pend do
    begin
      c := p^;
      if (c < ' ') or
         (c = #127) then
      begin
        tmp.Add('\');
        tmp.AddByteHexUpper(byte(c));
      end
      else
      begin
        if (c in ASN1_NAME_ESC) or
           ((p = first) and
            (c in [' ', '#'])) or
           ((p = pend - 1) and
            (c = ' ')) then
          tmp.Add('\');
        tmp.Add(c);
      end;
      inc(p);
    end;
    exit;
  end;
  trailingspaces := 0;
  while (p < pend) and
        (pend[-1] = ' ') do
  begin
    dec(pend);
    inc(trailingspaces);   // escaped eventually below
  end;
  if (p < pend) and
     (p^ = '#') then
    tmp.AddDirect('\')     // escape one leading #
  else
    while (p < pend) and
          (p^ = ' ') do
    begin
      tmp.AddDirect('\', ' ');
      inc(p);              // escape leading spaces
      if p = pend then
        break;
    end;
  while p < pend do
  begin
    if p^ < ' ' then
    begin
      tmp.AddDirect('\');   // \xx control char
      tmp.AddByteHex(ord(p^));
    end
    else
    begin
      if p^ in ASN1_NAME_ESC then
        tmp.AddDirect('\'); // escape , + " \ < > ;
      tmp.Add(p^);          // assume UTF-8
    end;
    inc(p);
  end;
  while trailingspaces > 0 do
  begin
    tmp.AddShort('\ ');    // escape trailing spaces
    dec(trailingspaces);
  end;
end;

// decode just the Name with our existing bounded DER reader: do not construct
// a TX509 or ICryptCert (its signature/key algorithm is irrelevant here)
function XNameAsRfc2253(const Der: TAsnObject): RawUtf8;
var
  input, seq, rdn, entry, oid, value, raw: TAsnBuffer;
  rdns, entries: array of TAsnBuffer;
  i, k, typ, rdns_, entries_: PtrInt;
  xa: PtrInt;
  text: RawUtf8;
  tmp: TSynTempAdder;
begin
  FastAssignNew(result);
  input.Data := pointer(Der);
  input.Len := length(Der);
  if (AsnNextDer(input, seq) <> ASN1_SEQ) or
     (input.Len <> 0) then
    exit;
  // match OpenSSL XN_FLAG_DN_REV: traverse the Name in reverse entry order
  rdns_ := 0;
  while seq.Len > 0 do
  begin
    if (AsnNextDer(seq, rdn) <> ASN1_SETOF) or
       (rdn.Len = 0) then
      exit;
    if rdns_ = length(rdns) then
      SetLength(rdns, NextGrow(rdns_));
    rdns[rdns_] := rdn;
    inc(rdns_);
  end;
  dec(rdns_);
  tmp.Init;
  try
    for i := rdns_ downto 0 do // reverse order
    begin
      rdn := rdns[i];
      if i <> rdns_ then
        tmp.Add(',');
      entries_ := 0;
      while rdn.Len > 0 do
      begin
        if AsnNextDer(rdn, entry) <> ASN1_SEQ then
          exit;
        if entries_ = length(entries) then
          SetLength(entries, NextGrow(entries_));
        entries[entries_] := entry;
        inc(entries_);
      end;
      dec(entries_);
      // preserve the multivalued RDN grouping, reversing its entry order too
      for k := entries_ downto 0 do
      begin
        entry := entries[k];
        if (AsnNextDer(entry, oid) <> ASN1_OBJID) or
           (oid.Len = 0) then
          exit;
        raw := entry; // keep the entire value TLV for unknown attributes/types
        typ := AsnNextDer(entry, value);
        if (entry.Len <> 0) or
           (entry.Data = raw.Data) then
          exit;
        if k <> entries_ then
          tmp.Add('+');
        xa := AsnNameAttributeIndex(oid.Data, oid.Len);
        if xa = 0 then
        begin
          if not AsnDecOidAdd(oid.Data, oid.Len, tmp) then
            exit; // invalid OID
        end
        else
          tmp.Add(XA_TEXT[xa]);
        tmp.Add('=');
        if (xa = 0) or
           (typ > 255) or
           not (byte(typ) in ASN1_TEXT) then
        begin
          tmp.Add('#');
          while raw.Len > 0 do
          begin
            tmp.AddByteHexUpper(PByte(raw.Data)^);
            inc(PByte(raw.Data));
            dec(raw.Len);
          end;
        end
        else
        begin
          SetAsnText(text, typ, value.Data, value.Len);
          XNameRfc4514(tmp, pointer(text), PUtf8Char(pointer(text)) + length(text),
            {Rfc2253=}true);
        end;
      end;
    end;
    if not Assigned(DoValidUtf8) or // from mormot.core.unicode.pas
       DoValidUtf8(tmp.Buffer, tmp.Size) then
      tmp.Done(result);
  finally
    tmp.Store.Done;
  end;
end;

function AsnNextBuffer(var Pos: integer; const Buffer: TAsnObject;
  var Value: TAsnBuffer): integer;
var
  p: PtrInt;
  input: TAsnBuffer;
begin
  if (Pos <= 0) or
     (Pos > length(Buffer)) then
    result := ASN1_NULL
  else
  begin
    p := Pos - 1;
    input.Data := @PByteArray(Buffer)[p];
    input.Len := PStrLen(PAnsiChar(pointer(Buffer)) - _STRLEN)^ - p;
    result := AsnNextBuffer(Input, Value);
    Pos := PStrLen(PAnsiChar(pointer(Buffer)) - _STRLEN)^ - input.Len + 1;
  end;
end;

function AsnNextBuffer(var Input: TAsnBuffer; const Value: PAsnObject): integer;
var
  v: TAsnBuffer;
begin // same logic than AsnNext() below
  result := AsnNextBuffer(Input, v);
  if result = ASN1_NULL then
    exit;
  if Value <> nil then
    // decode into Value^ - use AsnNextBuffer(TAsnBuffer) to avoid decoding
    SetAsnText(PRawUtf8(Value)^, result, v.Data, v.Len);
  if (result and ASN1_CL_CTR) = 0 then
    exit;
  // constructed (e.g. SEQ/SETOF): keep Input position just after header
  dec(PByte(Input.Data), v.Len);
  inc(Input.Len, v.Len);
end;

function AsnNext(var Pos: integer; const Buffer: TAsnObject;
  Value: PRawByteString; CtrEndPos: PInteger): integer;
var
  asnsize: integer;
begin
  if Value <> nil then
    FastAssignNew(Value^);
  result := ASN1_NULL;
  if not AsnDecHeader(Pos, Buffer, result, asnsize) then
    exit;
  if CtrEndPos <> nil then
    CtrEndPos^ := Pos + asnsize;
  if Value <> nil then
    // decode into Value^ - use AsnNextRaw() to avoid decoding
    SetAsnText(PRawUtf8(Value)^, result, @PByteArray(Buffer)[Pos - 1], asnsize);
  if (result and ASN1_CL_CTR) = 0 then
    // only constructed (e.g. SEQ/SETOF) keep Pos just after header
    inc(Pos, asnsize);
end;

function AsnNextBigInt(var Pos: integer; const Buffer: TAsnObject;
  out Value: RawByteString): boolean;
begin
  result := AsnNextRaw(Pos, Buffer, Value) = ASN1_INT;
  if result then
    while (Value <> '') and
          (Value[1] = #0) do
      delete(Value, 1, 1);
end;

procedure AsnNextInit(var Pos: TIntegerDynArray; Count: PtrInt);
var
  i: PtrInt;
begin
  SetLength(Pos, Count);
  for i := 0 to Count - 1 do
    Pos[i] := 1;
end;

function AsnAddItem(var Arr: TAsnObjects; const Value: TAsnObject): PtrInt;
begin
  result := length(Arr);
  SetLength(Arr, result + 1);
  Arr[result] := Value;
end;

function IsBinaryString(var Value: RawByteString): boolean;
var
  n: PtrInt;
begin
  result := true;
  for n := 1 to length(Value) do
    case ord(Value[n]) of
      0:
        if (n = 1) or
           (n <> length(value)) then
          exit
        else
          // consider null-terminated strings as non-binary, but truncate
          FakeLength(Value, n - 1);
      1..8, // consider TAB (#9) char as text
      10..31:
        exit;
    end;
  result := false;
end;

procedure DumpClass(at: integer; var w: TSynTempAdder);
begin
  if at and ASN1_CL_APP <> 0 then
    w.AddShort('APP ');
  if at and ASN1_CL_CTX <> 0 then
    w.AddShort('CTX ');
  if at and ASN1_CL_PRI = ASN1_CL_PRI then
    w.AddShort('PRI ');
  if at < ASN1_CL_APP then
    w.AddShort('unknown')
  else
    w.AddByteHex(at and $0f);
end;

function AsnDump(const Value: TAsnObject): RawUtf8;
var
  i, at, x, indent, ilcount: integer;
  n: PtrInt;
  s: RawByteString;
  il: TIntegerDynArray;
  w: TSynTempAdder;
begin
  w.Init;
  try
    i := 1;
    ilcount := 0;
    indent := 0;
    while i < length(Value) do
    begin
      for n := ilcount - 1 downto 0 do
        if il[n] <= i then
        begin
          DeleteInteger(il, ilcount, n);
          dec(indent, 2);
        end;
      at := AsnNext(i, Value, @s);
      w.AddChars(' ', indent);
      w.AddDirect('$');
      w.AddByteHex(at);
      if (at and ASN1_CL_CTR) <> 0 then
      begin
        w.Add(' ');
        case at of
          ASN1_SEQ:
            w.AddShort('SEQ');
          ASN1_SETOF:
            w.AddShort('SETOF');
        else
          DumpClass(at, w);
        end;
        x := length(s);
        w.AddShort(' CTR: length ');
        w.AddU(x);
        inc(indent, 2);
        AddInteger(il, ilcount, x + i - 1);
      end
      else
      begin
        w.AddDirect(' ');
        case at of
          // base ASN.1 types
          ASN1_BOOL:
            w.AddShort('BOOL');
          ASN1_INT:
            w.AddShort('INT');
          ASN1_BITSTR:
            w.AddShort('BITSTR');
          ASN1_OCTSTR:
            w.AddShort('OCTSTR');
          ASN1_NULL:
            w.AddShort('NULL');
          ASN1_OBJID:
            w.AddShort('OBJID');
          ASN1_ENUM:
            w.AddShort('ENUM');
          ASN1_UTF8STRING:
            w.AddShort('UTF8');
          ASN1_PRINTSTRING:
            w.AddShort('PRINT');
          ASN1_IA5STRING:
            w.AddShort('IA5');
          ASN1_UTCTIME:
            w.AddShort('UTC');
          ASN1_GENTIME:
            w.AddShort('GEN');
          ASN1_BMPSTRING:
            w.AddShort('BMP');
        else
          DumpClass(at, w);
        end;
        w.AddDirect(':', ' ');
        if at = ASN1_BITSTR then
          for n := 1 to length(s) do
            w.AddByteHex(ord(s[n]))
        else if IsBinaryString(s) then
        begin
          w.AddShort('binary len=');
          w.AddU(length(s));
          w.AddDirect(' ');
          w.AddEscape(pointer(s), length(s));
        end
        else if at in ASN1_NUMBERS then
          w.Add(s) // not quoted value
        else if PosExChar('"', s) = 0 then
        begin
          w.AddDirect('"');
          w.Add(s);
          w.AddDirect('"');
        end
        else
        begin
          w.AddDirect('''');
          w.Add(s); // alternate output layout for quoted text
          w.AddDirect('''');
        end;
      end;
      w.AddShort(CRLF); // adapted to the current console output
    end;
  finally
    w.Done(result);
  end;
end;


{ ****************** Operating System Certificates Operation }

{$ifdef OSWINDOWS}

function _GetSystemStoreAsPem(CertStore: TSystemCertificateStore): RawUtf8;
var
  store: TWinCertStore; // use our thing Windows API wrapper
begin
  FastAssignNew(result);
  store := TWinCertStore.Create(CertStore);
  try
    while store.Next do
      with store.Context^ do
        WinCryptBinaryAppendAsText(pbCertEncoded, cbCertEncoded, result);
  finally
    store.Free;
  end;
end;

{$else}

procedure AddFolderStoreAsPem(const Folders: array of TFileName; var Pem: RawUtf8);
var
  files: TRawUtf8DynArray;
  f: PtrInt;
begin
  files := TRawUtf8DynArray(StringFromFolders(Folders));
  for f := 0 to length(files) - 1 do
    if (PosEx('-----BEGIN', files[f]) <> 0) and
       IsAnsiCompatible(files[f]) and
       (PosEx(files[f], Pem) = 0) then // append PEM files once
      Pem := Join([Pem, #10, files[f]]);
end;

function _GetSystemStoreAsPem(CertStore: TSystemCertificateStore): RawUtf8;
begin
  FastAssignNew(result);
  // see https://go.dev/src/crypto/x509/root_unix.go as reference
  case CertStore of
    scsRoot: // trusted roots
      {$ifdef OSANDROID}
      AddFolderStoreAsPem(['/system/etc/security/cacerts'], result);
      {$else}
      result := StringFromFirstFile([
        {$ifdef OSLINUX}
        '/etc/ssl/certs/ca-certificates.crt',                // Debian/Gentoo
        '/etc/pki/tls/certs/ca-bundle.crt',                  // Fedora/RHEL 6
        '/etc/ssl/ca-bundle.pem',                            // OpenSUSE
        '/etc/pki/tls/cacert.pem',                           // OpenELEC
        '/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem', // CentOS/RHEL 7
        '/etc/ssl/cert.pem'                                  // Alpine Linux
        {$else}
        '/usr/local/etc/ssl/cert.pem',                       // FreeBSD
        '/etc/ssl/cert.pem',                                 // OpenBSD
        '/usr/local/share/certs/ca-root-nss.crt',            // DragonFly
        '/etc/openssl/certs/ca-certificates.crt'             // NetBSD
        {$endif OSLINUX}
        ]);
      {$endif OSANDROID}
    scsCA: // intermediate certificates - may contain duplicates from scsRoot
      AddFolderStoreAsPem([
        {$ifdef OSLINUXANDROID}
        '/etc/ssl/certs',         // Debian/SLES10/SLES11
        '/etc/pki/tls/certs'      // Fedora/RHEL
        {$else}
        '/etc/ssl/certs',         // FreeBSD 12.2+
        '/usr/local/share/certs', // FreeBSD
        '/etc/openssl/certs'      // NetBSD
        {$endif OSLINUXANDROID}
        ], result);
  end;
end;

{$endif OSWINDOWS}

var
  _OneSystemStoreAsPem: array[TSystemCertificateStore] of TCachedValue;
  _PemLocalFile: TCachedValue;

function GetOneSystemStoreAsPem(CertStore: TSystemCertificateStore;
  FlushCache: boolean): RawUtf8;
begin
  _OneSystemStoreAsPem[CertStore].Cache(@_GetSystemStoreAsPem,
    pointer(CertStore), 8, result, FlushCache); // every 2^8=256 sec = 4 min
end;

function _GetPemLocalFile(dummy: pointer): RawUtf8;
var
  fn: TFileName;
begin
  // load from a file, bounded within the application or from env variable
  FastAssignNew(result);
  fn := GetSystemStoreAsPemLocalFile;
  if fn <> '' then
    {$ifdef OSPOSIX}
    if fn[1] = '/' then // full /posix/path
    {$else}
    if fn[2] = ':' then // 'C:\path\to\file.pem'
    {$endif OSPOSIX}
      result := StringFromFile(fn)
    else
      result := StringFromFile(Executable.ProgramFilePath + fn);
  if result = '' then
    result := StringFromFile(GetSystemEnvString('SSL_CA_CERT_FILE'));
end;

function GetSystemStoreAsPem(CertStores: TSystemCertificateStores;
  FlushCache, OnlySystemStore: boolean): RawUtf8;
var
  s: TSystemCertificateStore;
  v: RawUtf8;
begin
  FastAssignNew(result);
  // system store may be overriden by a (cached) custom file or SSL_CA_CERT_FILE
  if not OnlySystemStore then
    _PemLocalFile.Cache(@_GetPemLocalFile, nil, {shr=}8, result, FlushCache);
  if result = '' then
    // append the POSIX / Windows specific OS stores (also cached)
    for s := low(s) to high(s) do
      if s in CertStores then
      begin
        v := GetOneSystemStoreAsPem(s, FlushCache);
        if v <> '' then
          result := Join([result, v, #13#10]);
      end;
end;

function IsCertValidDate(TimeUtc, NotAfter, NotBefore: TDateTime): boolean;
begin
  if TimeUtc = 0 then
    TimeUtc := NowUtc;
  result := ((NotAfter <= 0) or
             (TimeUtc <= NotAfter  + CERT_DEPRECATION_THRESHOLD)) and
            ((NotBefore <= 0) or
             (TimeUtc + CERT_DEPRECATION_THRESHOLD >= NotBefore));
end;

procedure SymmetricEncrypt(key: cardinal; var data: RawByteString);
begin
  if data = '' then
    exit; // nothing to cypher
  {$ifdef FPC}
  UniqueString(data); // @data[1] won't call UniqueString() under FPC :(
  {$endif FPC}
  SymmetricEncrypt(key, @data[1], length(data));
end;

procedure SymmetricEncrypt(key: PtrUInt; data: PCardinal; len: PtrInt); overload;
var
  i: PtrInt;
  tab: PCardinalArray;
begin
  tab := pointer(crc32ctab); // use first 4KB of this lazy-generated table
  key := key xor PtrUInt(len);
  for i := 0 to (len shr 2) - 1 do
  begin
    key := key xor tab[(PtrUInt(i) xor key) and 1023];
    data^ := data^ xor key; // 32-bit loop
    inc(data);
  end;
  for i := 0 to (len and 3) - 1 do // trailing 1..3 bytes from tab[17..136]
    PByteArray(data)^[i] := PByteArray(data)^[i] xor key xor tab[17 shl i];
end;


{ ****************** Windows API Specific Security Types and Functions }

{$ifdef OSWINDOWS}

{ TWinCryptoApi }

function TWinCryptoApi.Available: boolean;
begin
  if not Tested then
    Resolve;
  result := Assigned(AcquireContextA);
end;

procedure TWinCryptoApi.Resolve;
const
  NAMES: array[0..7] of PAnsiChar = (
    'CryptAcquireContextA',
    'CryptReleaseContext',
    'CryptImportKey',
    'CryptSetKeyParam',
    'CryptDestroyKey',
    'CryptEncrypt',
    'CryptDecrypt',
    'ConvertSecurityDescriptorToStringSecurityDescriptorA');
var
  p: PPointer;
  i: PtrInt;
begin
  Tested := true;
  Handle := GetModuleHandle(advapi32);
  if Handle <> 0 then
  begin
    p := @@AcquireContextA;
    for i := 0 to high(NAMES) do
    begin
      p^ := LibraryResolve(Handle, NAMES[i]);
      if p^ = nil then
      begin
        PPointer(@@AcquireContextA)^ := nil;
        break;
      end;
      inc(p);
    end;
  end;
end;


{ TWinBCryptApi }

function TWinBCryptApi.Available: boolean;
begin
  if not Tested then
    Resolve;
  result := Assigned(OpenAlgorithmProvider);
end;

procedure TWinBCryptApi.Resolve;
const
  NAMES: array[0..15] of PAnsiChar = (
    'BCryptOpenAlgorithmProvider',
    'BCryptCloseAlgorithmProvider',
    'BCryptGenerateKeyPair',
    'BCryptSetProperty',
    'BCryptFinalizeKeyPair',
    'BCryptImportKeyPair',
    'BCryptExportKey',
    'BCryptDestroyKey',
    'BCryptSignHash',
    'BCryptVerifySignature',
    'BCryptGetProperty',
    'BCryptGenerateSymmetricKey',
    'BCryptDecrypt',
    'BCryptDeriveKeyPBKDF2', // Windows 7+
    'BCryptEncapsulate',  // Windows 11 24H2+ APIs
    'BCryptDecapsulate');
  OPTIONAL = 13;
var
  p: PPointer;
  i: PtrInt;
begin
  Handle := LibraryOpen('bcrypt.dll'); // not available on XP
  if Handle <> 0 then
  begin
    p := @@OpenAlgorithmProvider;
    for i := 0 to high(NAMES) do
    begin
      p^ := LibraryResolve(Handle, NAMES[i]);
      if (p^ = nil) and
         (i < OPTIONAL) then
      begin
        PPointer(@@OpenAlgorithmProvider)^ := nil;
        break;
      end;
      inc(p);
    end;
  end;
  Tested := true; // should be set last
end;


{ TWinNCryptApi }

function TWinNCryptApi.Load(RaiseExceptionOnFailure: ExceptionClass): boolean;
const
  NAMES: array[0 .. 15] of PAnsiChar = (
    'OpenStorageProvider',
    'OpenKey',
    'CreatePersistedKey',
    'GetProperty',
    'SetProperty',
    'FinalizeKey',
    'DeleteKey',
    'FreeObject',
    'SignHash',
    'Decrypt',
    '?ProtectSecret', // Win8+ APIs
    '?UnprotectSecret',
    '?CloseProtectionDescriptor',
    '?ImportKey',
    '?Decapsulate', // Windows 11 PQC-capable ncrypt.dll
    nil);
begin
  result := (OSVersion >= wVista) and
            not (wsWeakCng in WindowsSpecs) and
            TryLoadResolve(['ncrypt.dll'], 'NCrypt', @NAMES,
              @@OpenStorageProvider, RaiseExceptionOnFailure);
end;

const
  SDDL_REVISION_1 = 1;
  ALL_INFO = OWNER_SECURITY_INFORMATION or GROUP_SECURITY_INFORMATION or
             DACL_SECURITY_INFORMATION  or SACL_SECURITY_INFORMATION;

function TWinCryptoApi.SecurityDescriptorToText(sd: pointer; out text: RawUtf8): boolean;
var
  txt: PAnsiChar;
begin
  result := false;
  txt := nil;
  if (sd = nil) or
     not Available or
     not ConvertSecurityDescriptorToStringSecurityDescriptorA(
       sd, SDDL_REVISION_1, ALL_INFO, txt, nil) then
    exit;
  FastSetString(text, txt, StrLen(txt));
  LocalFree(txt);
  result := true;
end;


{ Direct Access to Other Security-Related Windows API }

type
  {$ifdef FPC}
  {$packrecords C} // mandatory under Win64
  {$endif FPC}
  DATA_BLOB = record
    cbData: DWord;
    pbData: PAnsiChar;
  end;
  PDATA_BLOB = ^DATA_BLOB;
  {$ifdef FPC}
  {$packrecords DEFAULT}
  {$endif FPC}

function CryptProtectData(const DataIn: DATA_BLOB; szDataDescr: PWideChar;
  OptionalEntropy: PDATA_BLOB; Reserved, PromptStruct: pointer; dwFlags: DWord;
  var DataOut: DATA_BLOB): BOOL;
    stdcall; external crypt32;

function CryptUnprotectData(const DataIn: DATA_BLOB; szDataDescr: PWideChar;
  OptionalEntropy: PDATA_BLOB; Reserved, PromptStruct: pointer; dwFlags: DWord;
  var DataOut: DATA_BLOB): BOOL;
    stdcall; external crypt32;

function CryptDataForCurrentUserDPAPI(const Data, AppSecret: RawByteString;
  Encrypt: boolean): RawByteString;
var
  src, dst, ent: DATA_BLOB;
  e: PDATA_BLOB;
  ok: boolean;
begin
  if wsWeakDpApi in WindowsSpecs then // PRISM/Wine seem inconsistent about it
  begin
    result := Data;
    SymmetricEncrypt(crc32cHash(AppSecret), result); // weak but consistent
    exit; // only used internally by read_h as mean of obfuscation
  end;
  src.pbData := pointer(Data);
  src.cbData := length(Data);
  if AppSecret <> '' then
  begin
    ent.pbData := pointer(AppSecret);
    ent.cbData := length(AppSecret);
    e := @ent;
  end
  else
    e := nil;
  if Encrypt then
    ok := CryptProtectData(
      src, nil, e, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, dst)
  else
    ok := CryptUnprotectData(
      src, nil, e, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, dst);
  if ok then
  begin
    FastSetRawByteString(result, dst.pbData, dst.cbData);
    LocalFree(dst.pbData);
  end
  else
    FastAssignNew(result);
end;

procedure WinCryptBinaryAppendAsText(Data: pointer; DataLen: cardinal;
  var Text: RawUtf8; Flags: cardinal);
var
  len: cardinal;
  tmp: TSynTempBuffer;
begin
  if (Data = nil) or
     (DataLen = 0) then
    exit;
  len := tmp.Init; // try once with our 4KB stack buffer
  if not CryptBinaryToStringA(Data, DataLen, Flags, tmp.buf, len) then
  begin
    if GetLastError <> ERROR_MORE_DATA then
      exit;
    tmp.Init(len); // allocate a big enough buffer
    if not CryptBinaryToStringA(Data, DataLen, Flags, tmp.buf, len) then
      len := 0;    // append nothing on error, but eventual tmp.Done
  end;
  AppendBufferToUtf8(tmp.buf, len, Text);
  tmp.Done;
end;

function WinCryptTextToBinary(const Pem: RawUtf8; Flags: cardinal): RawByteString;
var
  l, len: cardinal;
  tmp: TSynTempBuffer;
begin
  FastAssignNew(result);
  l := length(Pem);
  if l = 0 then
    exit;
  len := tmp.Init; // try once with our 4KB stack buffer
  if not CryptStringToBinaryA(pointer(Pem), l, Flags, tmp.buf, len, nil, nil) then
  begin
    if GetLastError <> ERROR_MORE_DATA then
      exit;
    tmp.Init(len); // allocate a big enough buffer
    if not CryptStringToBinaryA(pointer(Pem), l, Flags, tmp.buf, len, nil, nil) then
      len := 0;    // return nothing on error, but eventual tmp.Done
  end;
  FastSetRawByteString(result, tmp.buf, len);
  tmp.Done;
end;


{ Windows PEM and PKCS#8 helpers }

const
  WIN_PEM_BEGIN = '-----BEGIN ';
  WIN_PEM_CERT = 'CERTIFICATE';
  WIN_MAX_PBKDF2_ROUNDS = 10000000;
  WIN_OID_RSA = '1.2.840.113549.1.1.1';
  WIN_OID_EC = '1.2.840.10045.2.1';
  WIN_OID_PBES2 = '1.2.840.113549.1.5.13';
  WIN_OID_PBKDF2 = '1.2.840.113549.1.5.12';

procedure WinPemCheck(const Api: ShortString; Status: integer);
begin
  if Status <> NO_ERROR then
    raise EOSSecurity.CreateFmt('%s failed: 0x%.8x', [Api, cardinal(Status)]);
end;

procedure WinPemCheckBool(const Api: ShortString; Ok: BOOL);
begin
  if not Ok then
    raise EOSSecurity.CreateFmt('%s failed: 0x%.8x', [Api, GetLastError]);
end;

procedure WinPemInvalid(const What: ShortString);
begin
  raise EOSSecurity.CreateFmt('Invalid or unsupported PEM %s', [What]);
end;

procedure WinPemSkip(const Pem: RawByteString; var Pos: PtrInt);
begin
  while (Pos <= length(Pem)) and
        (Pem[Pos] in [#9, #10, #13, ' ']) do
    inc(Pos);
end;

// decode exactly one block into an owned buffer, without copying private PEM
// text into a temporary string: only the short, public label is copied
function WinCryptPemNext(const Pem: RawByteString; var Pos: PtrInt;
  out LabelText: RawUtf8; out Der: RawByteString): boolean;
var
  start, ending, labelEnd: PtrInt;
  footer: RawUtf8;
  len: cardinal;
begin
  result := false;
  WinPemSkip(Pem, Pos);
  if Pos > length(Pem) then
    exit;
  if PosEx(WIN_PEM_BEGIN, Pem, Pos) <> Pos then
    WinPemInvalid('header');
  start := Pos + length(WIN_PEM_BEGIN);
  labelEnd := PosEx('-----', Pem, start);
  if (labelEnd <= start) or
     (labelEnd - start > 32) then
    WinPemInvalid('label');
  LabelText := copy(Pem, start, labelEnd - start);
  footer := '-----END ' + LabelText + '-----';
  start := labelEnd + 5;
  ending := PosEx(footer, Pem, start);
  if ending <= start then
    WinPemInvalid('footer');
  len := 0;
  WinPemCheckBool('CryptStringToBinaryA(size)', CryptStringToBinaryA(
    @Pem[start], ending - start,
    CRYPT_STRING_BASE64 or CRYPT_STRING_STRICT, nil, len, nil, nil));
  if len = 0 then
    WinPemInvalid('empty block');
  SetLength(Der, len);
  WinPemCheckBool('CryptStringToBinaryA', CryptStringToBinaryA(
    @Pem[start], ending - start, CRYPT_STRING_BASE64 or
    CRYPT_STRING_STRICT, pointer(Der), len, nil, nil));
  SetLength(Der, len);
  Pos := ending + length(footer);
  result := true;
end;

// CryptDecodeObjectEx writes both the decoded structure and its referenced
// data into Buf: do not copy or resize this buffer while using its pointers
function WinPemDecode(Kind: cardinal; Data: pointer; Len: cardinal;
  out Buf: RawByteString): boolean;
var
  size: cardinal;
begin
  size := 0;
  result := (Data <> nil) and
            (Len <> 0) and
            CryptDecodeObjectEx(X509_ASN_ENCODING or PKCS_7_ASN_ENCODING,
              PAnsiChar(PtrUInt(Kind)), Data, Len, 0, nil, nil, size);
  if not result or
     (size = 0) then
  begin
    result := false;
    exit;
  end;
  SetLength(Buf, size);
  result := CryptDecodeObjectEx(X509_ASN_ENCODING or PKCS_7_ASN_ENCODING,
    PAnsiChar(PtrUInt(Kind)), Data, Len, 0, nil, pointer(Buf), size);
  if not result then
    FillZero(Buf);
end;

procedure WinPemDecodeBlob(Kind: cardinal; const Blob: CRYPTOAPI_BLOB;
  out Buf: RawByteString);
begin
  if not WinPemDecode(Kind, Blob.pbData, Blob.cbData, Buf) then
    WinPemInvalid('ASN.1 parameters');
end;

function WinPemInteger(const Blob: CRYPTOAPI_BLOB): integer;
var
  size: cardinal;
begin
  size := SizeOf(result);
  WinPemCheckBool('CryptDecodeObjectEx(integer)', CryptDecodeObjectEx(
    X509_ASN_ENCODING, PAnsiChar(PtrUInt(X509_INTEGER)), Blob.pbData,
    Blob.cbData, 0, nil, @result, size));
end;

// decrypt PBES2/PBKDF2/AES-CBC using Windows, including the default encrypted
// PKCS#8 emitted by mORMot and OpenSSL: no mormot.crypt.* unit needed here
function WinCryptDecryptPkcs8(const Der: RawByteString;
  const Password: SpiUtf8): RawByteString;
var
  enc, pbes, kdf, cipher, params, salt, iv, prf, secret, keyobj, plain: RawByteString;
  e: PWinEncryptedPrivateKeyInfo;
  s, p: PWinSequence;
  hash, mode: SynUnicode;
  oid: RawUtf8;
  iterations, keylen, n: integer;
  hmac, aes: BCRYPT_ALG_HANDLE;
  key: BCRYPT_KEY_HANDLE;
  size, outlen: cardinal;
begin
  result := '';
  hmac := nil;
  aes := nil;
  key := nil;
  try
    if (OSVersion < wSeven) or
       not WinPemDecode(PKCS_ENCRYPTED_PRIVATE_KEY_INFO,
         pointer(Der), length(Der), enc) then
      WinPemInvalid('encrypted PKCS#8');
    e := pointer(enc);
    if RawUtf8(e^.Algorithm.pszObjId) <> WIN_OID_PBES2 then
      WinPemInvalid('encrypted key (expected PBES2)');
    WinPemDecodeBlob(X509_SEQUENCE_OF_ANY, e^.Algorithm.Parameters, pbes);
    s := pointer(pbes);
    if s^.Count <> 2 then
      WinPemInvalid('PBES2 parameters');
    WinPemDecodeBlob(X509_ALGORITHM_IDENTIFIER, s^.Items^[0], kdf);
    WinPemDecodeBlob(X509_ALGORITHM_IDENTIFIER, s^.Items^[1], cipher);
    if RawUtf8(PWinAlgorithmIdentifier(pointer(kdf))^.pszObjId) <> WIN_OID_PBKDF2 then
      WinPemInvalid('PBES2 key derivation (expected PBKDF2)');
    WinPemDecodeBlob(X509_SEQUENCE_OF_ANY,
      PWinAlgorithmIdentifier(pointer(kdf))^.Parameters, params);
    p := pointer(params);
    if (p^.Count < 2) or
       (p^.Count > 4) then
      WinPemInvalid('PBKDF2 parameters');
    WinPemDecodeBlob(X509_OCTET_STRING, p^.Items^[0], salt);
    iterations := WinPemInteger(p^.Items^[1]);
    if (iterations <= 0) or
       (iterations > WIN_MAX_PBKDF2_ROUNDS) or
       (PWinDataBlob(pointer(salt))^.cbData = 0) then
      WinPemInvalid('PBKDF2 salt/iterations');
    oid := RawUtf8(PWinAlgorithmIdentifier(pointer(cipher))^.pszObjId);
    keylen := 16;
    if oid <> '2.16.840.1.101.3.4.1.2' then
      if oid = '2.16.840.1.101.3.4.1.22' then
        keylen := 24
      else if oid = '2.16.840.1.101.3.4.1.42' then
        keylen := 32
      else
        WinPemInvalid('PBES2 cipher (expected AES-CBC)');
    n := 2;
    if (p^.Count > 2) and
       (p^.Items^[2].cbData <> 0) and
       (p^.Items^[2].pbData^[0] = 2) then
    begin
      if WinPemInteger(p^.Items^[2]) <> keylen then
        WinPemInvalid('PBKDF2 key length');
      inc(n);
    end;
    hash := 'SHA1'; // PBKDF2's default PRF
    if cardinal(n) < p^.Count then
    begin
      WinPemDecodeBlob(X509_ALGORITHM_IDENTIFIER, p^.Items^[n], prf);
      oid := RawUtf8(PWinAlgorithmIdentifier(pointer(prf))^.pszObjId);
      if oid = '1.2.840.113549.2.7' then
        hash := 'SHA1'
      else if oid = '1.2.840.113549.2.9' then
        hash := 'SHA256'
      else if oid = '1.2.840.113549.2.10' then
        hash := 'SHA384'
      else if oid = '1.2.840.113549.2.11' then
        hash := 'SHA512'
      else
        WinPemInvalid('PBKDF2 PRF');
      inc(n);
    end;
    if cardinal(n) <> p^.Count then
      WinPemInvalid('PBKDF2 trailing parameters');
    WinPemDecodeBlob(X509_OCTET_STRING,
      PWinAlgorithmIdentifier(pointer(cipher))^.Parameters, iv);
    if (PWinDataBlob(pointer(iv))^.cbData <> 16) or
       (e^.EncryptedKey.cbData = 0) or
       ((e^.EncryptedKey.cbData and 15) <> 0) then
      WinPemInvalid('AES-CBC IV/ciphertext');
    if not WinBCrypt.Available or
       not Assigned(WinBCrypt.DeriveKeyPBKDF2) then
      WinPemInvalid('PBKDF2 unavailable');
    WinPemCheck('BCryptOpenAlgorithmProvider(HMAC)', WinBCrypt.OpenAlgorithmProvider(
      hmac, pointer(hash), nil, BCRYPT_ALG_HANDLE_HMAC_FLAG));
    SetLength(secret, keylen);
    WinPemCheck('BCryptDeriveKeyPBKDF2', WinBCrypt.DeriveKeyPBKDF2(hmac,
      pointer(Password), length(Password), PWinDataBlob(pointer(salt))^.pbData,
      PWinDataBlob(pointer(salt))^.cbData, iterations, pointer(secret), keylen, 0));
    WinPemCheck('BCryptOpenAlgorithmProvider(AES)', WinBCrypt.OpenAlgorithmProvider(
      aes, 'AES', nil, 0));
    mode := 'ChainingModeCBC';
    WinPemCheck('BCryptSetProperty', WinBCrypt.SetProperty(aes, 'ChainingMode',
      pointer(mode), (length(mode) + 1) * SizeOf(WideChar), 0));
    WinPemCheck('BCryptGetProperty', WinBCrypt.GetProperty(aes, 'ObjectLength',
      @size, SizeOf(size), outlen, 0));
    SetLength(keyobj, size);
    WinPemCheck('BCryptGenerateSymmetricKey', WinBCrypt.GenerateSymmetricKey(aes,
      key, pointer(keyobj), size, pointer(secret), keylen, 0));
    SetLength(plain, e^.EncryptedKey.cbData);
    WinPemCheck('BCryptDecrypt', WinBCrypt.Decrypt(key, e^.EncryptedKey.pbData,
      e^.EncryptedKey.cbData, nil, PWinDataBlob(pointer(iv))^.pbData, 16,
      pointer(plain), length(plain), outlen, BCRYPT_BLOCK_PADDING));
    if (outlen = 0) or
       (outlen > cardinal(length(plain))) then
      WinPemInvalid('decrypted PKCS#8 length');
    FastSetRawByteString(result, pointer(plain), outlen);
  finally
    if key <> nil then
      WinBCrypt.DestroyKey(key);
    if aes <> nil then
      WinBCrypt.CloseAlgorithmProvider(aes, 0);
    if hmac <> nil then
      WinBCrypt.CloseAlgorithmProvider(hmac, 0);
    FillZero(plain);
    FillZero(secret);
    FillZero(keyobj);
    FillZero(enc);
    FillZero(pbes);
    FillZero(kdf);
    FillZero(cipher);
    FillZero(params);
    FillZero(salt);
    FillZero(iv);
    FillZero(prf);
  end;
end;

// PKCS#1 and SEC1 keys are wrapped into PrivateKeyInfo by Crypt32, using the
// algorithm parameters from the leaf; the CNG public-key comparison below
// rejects a mismatched key; some older mORMot EC PEMs label PKCS#8 as SEC1
function WinCryptPemPrivateKey(const Pem: RawByteString; const Password: SpiUtf8;
  Cert: PCCERT_CONTEXT): RawByteString;
var
  pos: PtrInt;
  labeltext: RawUtf8;
  der, decoded, encoded: RawByteString;
  info: TWinPkcs8PrivateKeyInfo;
  size: cardinal;
begin
  result := '';
  pos := 1;
  try
    if not WinCryptPemNext(Pem, pos, labeltext, der) then
      WinPemInvalid('private key');
    WinPemSkip(Pem, pos);
    if pos <= length(Pem) then
      WinPemInvalid('trailing private key data');
    if labeltext = 'ENCRYPTED PRIVATE KEY' then
      result := WinCryptDecryptPkcs8(der, Password)
    else if (labeltext = 'PRIVATE KEY') or
            (labeltext = 'RSA PRIVATE KEY') or
            (labeltext = 'EC PRIVATE KEY') then
    begin
      if WinPemDecode(PKCS_PRIVATE_KEY_INFO, pointer(der), length(der), decoded) then
        result := der
      else
      begin
        if (Cert = nil) or
           (Cert^.pCertInfo = nil) then
          WinPemInvalid('missing certificate for traditional private key');
        FillCharFast(info, SizeOf(info), 0);
        info.Algorithm := Cert^.pCertInfo^.SubjectPublicKeyInfo.Algorithm;
        if not (((labeltext = 'RSA PRIVATE KEY') and
                 (RawUtf8(info.Algorithm.pszObjId) = WIN_OID_RSA)) or
                ((labeltext = 'EC PRIVATE KEY') and
                 (RawUtf8(info.Algorithm.pszObjId) = WIN_OID_EC))) then
          WinPemInvalid('private key format');
        info.PrivateKey.cbData := length(der);
        info.PrivateKey.pbData := pointer(der);
        size := 0;
        WinPemCheckBool('CryptEncodeObjectEx(size)', CryptEncodeObjectEx(
          X509_ASN_ENCODING or PKCS_7_ASN_ENCODING,
          PAnsiChar(PtrUInt(PKCS_PRIVATE_KEY_INFO)), @info, 0, nil, nil, size));
        SetLength(encoded, size);
        WinPemCheckBool('CryptEncodeObjectEx(PKCS#8)', CryptEncodeObjectEx(
          X509_ASN_ENCODING or PKCS_7_ASN_ENCODING,
          PAnsiChar(PtrUInt(PKCS_PRIVATE_KEY_INFO)), @info, 0, nil, pointer(encoded), size));
        SetLength(encoded, size);
        result := encoded;
      end;
    end
    else
      WinPemInvalid('private key label');
  finally
    FillZero(der);
    FillZero(decoded);
    FillZero(encoded);
  end;
end;

function WinPemIssuedBy(Child, Issuer: PCCERT_CONTEXT): boolean;
begin
  result := CertCompareCertificateName(X509_ASN_ENCODING,
    @Child^.pCertInfo^.Issuer, @Issuer^.pCertInfo^.Subject) and
    CryptVerifyCertificateSignatureEx(nil, X509_ASN_ENCODING,
      CRYPT_VERIFY_CERT_SIGN_SUBJECT_CERT, Child, CRYPT_VERIFY_CERT_SIGN_ISSUER_CERT,
      Issuer, 0, nil);
end;


{ TWinCertIdentity }

constructor TWinCertIdentity.CreatePem(const CertificateChain,
  PrivateKey: RawByteString; const Password: SpiUtf8);
var
  chain: array of PCCERT_CONTEXT;
  der, pkcs8: RawByteString;
  labeltext, uuid: RawUtf8;
  provider, container: SynUnicode;
  info: CRYPT_KEY_PROV_INFO;
  buf: TWinNCryptBuffer;
  desc: TWinNCryptBufferDesc;
  guid: TGuid;
  pos, i: PtrInt;
  acquired: HCRYPTPROV;
  keyspec: cardinal;
  freeprov: BOOL;
begin
  inherited Create;
  if OSVersion < wSeven then
    WinPemInvalid('CNG support unavailable');
  fApi := TWinNCryptApi.Create;
  if not fApi.Load(EOSSecurity) or
     not Assigned(fApi.ImportKey) then
    WinPemInvalid('CNG support unavailable');
  pos := 1;
  try
    fStore := CertOpenStore(PAnsiChar(CERT_STORE_PROV_MEMORY),
      X509_ASN_ENCODING or PKCS_7_ASN_ENCODING, nil, 0, nil);
    if fStore = nil then
      WinPemCheck('CertOpenStore(memory)', GetLastError);
    while WinCryptPemNext(CertificateChain, pos, labeltext, der) do
    begin
      if labeltext <> WIN_PEM_CERT then
        WinPemInvalid('certificate label');
      i := length(chain);
      SetLength(chain, i + 1);
      WinPemCheckBool('CertAddEncodedCertificateToStore',
        CertAddEncodedCertificateToStore(fStore, X509_ASN_ENCODING,
          pointer(der), length(der), CERT_STORE_ADD_USE_EXISTING, @chain[i]));
      if (i > 0) and not WinPemIssuedBy(chain[i - 1], chain[i]) then
        WinPemInvalid('certificate chain (expected leaf first, ordered issuers)');
    end;
    if chain = nil then
      WinPemInvalid('empty certificate chain');
    fCertificate := CertDuplicateCertificateContext(chain[0]);
    if fCertificate = nil then
      WinPemCheck('CertDuplicateCertificateContext', GetLastError);
    pkcs8 := WinCryptPemPrivateKey(PrivateKey, Password, fCertificate);
    provider := MS_KEY_STORAGE_PROVIDER;
    WinPemCheck('CreateGUID', CreateGUID(guid));
    UuidToText(guid, uuid);
    container := 'mORMot-TLS-' + SynUnicode(uuid);
    WinPemCheck('NCryptOpenStorageProvider', fApi.OpenStorageProvider(
      fProvider, pointer(provider), 0));
    buf.cbBuffer := (length(container) + 1) * SizeOf(WideChar);
    buf.BufferType := NCRYPTBUFFER_PKCS_KEY_NAME;
    buf.pvBuffer := pointer(container);
    desc.ulVersion := 0;
    desc.cBuffers := 1;
    desc.pBuffers := @buf;
    // unique current-user KSP container, no overwrite and no export policy
    WinPemCheck('NCryptImportKey(PKCS#8)', fApi.ImportKey(fProvider, nil,
      'PKCS8_PRIVATEKEY', @desc, fKey, pointer(pkcs8), length(pkcs8),
      NCRYPT_SILENT_FLAG));
    FillCharFast(info, SizeOf(info), 0);
    info.pwszContainerName := pointer(container);
    info.pwszProvName := pointer(provider);
    // dwProvType=0 and dwKeySpec=0 identify a native CNG key; the
    // acquisition API (not the provider info) returns CERT_NCRYPT_KEY_SPEC
    info.dwFlags := NCRYPT_SILENT_FLAG;
    WinPemCheckBool('CertSetCertificateContextProperty',
      CertSetCertificateContextProperty(fCertificate, CERT_KEY_PROV_INFO_PROP_ID,
        0, @info));
    acquired := nil;
    keyspec := 0;
    freeprov := false;
    WinPemCheckBool('CryptAcquireCertificatePrivateKey(compare)',
      CryptAcquireCertificatePrivateKey(fCertificate,
        CRYPT_ACQUIRE_ONLY_NCRYPT_KEY_FLAG or CRYPT_ACQUIRE_COMPARE_KEY_FLAG or
        CRYPT_ACQUIRE_SILENT_FLAG, nil, acquired, keyspec, freeprov));
    if freeprov and
       (acquired <> nil) then
      if keyspec = CERT_NCRYPT_KEY_SPEC then
        fApi.FreeObject(acquired)
      else if CryptoApi.Available then
        CryptoApi.ReleaseContext(acquired, 0);
    if (acquired = nil) or
       (keyspec <> CERT_NCRYPT_KEY_SPEC) then
      WinPemInvalid('CNG private key');
  finally
    FillZero(pkcs8);
    for i := 0 to high(chain) do
      if chain[i] <> nil then
        CertFreeCertificateContext(chain[i]);
  end;
end;

destructor TWinCertIdentity.Destroy;
begin
  // caller must release all Schannel contexts and credentials first
  if fCertificate <> nil then
    CertFreeCertificateContext(fCertificate);
  if fStore <> nil then
    CertCloseStore(fStore, CERT_CLOSE_STORE_DEFAULT);
  if fKey <> nil then
    if fApi.DeleteKey(fKey, NCRYPT_SILENT_FLAG) <> NO_ERROR then
      fApi.FreeObject(NCRYPT_HANDLE(fKey));
  if fProvider <> nil then
    fApi.FreeObject(NCRYPT_HANDLE(fProvider));
  fApi.Free;
  inherited Destroy;
end;


{ TWinCertStore }

const
  WINDOWS_CERTSTORE: array[TSystemCertificateStore] of PWideChar = (
    'CA', 'MY', 'ROOT', 'SPC');

  WINDOWS_CERTSTORE_LOCATION: array[TWinCertStoreLocation] of cardinal = (
    CERT_SYSTEM_STORE_CURRENT_USER,
    CERT_SYSTEM_STORE_LOCAL_MACHINE);

constructor TWinCertStore.Create(CertStore: TSystemCertificateStore;
  Location: TWinCertStoreLocation);
begin
  inherited Create;
  fCertStore := CertStore;
  fLocation := Location;
  fHandle := CertOpenStore(
    PAnsiChar(PtrUInt(CERT_STORE_PROV_SYSTEM_W)),
    0,
    nil,
    WINDOWS_CERTSTORE_LOCATION[Location] or
      CERT_STORE_OPEN_EXISTING_FLAG or
      CERT_STORE_READONLY_FLAG,
    WINDOWS_CERTSTORE[CertStore]);
end;

destructor TWinCertStore.Destroy;
begin
  if fContext <> nil then
    CertFreeCertificateContext(fContext);
  if fHandle <> nil then
    CertCloseStore(fHandle, 0);
  inherited Destroy;
end;

function TWinCertStore.Next: boolean;
begin
  result := false;
  if fHandle = nil then
    exit;
  // CertEnumCertificatesInStore() releases the previous fContext
  fContext := CertEnumCertificatesInStore(fHandle, fContext);
  result := fContext <> nil;
end;

function TWinCertStore.Duplicate: PCCERT_CONTEXT;
begin
  if fContext = nil then
    result := nil
  else
    result := CertDuplicateCertificateContext(fContext);
end;

function TWinCertStore.ToPem: RawUtf8;
begin
  FastAssignNew(result);
  if fContext <> nil then
    WinCryptBinaryAppendAsText(fContext.pbCertEncoded, fContext.cbCertEncoded, result);
end;


function SetSystemTime(const utctime: TSystemTime): boolean;
var
  privileges: TSynWindowsPrivileges;
begin
  try
    privileges.Init(wttProcess);
    try
      privileges.Enable(wspSystemTime); // ensure has SE_SYSTEMTIME_NAME
      result := Windows.SetSystemTime(PSystemTime(@utctime)^);
    finally
      privileges.Done;
    end;
    if result then
      PostMessage(HWND_BROADCAST, WM_TIMECHANGE, 0, 0); // notify the apps
  except
    result := false;
  end;
end;

function SetTimeZoneInformation(const info: TTimeZoneInformation): BOOL;
  stdcall; external kernel32; // make it consistent on Delphi and FPC

procedure SetSystemTimeZone(const info: TDynamicTimeZoneInformation);
var
  SetDynamicTimeZoneInformation: function(
    const lpTimeZoneInformation: TDynamicTimeZoneInformation): BOOL; stdcall;
  privileges: TSynWindowsPrivileges;
  ok: BOOL;
  err: integer;
begin
  SetDynamicTimeZoneInformation :=
    LibraryResolve(kernelHandle, 'SetDynamicTimeZoneInformation');
  privileges.Init(wttProcess);
  try
    privileges.Enable(wspTimeZone); // ensure has SE_TIME_ZONE_NAME
    if Assigned(SetDynamicTimeZoneInformation) then
      ok := SetDynamicTimeZoneInformation(info)    // Vista+
    else
      ok := SetTimeZoneInformation(info.TimeZone); // XP
    err := GetLastError;
  finally
    privileges.Done;
  end;
  if not ok then
    RaiseLastError('SetSystemTimeZone', EOSException, err);
  PostMessage(HWND_BROADCAST, WM_TIMECHANGE, 0, 0); // notify the apps
end;

type
  TOKEN_PRIVILEGES = packed record
    PrivilegeCount : DWord;
    Privileges : array[0..0] of LUID_AND_ATTRIBUTES;
  end;
  PTOKEN_PRIVILEGES = ^TOKEN_PRIVILEGES;

  TOKEN_GROUPS = record
    GroupCount: DWord;
    Groups: array[0..0] of SID_AND_ATTRIBUTES;
  end;
  PTOKEN_GROUPS = ^TOKEN_GROUPS;

function OpenProcessToken(ProcessHandle: THandle; DesiredAccess: DWord;
  var TokenHandle: THandle): BOOL;
    stdcall; external advapi32;

function LookupPrivilegeValueA(lpSystemName, lpName: PAnsiChar;
  var lpLuid: TLargeInteger): BOOL;
    stdcall; external advapi32;

function AdjustTokenPrivileges(TokenHandle: THandle; DisableAllPrivileges: BOOL;
  const NewState: TOKEN_PRIVILEGES; BufferLength: DWord;
  PreviousState: PTokenPrivileges; ReturnLength: PDWord): BOOL;
    stdcall; external advapi32;

function LookupAccountSidW(lpSystemName: PWideChar; Sid: PSID; Name: PWideChar;
  var cchName: DWord; ReferencedDomainName: PAnsiChar;
  var cchReferencedDomainName: DWord; var peUse: DWord): BOOL;
    stdcall; external advapi32;

function LookupAccountNameW(lpSystemName, lpAccountName: PWideChar; Sid: PSID;
  var cbSid: DWord; ReferencedDomainName: PWideChar; var cbReferencedDomainName: DWord;
  var peUse: DWord): BOOL;
    stdcall; external advapi32;

function CheckTokenMembership(tok: THandle; sid: pointer; var member: BOOL): BOOL;
    stdcall; external advapi32;

function DuplicateToken(ExistingTokenHandle: THandle;
  ImpersonationLevel: DWord; var DuplicateTokenHandle: THandle): BOOL;
    stdcall; external advapi32;

function GetComputerNameExW(NameType: DWord; lpbuffer: PWideChar; var nSize: DWord): BOOL;
    stdcall; external kernel32;

const
  secur32 = 'secur32.dll';

function GetComputerObjectNameW(NameFormat: DWord; lpNameBuffer: PWideChar;
  var nSize: DWord): BOOL;
    stdcall; external secur32;

function GetUserNameExW(NameFormat: DWord; lpNameBuffer: PWideChar;
  var nSize: DWord): BOOL;
    stdcall; external secur32;

{ TOpenToken }

var
  RawTokenOpenSafe: TOSLock; // global nested calls protection for wttProcess

procedure TOpenToken.Open(wtt: TWinTokenType; access: cardinal);
begin
  Handle := 0;
  TokenType := wtt;
  Flag := fNone;
  case wtt of
    wttProcess,
    wttProcessUnLock:
      begin
        if not OpenProcessToken(GetCurrentProcess, access, Handle) then
          RaiseLastError('OpenToken: OpenProcessToken');
        if wtt = wttProcessUnLock then
          exit; // e.g. when quering process user SID or groups
        RawTokenOpenSafe.LockAndInitIfNeeded;
        Flag := fLocked;
      end;
    wttThread:
      if not OpenThreadToken(GetCurrentThread, access, false, Handle) then
        if GetLastError = ERROR_NO_TOKEN then
        begin
          // try to impersonate the thread - requires eventual RevertToSelf
          if not ImpersonateSelf(SecurityImpersonation) then
            RaiseLastError('OpenToken: ImpersonateSelf');
          if OpenThreadToken(GetCurrentThread, access, false, Handle) then
          begin
            Flag := fImpersonified;
            exit;
          end;
          RevertToSelf;
          RaiseLastError('OpenToken: OpenThreadToken after ImpersonateSelf');
        end
        else
          RaiseLastError('OpenToken: OpenThreadToken');
  else
    raise EOSException.CreateFmt('TOpenToken.Open(%d)', [ord(wtt)]);
  end;
end;

procedure TOpenToken.Close;
begin
  if Handle = 0 then
    exit;
  CloseHandle(Handle);
  Handle := 0;
  case Flag of
    fImpersonified:
      RevertToSelf;
    fLocked:
      RawTokenOpenSafe.UnLock;
  end;
end;

function RawTokenGetInfo(tok: THandle; tic: TTokenInformationClass;
  var buf: TSynTempBuffer): cardinal;
var
  len: DWord; // safer with an explicit variable
begin
  buf.Init; // setup buffer - caller eventually make buf.Done
  result := 0; // error
  if (tok = INVALID_HANDLE_VALUE) or
     (tok = 0) then
    exit;
  if GetTokenInformation(tok, tic, buf.buf, buf.len, len) then
  begin
    result := len; // we directly stored the output buffer on buf stack
    exit;
  end;
  if GetLastError <> ERROR_INSUFFICIENT_BUFFER then
    exit;
  buf.Init(len); // we need a bigger buffer (unlikely)
  if GetTokenInformation(tok, tic, buf.buf, buf.len, len) then
    result := len
  else
    result := 0;
end;


{ TSynWindowsPrivileges }

const
  _WSP: PAnsiChar =
    'SeCreateTokenPrivilege'#0 +          // wspCreateToken
    'SeAssignPrimaryTokenPrivilege'#0 +   // wspAssignPrimaryToken
    'SeLockMemoryPrivilege'#0 +           // wspLockMemory - e.g. MEM_LARGE_PAGES
    'SeIncreaseQuotaPrivilege'#0 +        // wspIncreaseQuota
    'SeUnsolicitedInputPrivilege'#0 +     // wspUnsolicitedInput
    'SeMachineAccountPrivilege'#0 +       // wspMachineAccount
    'SeTcbPrivilege'#0 +                  // wspTCB
    'SeSecurityPrivilege'#0 +             // wspSecurity
    'SeTakeOwnershipPrivilege'#0 +        // wspTakeOwnership
    'SeLoadDriverPrivilege'#0 +           // wspLoadDriver
    'SeSystemProfilePrivilege'#0 +        // wspSystemProfile
    'SeSystemtimePrivilege'#0 +           // wspSystemTime
    'SeProfileSingleProcessPrivilege'#0 + // wspProfSingleProcess
    'SeIncreaseBasePriorityPrivilege'#0 + // wspIncBasePriority
    'SeCreatePagefilePrivilege'#0 +       // wspCreatePageFile
    'SeCreatePermanentPrivilege'#0 +      // wspCreatePermanent
    'SeBackupPrivilege'#0 +               // wspBackup
    'SeRestorePrivilege'#0 +              // wspRestore
    'SeShutdownPrivilege'#0 +             // wspShutdown
    'SeDebugPrivilege'#0 +                // wspDebug
    'SeAuditPrivilege'#0 +                // wspAudit
    'SeSystemEnvironmentPrivilege'#0 +    // wspSystemEnvironment
    'SeChangeNotifyPrivilege'#0 +         // wspChangeNotify
    'SeRemoteShutdownPrivilege'#0 +       // wspRemoteShutdown
    'SeUndockPrivilege'#0 +               // wspUndock
    'SeSyncAgentPrivilege'#0 +            // wspSyncAgent
    'SeEnableDelegationPrivilege'#0 +     // wspEnableDelegation
    'SeManageVolumePrivilege'#0 +         // wspManageVolume
    'SeImpersonatePrivilege'#0 +          // wspImpersonate
    'SeCreateGlobalPrivilege'#0 +         // wspCreateGlobal
    'SeTrustedCredManAccessPrivilege'#0 + // wspTrustedCredmanAccess
    'SeRelabelPrivilege'#0 +              // wspRelabel
    'SeIncreaseWorkingSetPrivilege'#0 +   // wspIncWorkingSet
    'SeTimeZonePrivilege'#0 +             // wspTimeZone
    'SeCreateSymbolicLinkPrivilege'#0;    // wspCreateSymbolicLink
var
  WSP_ID: array[TWinSystemPrivilege] of TLargeInteger; // fast enough O(n)
  WSP_TXT: array[TWinSystemPrivilege] of PUtf8Char;

procedure WspSetup;
var
  w: TWinSystemPrivilege;
  p: PAnsiChar;
begin
  OsSecSafe.Lock; // thread-safe late resolution of all known priviledges
  if WSP_TXT[high(WSP_TXT)] = nil then
  begin
    p := _WSP;
    for w := low(w) to high(w) do
    begin
      LookupPrivilegeValueA(nil, p, WSP_ID[w]); // keep =0 if unsupported
      WSP_TXT[w] := PUtf8Char(p);
      inc(p, StrLen(p) + 1);
    end;
  end;
  OsSecSafe.UnLock;
end;

function ToTextU(w: TWinSystemPrivilege): PUtf8Char;
begin
  if WSP_TXT[high(WSP_TXT)] = nil then
    WspSetup;
  result := WSP_TXT[w];
end;

procedure TSynWindowsPrivileges.Init(aTokenType: TWinTokenType;
  aLoadPrivileges: boolean);
begin
  if aTokenType = wttProcessUnLock then // Init/Done logic requires a mutex
    raise EOSException.Create('TSynWindowsPrivileges.Init(wttProcessUnLock)');
  if WSP_TXT[high(WSP_TXT)] = nil then
    WspSetup; // delayed initialization
  fAvailable := [];
  fEnabled := [];
  fDefEnabled := [];
  fToken.Open(aTokenType, TOKEN_QUERY or TOKEN_ADJUST_PRIVILEGES);
  if aLoadPrivileges then
    if not LoadPrivileges then
    begin
      fToken.Close;
      raise EOSException.Create('TSynWindowsPrivileges.LoadPriviledges failed');
    end;
end;

procedure TSynWindowsPrivileges.Done(aRestoreInitiallyEnabled: boolean);
var
  p: TWinSystemPrivilege;
  new: TWinSystemPrivileges;
begin
  if fToken.Handle <> 0 then
  try
    if aRestoreInitiallyEnabled then
    begin
      new := fEnabled - fDefEnabled;
      if new <> [] then
        for p := low(p) to high(p) do
          if p in new then
          begin
            Disable(p);
            exclude(new, p);
            if new = [] then
              break; // all done
          end;
    end;
  finally
    fToken.Close;
  end;
end;

function TSynWindowsPrivileges.Enable(aPrivilege: TWinSystemPrivilege): boolean;
begin
  result := aPrivilege in fEnabled;
  if result or
     not (aPrivilege in fAvailable) or
     not SetPrivilege(aPrivilege, true) then
    exit;
  Include(fEnabled, aPrivilege);
  result := true;
end;

function TSynWindowsPrivileges.Enable(aPrivilege: TWinSystemPrivileges): boolean;
var
  p: TWinSystemPrivilege;
begin
  result := true;
  for p := low(p) to high(p) do
    if p in aPrivilege then
      if not Enable(p) then
        result := false; // notify an error at some point
end;

function TSynWindowsPrivileges.Disable(
  aPrivilege: TWinSystemPrivilege): boolean;
begin
  result := not (aPrivilege in fEnabled);
  if result or
     not (aPrivilege in fAvailable) or
     not SetPrivilege(aPrivilege, false) then
    exit;
  Exclude(fEnabled, aPrivilege);
  result := true;
end;

function TSynWindowsPrivileges.LoadPrivileges: boolean;
var
  tp: PTOKEN_PRIVILEGES;
  i, ndx: PtrInt;
  priv: PLUIDANDATTRIBUTES;
  tmp: TSynTempBuffer;
begin
  result := RawTokenGetInfo(Token, TokenPrivileges, tmp) <> 0;
  if result then
  begin
    tp := tmp.buf;
    priv := @tp^.Privileges;
    for i := 1 to tp^.PrivilegeCount do
    begin
      if priv^.Luid <> 0 then
      begin
        ndx := Int64ScanIndex(@WSP_ID, length(WSP_ID), priv^.Luid);
        if ndx >= 0 then
        begin
          include(fAvailable, TWinSystemPrivilege(ndx));
          if priv^.Attributes and SE_PRIVILEGE_ENABLED <> 0 then
            include(fDefEnabled, TWinSystemPrivilege(ndx));
        end;
      end;
      inc(priv);
    end;
    fEnabled := fDefEnabled;
  end;
  tmp.Done;
end;

const
  WSP_ATT: array[boolean] of byte = (0, SE_PRIVILEGE_ENABLED);

function TSynWindowsPrivileges.SetPrivilege(
  wsp: TWinSystemPrivilege; on: boolean): boolean;
var
  tp, prev: TOKEN_PRIVILEGES;
  id: TLargeInteger;
  cbprev, att: DWord;
begin
  result := false;
  if Token = 0 then
    exit;
  id := WSP_ID[wsp]; // O(1) lookup
  if id = 0 then
    exit; // unsupported (e.g. SeCreateSymbolicLinkPrivilege on XP)
  tp.PrivilegeCount := 1;
  tp.Privileges[0].Luid := id;
  tp.Privileges[0].Attributes := WSP_ATT[on];
  FillCharFast(prev, SizeOf(prev), 0);
  cbprev := SizeOf(prev);
  if not AdjustTokenPrivileges(Token, false, tp, cbprev, @prev, @cbprev) or
     (GetLastError <> ERROR_SUCCESS) then // detect ERROR_NOT_ALL_ASSIGNED
    exit;
  if (prev.PrivilegeCount = 0) or         // unmodified priviledge
     ((prev.Privileges[0].Luid = id) and  // no meaningful previous priviledge
      ((prev.Privileges[0].Attributes and not SE_PRIVILEGE_ENABLED) = 0)) then
    // no need to make a second API call
    result := true
  else
  begin
    // merge with existing/previous flags (seldom called)
    att := 0;
    if prev.Privileges[0].Luid = id then
      att := prev.Privileges[0].Attributes;
    if on then
      att := att or SE_PRIVILEGE_ENABLED
    else
      att := att and not SE_PRIVILEGE_ENABLED;
    tp.Privileges[0].Attributes := att;
    result := AdjustTokenPrivileges(Token, false, tp, sizeOf(tp), nil, nil) and
              (GetLastError = ERROR_SUCCESS);
  end;
end;

type
  _PPS_POST_PROCESS_INIT_ROUTINE = ULONG;

  PMS_PEB_LDR_DATA = ^MS_PEB_LDR_DATA;
  MS_PEB_LDR_DATA = packed record
    Reserved1: array[0..7] of byte;
    Reserved2: array[0..2] of pointer;
    InMemoryOrderModuleList: LIST_ENTRY;
  end;

  PMS_RTL_USER_PROCESS_PARAMETERS = ^MS_RTL_USER_PROCESS_PARAMETERS;
  MS_RTL_USER_PROCESS_PARAMETERS = packed record
    Reserved1: array[0..15] of byte;
    Reserved2: array[0..9] of pointer;
    ImagePathName: UNICODE_STRING;
    CommandLine: UNICODE_STRING ;
  end;

  PMS_PEB = ^MS_PEB;
  MS_PEB = packed record
    Reserved1: array[0..1] of byte;
    BeingDebugged: byte;
    Reserved2: array[0..0] of byte;
    {$ifdef CPU64}
    _align1: array[0..3] of byte;
    {$endif CPU64}
    Reserved3: array[0..1] of pointer;
    Ldr: PMS_PEB_LDR_DATA;
    ProcessParameters: PMS_RTL_USER_PROCESS_PARAMETERS;
    Reserved4: array[0..103] of byte;
    Reserved5: array[0..51] of pointer;
    PostProcessInitRoutine: _PPS_POST_PROCESS_INIT_ROUTINE;
    Reserved6: array[0..127] of byte;
    {$ifdef CPU64}
    _align2: array[0..3] of byte;
    {$endif CPU64}
    Reserved7: array[0..0] of pointer;
    SessionId: ULONG;
    {$ifdef CPU64}
    _align3: array[0..3] of byte;
    {$endif CPU64}
  end;

  PMS_PROCESS_BASIC_INFORMATION = ^MS_PROCESS_BASIC_INFORMATION;
  MS_PROCESS_BASIC_INFORMATION = packed record
    ExitStatus: integer;
    {$ifdef CPU64}
    _align1: array[0..3] of byte;
    {$endif CPU64}
    PebBaseAddress: PMS_PEB;
    AffinityMask: PtrUInt;
    BasePriority: integer;
    {$ifdef CPU64}
    _align2: array[0..3] of byte;
    {$endif CPU64}
    UniqueProcessId: PtrUInt;
    InheritedFromUniqueProcessId: PtrUInt;
  end;

  {$Z4}
  PROCESSINFOCLASS = (
    ProcessBasicInformation = 0,
    ProcessDebugPort = 7,
    ProcessWow64Information = 26,
    ProcessImageFileName = 27,
    ProcessBreakOnTermination = 29,
    ProcessSubsystemInformation = 75);
  {$Z1}

var
  // low-level (undocumented) ntdll.dll functions - accessed via late-binding
  NtQueryInformationProcess: function(ProcessHandle: THandle;
    ProcessInformationClass: PROCESSINFOCLASS; ProcessInformation: pointer;
    ProcessInformationLength: ULONG; ReturnLength: PULONG): integer; stdcall;
  // late-binding is safer for anti-virus heuristics
  ReadProcessMemory: function (hProcess: THandle; lpBaseAddress, lpBuffer: pointer;
    nSize: PtrUInt; var lpNumberOfBytesRead: PtrUInt): BOOL; stdcall;
  NtQueryInformationProcessChecked: boolean;

function InternalGetProcessInfo(aPID: DWord; out aInfo: TWinProcessInfo): boolean;
var
  bytesread: PtrUInt;
  sizeneeded: DWord;
  pbi: MS_PROCESS_BASIC_INFORMATION;
  peb: MS_PEB;
  peb_upp: MS_RTL_USER_PROCESS_PARAMETERS;
  prochandle: THandle;
begin
  if not NtQueryInformationProcessChecked then
  begin
    NtQueryInformationProcessChecked := true;
    if ntHandle > 0 then
      NtQueryInformationProcess := LibraryResolve(ntHandle, 'NtQueryInformationProcess');
    ReadProcessMemory := LibraryResolve(kernelHandle, 'ReadProcessMemory');
  end;
  result := false;
  Finalize(aInfo);
  FillCharFast(aInfo, SizeOf(aInfo), 0);
  if (aPID = 0) or
     not Assigned(NtQueryInformationProcess) then
    exit;
  prochandle := OpenProcess(
    PROCESS_QUERY_INFORMATION or PROCESS_VM_READ, FALSE, aPid);
  if prochandle <> 0 then
  try
    Include(aInfo.AvailableInfo, wpaiPID);
    aInfo.PID := aPid;
    // read PBI (Process Basic Information)
    sizeneeded := 0;
    FillCharFast(pbi, SizeOf(pbi), 0);
    if NtQueryInformationProcess(prochandle, ProcessBasicInformation,
         @pbi, Sizeof(pbi), @sizeneeded) < 0 then
      exit;
    with aInfo do
    begin
      Include(AvailableInfo, wpaiBasic);
      PID := pbi.UniqueProcessId;
      ParentPID := pbi.InheritedFromUniqueProcessId;
      BasePriority := pbi.BasePriority;
      ExitStatus := pbi.ExitStatus;
      PEBBaseAddress := pbi.PebBaseAddress;
      AffinityMask := pbi.AffinityMask;
    end;
    // read PEB (Process Environment Block)
    if not Assigned(pbi.PebBaseAddress) then
      exit;
    bytesread := 0;
    FillCharFast(peb, SizeOf(peb), 0);
    if not ReadProcessMemory(prochandle, pbi.PebBaseAddress,
             @peb, SizeOf(peb), bytesread) then
      exit;
    Include(aInfo.AvailableInfo, wpaiPEB);
    aInfo.SessionID := peb.SessionId;
    aInfo.BeingDebugged := peb.BeingDebugged;
    FillCharFast(peb_upp, SizeOf(MS_RTL_USER_PROCESS_PARAMETERS), 0);
    bytesread := 0;
    if not ReadProcessMemory(prochandle, peb.ProcessParameters,
         @peb_upp, SizeOf(MS_RTL_USER_PROCESS_PARAMETERS), bytesread) then
      exit;
    // command line info
    if peb_upp.CommandLine.Length > 0 then
    begin
      SetLength(aInfo.CommandLine, peb_upp.CommandLine.Length shr 1);
      bytesread := 0;
      if not ReadProcessMemory(prochandle, peb_upp.CommandLine.Buffer,
           pointer(aInfo.CommandLine), peb_upp.CommandLine.Length, bytesread) then
        exit;
      Include(aInfo.AvailableInfo, wpaiCommandLine);
    end;
    // image info
    if peb_upp.ImagePathName.Length > 0 then
    begin
      SetLength(aInfo.ImagePath, peb_upp.ImagePathName.Length shr 1);
      bytesread := 0;
      if not ReadProcessMemory(prochandle, peb_upp.ImagePathName.Buffer,
           pointer(aInfo.ImagePath), peb_upp.ImagePathName.Length, bytesread) then
        exit;
      Include(aInfo.AvailableInfo, wpaiImagePath);
    end;
    result := true;
  finally
    CloseHandle(prochandle);
  end;
end;

procedure GetProcessInfo(aPid: cardinal; out aInfo: TWinProcessInfo);
var
  privileges: TSynWindowsPrivileges;
begin
  privileges.Init(wttThread);
  try
    privileges.Enable(wspDebug);
    InternalGetProcessInfo(aPid, aInfo);
  finally
    privileges.Done;
  end;
end;

procedure GetProcessInfo(const aPidList: TCardinalDynArray;
  out aInfo: TWinProcessInfoDynArray);
var
  privileges: TSynWindowsPrivileges;
  i: PtrInt;
begin
  SetLength(aInfo, Length(aPidList));
  privileges.Init(wttThread);
  try
    privileges.Enable(wspDebug);
    for i := 0 to High(aPidList) do
      InternalGetProcessInfo(aPidList[i], aInfo[i]);
  finally
    privileges.Done;
  end;
end;

type
  TOKEN_USER = record
    User: SID_AND_ATTRIBUTES;
  end;
  PTOKEN_USER = ^TOKEN_USER;

function RawTokenSid(tok: THandle; var buf: TSynTempBuffer): PSid;
begin
  if RawTokenGetInfo(tok, TokenUser, buf) >= SizeOf(TOKEN_USER) then
    result := PSid(PTOKEN_USER(buf.buf)^.User.Sid) // within buf.buf/len
  else
    result := nil;
end;

function CurrentSid(wtt: TWinTokenType; name, domain: PRawUtf8): RawUtf8;
var
  sid: RawSid;
begin
  CurrentRawSid(sid, wtt, name, domain);
  result := RawSidToText(sid);
end;

procedure CurrentRawSid(out sid: RawSid; wtt: TWinTokenType;
  name, domain: PRawUtf8);
var
  p: PSid;
  tok: TOpenToken;
  n, d: RawUtf8;
  tmp: TSynTempBuffer;
begin
  tok.Open(wtt, TOKEN_QUERY);
  p := RawTokenSid(tok.Handle, tmp);
  if p <> nil then
  begin
    ToRawSid(p, sid);
    if (name <> nil) or
       (domain <> nil) then
    begin
      LookupSid(p, n, d);
      if name <> nil then
        name^ := n;
      if domain <> nil then
        domain^ := d;
    end;
  end;
  tmp.Done;
  tok.Close;
end;

function CurrentDomain: RawSid;
begin
  CurrentRawSid(result);
  if not SidToDomain(result) then
    FastAssignNew(result);
end;

function RawTokenGroups(tok: THandle; var buf: TSynTempBuffer): PSids;
var
  nfo: PTokenGroups;
  i: PtrInt;
begin
  result := nil;
  if RawTokenGetInfo(tok, TokenGroups, buf) < SizeOf({%H-}nfo^) then
    exit;
  nfo := buf.buf;
  if nfo.GroupCount = 0 then
    exit;
  SetLength(result, nfo.GroupCount);
  for i := 0 to nfo.GroupCount - 1 do
    result[i] := pointer(nfo.Groups[i].Sid); // within buf.buf/len
end;

function TokenGroupsText(tok: THandle): TRawUtf8DynArray;
var
  tmp: TSynTempBuffer;
begin
  result := SidsToText(RawTokenGroups(tok, tmp));
  tmp.Done;
end;

function TokenHasGroup(tok: THandle; sid: PSid): boolean;
var
  i: PtrInt;
  tmp: TSynTempBuffer;
begin
  result := false;
  if sid = nil then
    exit;
  if RawTokenGetInfo(tok, TokenGroups, tmp) <> 0 then
    with PTokenGroups(tmp.buf)^ do
      for i := 0 to GroupCount - 1 do
        if SidCompare(pointer(Groups[i].Sid), sid) = 0 then
        begin
          result := true;
          break;
        end;
  tmp.Done;
end;

function TokenHasAnyGroup(tok: THandle; const sid: RawSidDynArray): boolean;
var
  tmp: TSynTempBuffer;
begin
  result := HasAnySid(RawTokenGroups(tok, tmp), sid);
  tmp.Done;
end;

function CurrentGroups(wtt: TWinTokenType; var tmp: TSynTempBuffer): PSids;
var
  tok: TOpenToken;
begin
  tok.Open(wtt, TOKEN_QUERY);
  result := RawTokenGroups(tok.Handle, tmp);
  tok.Close;
end;

function CurrentGroupsSid(wtt: TWinTokenType): TRawUtf8DynArray;
var
  tmp: TSynTempBuffer;
begin
  result := SidsToText(CurrentGroups(wtt, tmp));
  tmp.Done;
end;

function CurrentKnownGroups(wtt: TWinTokenType): TWellKnownSids;
var
  tmp: TSynTempBuffer;
begin
  result := SidToKnownGroups(CurrentGroups(wtt, tmp));
  tmp.Done;
end;

function CurrentUserHasGroup(sid: PSid; wtt: TWinTokenType): boolean;
var
  tok: TOpenToken;
begin
  tok.Open(wtt, TOKEN_QUERY);
  result := TokenHasGroup(tok.Handle, sid);
  tok.Close;
end;

function CurrentUserHasGroup(wks: TWellKnownSid; wtt: TWinTokenType): boolean;
begin
  result := (wks <> wksNull) and
            CurrentUserHasGroup(pointer(KnownRawSid(wks)), wtt);
end;

function CurrentUserHasGroup(const sid: RawUtf8; wtt: TWinTokenType): boolean;
var
  s: TSid;
  p: PUtf8Char;
begin
  p := pointer(sid);
  result := TextToSid(p, s) and
            (p^ = #0) and
            CurrentUserHasGroup(@s, wtt);
end;

function CurrentUserHasAnyGroup(const sid: RawSidDynArray; wtt: TWinTokenType): boolean;
var
  tmp: TSynTempBuffer;
begin
  result := HasAnySid(CurrentGroups(wtt, tmp), sid);
  tmp.Done;
end;

function CurrentUserHasGroup(const name, domain, server: RawUtf8;
  wtt: TWinTokenType): boolean;
var
  i: PtrInt;
  sids: PSids;
  n, d: RawUtf8;
  tmp: TSynTempBuffer;
begin
  result := false;
  sids := CurrentGroups(wtt, tmp);
  for i := 0 to length(sids) - 1 do
    if (SidToKnown(sids[i]) = wksNull) and
       (LookupSid(sids[i], n, d, server) = stTypeGroup) then
      if PropNameEquals(n, name) and
         ((domain = '') or
          PropNameEquals(d, domain)) then
      begin
        result := true;
        break;
      end;
  tmp.Done;
end;

function CurrentUserIsAdmin: boolean;
var
  tok: TOpenToken;
  imp: THandle;
  member: BOOL;
begin
  result := false;
  tok.Open(wttProcessUnLock, TOKEN_QUERY or TOKEN_DUPLICATE);
  try
    if DuplicateToken(tok.Handle, ord(SecurityIdentification), imp) then
    try
      if CheckTokenMembership(imp,
          pointer(KnownRawSid(wksBuiltinAdministrators)), member) then
        result := member;
    finally
      CloseHandle(imp);
    end;
  finally
    tok.Close;
  end;
end;

function LookupSid(sid: PSid; out name, domain: RawUtf8;
  const server: RawUtf8): TSidType;
var
  nl, dl, use: cardinal;
  sw: PWideChar;
  n, d: TByteToWideChar;
  s: TSynTempBuffer;
begin
  result := stUndefined;
  if sid = nil then
    exit;
  nl := SizeOf(n);
  dl := SizeOf(d);
  use := ord(stUndefined);
  sw := Utf8ToWin32PWideChar(server, s);
  if LookupAccountSidW(sw, sid, @n, nl, @d, dl, use) then
  begin
    Win32PWideCharToUtf8(@n, name);
    Win32PWideCharToUtf8(@d, domain);
    if use <= byte(high(TSidType)) then
      result := TSidType(use);
  end;
  s.Done;
end;

function LookupSid(const sid: RawUtf8; out name, domain: RawUtf8;
  const server: RawUtf8): TSidType;
var
  s: TSid;
  p: PUtf8Char;
begin
  p := pointer(sid);
  if TextToSid(p, s) and
     (p^ = #0) then
    result := LookupSid(@s, name, domain, server)
  else
    result := stUndefined;
end;

function LookupName(const system, account: RawUtf8; out domain: RawUtf8;
  out sid: TSid): TSidType;
var
  nsid, ndom, use: cardinal;
  dom: TByteToWideChar;
  s, a: TSynTempBuffer;
begin
  result := stUndefined;
  FillZero(sid);
  if account = '' then
    exit;
  nsid := SizeOf(sid);
  ndom := SizeOf(dom) shr 1; // in TCHARs
  use := ord(stUndefined);
  if LookupAccountNameW(Utf8ToWin32PWideChar(system, s),
       Utf8ToWin32PWideChar(account, a), @sid, nsid, @dom, ndom, use) then
  begin
    Win32PWideCharToUtf8(@dom, domain);
    if use <= byte(high(TSidType)) then
      result := TSidType(use);
  end;
  s.Done;
  a.Done;
end;

function LookupName(const system, account: RawUtf8; domain: PRawUtf8;
  st: PSidType): RawUtf8;
var
  sid: TSid;
  dom: RawUtf8;
  t: TSidType;
begin
  t := LookupName(system, account, dom, sid);
  if domain <> nil then
    domain^ := dom;
  if st <> nil then
    st^ := t;
  SidToText(@sid, result);
end;

function WinComputerName(fmt: TComputerNameFormat): RawUtf8;
var
  n: TByteToWideChar;
  s: cardinal;
begin
  s := SizeOf(n);
  if GetComputerNameExW(ord(fmt), @n, s) then
    Win32PWideCharToUtf8(@n, result)
  else
    FastAssignNew(result);
end;

type
  TGetExtendedName = function(NameFormat: DWord; lpNameBuffer: PWideChar;
    var nSize: DWord): BOOL; stdcall;
const
  ENF: array[TExtendedNameFormat] of byte = (1, 2, 3, 6, 6, 7, 8, 10, 12, 13, 14);

procedure _GetExtendedName(call: TGetExtendedName; fmt, max: TExtendedNameFormat;
  out name: RawUtf8);
var
  tmp: TByteToWideChar;
  siz: cardinal;
  namelen: PtrInt;
begin
  siz := SizeOf(tmp);
  if (fmt > max) or
     not call(ENF[fmt], @tmp, siz) and
     (tmp[0] = #0) then
    exit;
  Win32PWideCharToUtf8(@tmp, name);
  namelen := length(name);
  if (namelen > 30) and
     (fmt = enfUuid) and
     (name[1] = '{') and
     (name[namelen] = '}') then
    name := copy(name, 2, namelen - 2); // trim { } GUID format into plain UUID
end;

function WinComputerName(fmt: TExtendedNameFormat): RawUtf8;
begin
  _GetExtendedName(@GetComputerObjectNameW, fmt, enfDnsDomain, result);
end;

function WinUserName(fmt: TExtendedNameFormat): RawUtf8;
begin
  _GetExtendedName(@GetUserNameExW, fmt, high(fmt), result);
end;

function LookupToken(tok: THandle; out name, domain: RawUtf8;
  const server: RawUtf8): boolean;
var
  sid: PSid;
  tmp: TSynTempBuffer;
begin
  sid := RawTokenSid(tok, tmp);
  result := LookupSid(sid, name, domain, server) <> stUndefined;
  tmp.Done;
end;

function LookupToken(tok: THandle; const server: RawUtf8): RawUtf8;
begin
  LookupTokenVar(tok, server, result);
end;

procedure LookupTokenVar(tok: THandle; const server: RawUtf8; var result: RawUtf8);
var
  name, domain: RawUtf8;
begin
  if LookupToken(tok, name, domain, server) then
    Join([domain, '\', name], result)
  else
    FastAssignNew(result);
end;

var // WinJoinStatus(server='') thread-safe cache for the current computer
  win_safe: TLightLock;
  win_join: TJoinStatus;
  win_joined: RawUtf8;

function NetGetJoinInformation(lpServer: PWideChar; var lpNameBuffer: PWideChar;
  var BufferType: DWord): Dword;
    stdcall; external netapi32;

function WinJoinStatus(const server: RawUtf8; name: PRawUtf8): TJoinStatus;
var
  n: PWideChar;
  typ: cardinal;
  s: TSynTempBuffer;
begin
  if server = '' then
  begin
    result := win_join;
    if result <> jsUnknown then
    begin
      if name <> nil then
        name^ := win_joined;
      exit;
    end;
  end;
  result := jsUnknown;
  typ := 0;
  n := nil;
  if NetGetJoinInformation(Utf8ToWin32PWideChar(server, s), n, typ) = NERR_Success then
  begin
    if typ <= byte(high(TJoinStatus)) then
      result := TJoinStatus(typ);
    if name <> nil then
      Win32PWideCharToUtf8(n, name^)
    else if server = '' then
    begin
      win_safe.Lock;
      Win32PWideCharToUtf8(n, win_joined);
      win_safe.UnLock;
    end;
    NetApiBufferFree(n);
  end;
  s.Done;
  if server <> '' then
    exit;
  win_safe.Lock;
  if name <> nil then
    win_joined := name^;
  if result = jsUnknown then
    win_join := jsUnjoined
  else
    win_join := result;
  win_safe.UnLock;
end;

type
  PDsRolePrimaryDomainInfoBasic = ^TDsRolePrimaryDomainInfoBasic;
  TDsRolePrimaryDomainInfoBasic = record
    MachineRole: DWord;
    Flags: DWord;
    DomainNameFlat: PWideChar;
    DomainNameDns: PWideChar;
    DomainForestName: PWideChar;
    DomainGuid: TGuid;
  end;

const
  DsRolePrimaryDomainInfoBasic = 1;

var
  dsrolelib: THandle;
  DsRoleGetPrimaryDomainInformation: function(Server: PWideChar;
    InfoLevel: DWord; var Buffer: PDsRolePrimaryDomainInfoBasic): TNetApiStatus; stdcall;
  DsRoleFreeMemory: procedure(Buffer: pointer); stdcall;

function WinPrimaryDomainInfo(var Info: TWinDomainInfo): boolean;
var
  p: PDsRolePrimaryDomainInfoBasic;
begin
  result := false;
  Finalize(Info);
  FillCharFast(Info, SizeOf(Info), 0);
  if not DelayedProc(DsRoleFreeMemory, dsrolelib, netapi32,
       'DsRoleFreeMemory') or
     not DelayedProc(DsRoleGetPrimaryDomainInformation, dsrolelib, netapi32,
       'DsRoleGetPrimaryDomainInformation') then
    exit;
  p := nil;
  if (DsRoleGetPrimaryDomainInformation(
       nil, DsRolePrimaryDomainInfoBasic, p) = ERROR_SUCCESS) and
     (p <> nil) then
    try
      if p^.MachineRole > byte(high(TWinDomainRole)) then
        exit;
      Info.Role := TWinDomainRole(p^.MachineRole);
      Info.Flags := p^.Flags;
      Win32PWideCharToUtf8(p^.DomainNameDns,    Info.DomainName);
      Win32PWideCharToUtf8(p^.DomainNameFlat,   Info.NetbiosDomain);
      Win32PWideCharToUtf8(p^.DomainForestName, Info.ForestName);
      if Info.Flags and DSROLE_PRIMARY_DOMAIN_GUID_PRESENT <> 0 then
        Info.DomainGuid := p^.DomainGuid;
      result := true;
    finally
      DsRoleFreeMemory(p);
    end;
end;

function WinPrimaryAdDomainName: RawUtf8;
var
  info: TWinDomainInfo;
begin
  result := '';
  if WinPrimaryDomainInfo(info) then
    result := info.DomainName;
end;


function GetNamedSecurityInfoW(pObjectName: PWideChar; ObjectType,
  SecurityInfo: cardinal; ppsidOwner, ppsidGroup, ppDacl, ppSacl: pointer;
  var ppSecurityDescriptor: PSECURITY_DESCRIPTOR): DWord; stdcall; external advapi32;

function SetNamedSecurityInfoW(pObjectName: PWideChar; ObjectType,
  SecurityInfo: cardinal; psidOwner, psidGroup: pointer;
  pDacl, pSacl: pointer): DWord; stdcall; external advapi32;

function GetSystemSecurityDescriptor(const fn: TFileName;
  out dest: TSecurityDescriptor; info: TSecurityDescriptorInfos;
  kind: TNamedResourceType; privileges: TWinSystemPrivileges): boolean;
var
  tmp: TW32Temp;
  priv: TSynWindowsPrivileges;
  sd: PSECURITY_DESCRIPTOR;
  bak: integer;
begin
  dest.Clear;
  result := false;
  if (info = []) or
     (fn = '') then
    exit;
  if privileges <> [] then
  begin
    priv.Init(wttThread);
    priv.Enable(privileges);
  end;
  sd := nil;
  result := GetNamedSecurityInfoW(
    W32(fn, tmp), ord(kind), byte(info), nil, nil, nil, nil, sd) = 0;
  bak := GetLastError;
  if privileges <> [] then
    priv.Done; // restore initial privileges ASAP
  if result then
    result := dest.FromBinary(pointer(sd)); // assume OS input is safe
  if sd <> nil then
    LocalFree(sd);
  if not result then
    SetLastError(bak); // so that WinLastError / RaiseLastError would work
end;

function SetSystemSecurityDescriptor(const fn: TFileName;
  const dest: TSecurityDescriptor; info: TSecurityDescriptorInfos;
  kind: TNamedResourceType; privileges: TWinSystemPrivileges): boolean;
var
  tmp: TW32Temp;
  priv: TSynWindowsPrivileges;
  o, g, d, s: pointer;
  bak: integer;
begin
  result := false;
  if info = [] then
    info := dest.Modified;
  if (info = []) or
     (fn = '') then
    exit;
  if privileges <> [] then
  begin
    priv.Init(wttThread);
    priv.Enable(privileges);
  end;
  o := nil;
  g := nil;
  d := nil;
  s := nil;
  if sdiOwner in info then
    o := pointer(dest.Owner);
  if sdiGroup in info then
    g := pointer(dest.Group);
  if sdiDacl in info then
    d := pointer(SecAclToBinary(dest.Dacl));
  if sdiSacl in info then
    s := pointer(SecAclToBinary(dest.Sacl));
  result := SetNamedSecurityInfoW(
    W32(fn, tmp), ord(kind), byte(info), o, g, d, s) = 0;
  bak := GetLastError;
  if privileges <> [] then
    priv.Done; // restore initial privileges ASAP
  if not result then
    SetLastError(bak); // so that WinLastError / RaiseLastError would work
end;

function IsAiaDisabledInWindowsRegistry: boolean;
begin
  result := ReadRegDWord(wrLocalMachine,
    'Software\Policies\Microsoft\SystemCertificates\ChainEngine', 'Config') = 2;
end;

function ToText(st: TWinVerifyStatus): PShortString;
begin
  result := GetEnumNameRtti(TypeInfo(TWinVerifyStatus), ord(st));
end;

{$ifdef CPU64}
{$A8}
{$else}
{$A4}
{$endif CPU64}
type
  // see https://learn.microsoft.com/en-us/windows/win32/api/wintrust
  TWinTrustFileInfo = record
    cbStruct: cardinal;
    pcwszFilePath: PWideChar;
    hFile: THandle;
    pgKnownSubject: PGuid;
  end;

  TWinTrustData = record
    cbStruct: cardinal;
    pPolicyCallbackData: pointer;
    pSIPClientData: pointer;
    dwUIChoice: cardinal;
    fdwRevocationChecks: cardinal;
    dwUnionChoice: cardinal;
    pFile: ^TWinTrustFileInfo;
    dwStateAction: cardinal;
    hWVTStateData: THandle;
    pwszURLReference: PWideChar;
    dwProvFlags: cardinal;
    dwUIContext: cardinal;
    pSignatureSettings: pointer;
  end;
{$A+}

const
  wintrust = 'wintrust.dll';
  WINTRUST_ACTION_GENERIC_VERIFY_V2: TGuid =
    '{00AAC56B-CD44-11D0-8CC2-00C04FC295EE}';

  WTD_UI_NONE            = 2;
  WTD_REVOKE_NONE        = 0;
  WTD_REVOKE_WHOLECHAIN  = 1;
  WTD_CHOICE_FILE        = 1;
  WTD_STATEACTION_VERIFY = 1;
  WTD_STATEACTION_CLOSE  = 2;
  WTD_REVOCATION_CHECK_NONE    = $00000010;
  WTD_REVOCATION_CHECK_CHAIN   = $00000040;
  WTD_CACHE_ONLY_URL_RETRIEVAL = $00001000;

  TRUST_E_PROVIDER_UNKNOWN     = $800b0001;
  TRUST_E_SUBJECT_FORM_UNKNOWN = $800b0003;
  TRUST_E_SUBJECT_NOT_TRUSTED  = $800b0004;
  TRUST_E_NOSIGNATURE          = $800b0100;
  CERT_E_EXPIRED               = $800b0101;
  CERT_E_UNTRUSTEDROOT         = $800b0109;
  CERT_E_CHAINING              = $800b010a;
  CERT_E_REVOKED               = $800b010c;
  CERT_E_UNTRUSTEDTESTROOT     = $800b010d;
  TRUST_E_EXPLICIT_DISTRUST    = $800b0111;
  CRYPT_E_REVOKED              = $80092010;
  CRYPT_E_NO_REVOCATION_CHECK  = $80092012;
  CRYPT_E_REVOCATION_OFFLINE   = $80092013;
  CRYPT_E_SECURITY_SETTINGS    = $80092026;
  TRUST_E_BAD_DIGEST           = $80096010;

var
  WinTrustDll: THandle;
  WinVerifyTrust: function(hwnd: THandle; pgActionID: PGuid;
    pWVTData: pointer): integer; stdcall;

function WinVerifyExeSignature(const FileName: TFileName;
  CheckRevocation: boolean; ErrorCode: PCardinal): TWinVerifyStatus;
var
  fi: TWinTrustFileInfo;
  wd: TWinTrustData;
  tmp: TW32Temp;
  res: cardinal;
begin
  if ErrorCode <> nil then
    ErrorCode^ := 0;
  result := wvsError;
  if FileName = '' then
    exit;
  result := wvsUnsupported;
  if not DelayedProc(WinVerifyTrust, WinTrustDll, wintrust, 'WinVerifyTrust') then
    exit;
  FillCharFast(fi, SizeOf(fi), 0);
  fi.cbStruct := SizeOf(fi);
  fi.pcwszFilePath := W32(FileName, tmp);
  FillCharFast(wd, SizeOf(wd), 0);
  wd.cbStruct := SizeOf(wd);
  wd.dwUIChoice := WTD_UI_NONE;
  wd.dwUnionChoice := WTD_CHOICE_FILE;
  wd.pFile := @fi;
  wd.dwStateAction := WTD_STATEACTION_VERIFY;
  if CheckRevocation then
  begin
    wd.fdwRevocationChecks := WTD_REVOKE_WHOLECHAIN;
    wd.dwProvFlags := WTD_REVOCATION_CHECK_CHAIN;
  end
  else
  begin
    wd.fdwRevocationChecks := WTD_REVOKE_NONE;
    wd.dwProvFlags := WTD_REVOCATION_CHECK_NONE or WTD_CACHE_ONLY_URL_RETRIEVAL;
  end;
  res := cardinal(WinVerifyTrust(0, @WINTRUST_ACTION_GENERIC_VERIFY_V2, @wd));
  // always release the state data allocated by WTD_STATEACTION_VERIFY
  wd.dwStateAction := WTD_STATEACTION_CLOSE;
  WinVerifyTrust(0, @WINTRUST_ACTION_GENERIC_VERIFY_V2, @wd);
  if ErrorCode <> nil then
    ErrorCode^ := res;
  case res of
    NO_ERROR:
      result := wvsValid;
    TRUST_E_NOSIGNATURE,
    TRUST_E_SUBJECT_FORM_UNKNOWN,
    TRUST_E_PROVIDER_UNKNOWN:
      result := wvsNotSigned;
    TRUST_E_BAD_DIGEST:
      result := wvsBadDigest;
    CERT_E_UNTRUSTEDROOT,
    CERT_E_UNTRUSTEDTESTROOT,
    CERT_E_CHAINING:
      result := wvsUntrustedRoot;
    CERT_E_EXPIRED:
      result := wvsExpired;
    CERT_E_REVOKED,
    CRYPT_E_REVOKED:
      result := wvsRevoked;
    TRUST_E_EXPLICIT_DISTRUST:
      result := wvsDistrust;
    TRUST_E_SUBJECT_NOT_TRUSTED,
    CRYPT_E_SECURITY_SETTINGS:
      result := wvsNotTrusted;
    CRYPT_E_NO_REVOCATION_CHECK,
    CRYPT_E_REVOCATION_OFFLINE:
      result := wvsNoRevocationCheck;
  else
    result := wvsError; // e.g. CRYPT_E_FILE_ERROR
  end;
end;

function IsExeSignatureValid(const FileName: TFileName;
  CheckRevocation: boolean): boolean;
begin
  result := WinVerifyExeSignature(FileName, CheckRevocation) = wvsValid;
end;

{$endif OSWINDOWS}

initialization
  InitializeAsnName;

finalization
  {$ifdef OSWINDOWS}
  RawTokenOpenSafe.Done;
  {$endif OSWINDOWS}



end.

