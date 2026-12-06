unit Alcinoe.Common;

interface

{$I Alcinoe.inc}

uses
  {$IFDEF IOS}
  iOSapi.Foundation,
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  system.Classes,
  system.Generics.Collections,
  system.SyncObjs,
  system.sysutils,
  system.math,
  system.types,
  System.UITypes;

type

  {~~~~~~~~~~~~~~~~~~}
  TALImageWrapMode = (
    /// <summary>
    ///   The image is resized (shrunk or enlarged) to be as large as possible
    ///   within the given width or height while preserving the aspect ratio.
    /// </summary>
    Fit,
    /// <summary>
    ///   Stretch the image to fill the entire rectangle of the control
    /// </summary>
    Stretch,
    /// <summary>
    ///   The image is shrunk in size to fully fit within the given width or
    ///   height, but will not be enlarged.
    /// </summary>
    Place,
    /// <summary>
    ///   The image is resized to exactly fill the entire area specified by
    ///   width and height and will be cropped if necessary.
    /// </summary>
    Cover);

type

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  TALPersistentObserver = class(TPersistent)
  private
    FUpdateCount: Integer; // 4 Bytes
    FIsChanged: Boolean; // 1 Bytes
    FOnChanged: TNotifyEvent; // 16 Bytes
    FSavedStates: TObjectStack<TALPersistentObserver>; // 8 Bytes
    procedure DoChanged; virtual;
  protected
    function CreateSavedState: TALPersistentObserver; virtual;
  public
    constructor Create; virtual;
    destructor Destroy; override;
    procedure Reset; virtual;
    procedure BeginUpdate; virtual;
    procedure EndUpdate; virtual;
    procedure EndUpdateNoChanges; virtual;
    procedure SaveState; virtual;
    procedure RestoreState; virtual;
    procedure RestoreStateNoChanges; virtual;
    procedure Change; virtual;
    property OnChanged: TNotifyEvent read FOnChanged write FOnChanged;
    property IsChanged: Boolean read FIsChanged write FIsChanged;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~}
  TALTriplet<K,V,E> = record
    Key: K;
    Value: V;
    Extra: E;
    constructor Create(const AKey: K; const AValue: V; const AExtra: E);
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~}
  TALNameValuePairA = record
    Name: ansistring;
    Value: ansistring;
    constructor Create(const AName, AValue: ansistring);
  end;
  TALNameValueArrayA = Array of TALNameValuePairA;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  TALThreadQueueCleaner = Class(TThread)
  protected
    procedure Execute; override;
  public
    constructor Create;
    destructor Destroy; override;
    procedure AfterConstruction; override;
    procedure BeforeDestruction; override;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  TALWorkerThreadExecuteRefProc = reference to procedure(var AContext: Tobject);
  TALWorkerThreadExecuteObjProc = procedure(var AContext: Tobject) of object;
  TALWorkerThreadParallelRefProc = reference to procedure(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean);
  TALWorkerThreadParallelObjProc = procedure(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean) of object;
  TALWorkerThreadGetPriorityFunc = function(const AContext: Tobject): Int64 of object;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  TALWorkerThreadRequest = Class(Tobject)
  private
    FRefProc: TALWorkerThreadExecuteRefProc;
    FObjProc: TALWorkerThreadExecuteObjProc;
    FContext: Tobject;
    FPriority: Int64;
    FGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
    FSignal: TEvent;
    function GetPriority: Int64; inline;
  public
    constructor Create(
                  const AProc: TALWorkerThreadExecuteRefProc;
                  const AContext: Tobject;
                  const APriority: Int64;
                  const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                  const ASignal: TEvent); overload;
    constructor Create(
                  const AProc: TALWorkerThreadExecuteObjProc;
                  const AContext: Tobject;
                  const APriority: Int64;
                  const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                  const ASignal: TEvent); overload;
    destructor Destroy; override;
    property RefProc: TALWorkerThreadExecuteRefProc read FRefProc;
    property ObjProc: TALWorkerThreadExecuteObjProc read FObjProc;
    property Context: Tobject read FContext;
    property Priority: Int64 read GetPriority;
    property Signal: TEvent read FSignal;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~}
  TALWorkerThreadPool = class;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  TALWorkerThread = class(TThread)
  private
    FWorkerThreadPool: TALWorkerThreadPool;
    FSignal: TEvent;
    FWaiting: Boolean;
  protected
    procedure Execute; override;
  public
    constructor Create(const AWorkerThreadPool: TALWorkerThreadPool);
    destructor Destroy; override;
    property Signal: TEvent read FSignal;
    property Waiting: Boolean read fWaiting write fWaiting;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  TALWorkerThreadPool = Class(Tobject)
  public
    type
      // ------------------
      // TPriorityDirection
      TPriorityDirection = (lessThan, GreaterThan);
  private
    type
      // ----------------
      // TParallelContext
      TParallelContext = Class
      public
        RefProc: TALWorkerThreadParallelRefProc;
        ObjProc: TALWorkerThreadParallelObjProc;
        Context: TObject;
        CurrentIndex: Int64;
        ToIndex: Int64;
        Continue: Integer;
        Exhausted: Boolean;
        ActiveThreadCount: Integer;
        Error: Exception;
        Signal: TEvent;
        constructor Create;
        destructor Destroy; override;
      End;
  private
    fMaxThreadCount: integer;
    fPriorityStartingPoint: int64;
    fPriorityDirection: TPriorityDirection;
    fThreads: TObjectList<TALWorkerThread>;
    fRequests: TObjectList<TALWorkerThreadRequest>;
    function GetPriorityStartingPoint: int64;
    function GetPriorityStartingPointExt(const AContext: Tobject): Int64; inline;
    procedure SetPriorityStartingPoint(const Value: int64);
    procedure ParallelWorkerProc(var AContext: TObject);
  protected
    procedure EnqueueRequest(const ARequest: TALWorkerThreadRequest);
    function DequeueRequest: TALWorkerThreadRequest;
  public
    constructor Create(const AMaxThreadCount: integer);
    destructor Destroy; override;
    //Execute - TALWorkerThreadExecuteRefProc
    procedure Execute(
                const AProc: TALWorkerThreadExecuteRefProc;
                const AContext: Tobject; // Context will be free by the worker thread
                const APriority: Int64;
                const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                Const AAsync: Boolean = True); overload; virtual;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteRefProc;
                const AContext: Tobject; // Context will be free by the worker thread
                const APriority: Int64;
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteRefProc;
                const AContext: Tobject; // Context will be free by the worker thread
                const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteRefProc;
                const APriority: Int64;
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteRefProc;
                const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteRefProc;
                const AContext: Tobject; // Context will be free by the worker thread
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteRefProc;
                Const AAsync: Boolean = True); overload;
    //Execute - TALWorkerThreadExecuteObjProc
    procedure Execute(
                const AProc: TALWorkerThreadExecuteObjProc;
                const AContext: Tobject; // Context will be free by the worker thread
                const APriority: Int64;
                const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                Const AAsync: Boolean = True); overload; virtual;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteObjProc;
                const AContext: Tobject; // Context will be free by the worker thread
                const APriority: Int64;
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteObjProc;
                const AContext: Tobject; // Context will be free by the worker thread
                const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteObjProc;
                const APriority: Int64;
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteObjProc;
                const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteObjProc;
                const AContext: Tobject; // Context will be free by the worker thread
                Const AAsync: Boolean = True); overload;
    procedure Execute(
                const AProc: TALWorkerThreadExecuteObjProc;
                Const AAsync: Boolean = True); overload;
    // Parallel - TALWorkerThreadParallelRefProc
    procedure Parallel(
                const AFromIndex: Int64;
                const AToIndex: Int64;
                const AProc: TALWorkerThreadParallelRefProc;
                const AContext: TObject); overload; virtual;
    procedure Parallel(
                const AFromIndex: Int64;
                const AToIndex: Int64;
                const AProc: TALWorkerThreadParallelRefProc); overload;
    // Parallel - TALWorkerThreadParallelObjProc
    procedure Parallel(
                const AFromIndex: Int64;
                const AToIndex: Int64;
                const AProc: TALWorkerThreadParallelObjProc;
                const AContext: TObject); overload; virtual;
    procedure Parallel(
                const AFromIndex: Int64;
                const AToIndex: Int64;
                const AProc: TALWorkerThreadParallelObjProc); overload;
    // When dequeuing a request, we search for the one with a priority
    // that is closest to the PriorityStartingPoint, based on the specified PriorityDirection.
    // For example, consider a queue with requests having the following priorities: 25, 75, 100, 125, 150.
    // If PriorityStartingPoint is 110 and PriorityDirection is 'lessThan', then the dequeue operation
    // will return the request with a priority of 100.
    // Conversely, if PriorityStartingPoint is 110 and PriorityDirection is 'greaterThan',
    // it will return the request with a priority of 125.
    property PriorityStartingPoint: int64 read GetPriorityStartingPoint write SetPriorityStartingPoint;
    property PriorityDirection: TPriorityDirection read FPriorityDirection write FPriorityDirection;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  // TALWorkerContext is an example of a context object
  // that can be used with TALWorkerThread. However, using this
  // specific class is not required�any object type can be used as a context.
  TALWorkerContext = Class(TObject)
  protected
    // FLock is used to safely access FOwner members from a background thread.
    // Since FOwner can only be set to nil while FLock is held,
    // acquiring FLock guarantees that FOwner members remain valid during access.
    FLock: TObject;
    // If FManagedByWorkerThread is True (default), the instance's
    // lifecycle is managed by the worker thread and will be automatically released.
    // Otherwise, the initiator is responsible for releasing it.
    FManagedByWorkerThread: Boolean;
    // Reference to the object that initiated the task associated with this context.
    FOwner: TObject;
  public
    constructor Create(const AOwner: TObject); virtual;
    destructor Destroy; override;
    property Lock: TObject read FLock;
    property Owner: TObject read FOwner;
  End;

  // Below a sample of how to use a TALWorkerContext:
  // ------------------------------------------------
  // type
  //   TMyMap = class
  //   private
  //     type
  //       TDownloadMarkersContext = Class(TALWorkerContext)
  //       private
  //         function GetOwner: TMyMap;
  //       public
  //         MapID: Int64;
  //         constructor Create(const AOwner: TMyMap); reintroduce; virtual;
  //         Property Owner: TMyMap read GetOwner;
  //       End;
  //   private
  //     FMapID: Int64;
  //     FDownloadMarkersContext: TDownloadMarkersContext; // [MultiThread]
  //     class procedure DownloadMarkersBackgroundProc(var AContext: Tobject); virtual; // [MultiThread]
  //     procedure DownloadMarkers;
  //     procedure CancelDownloadMarkers;
  //   public
  //     constructor Create(const AMapID: Int64);
  //     procedure BeforeDestruction; override;
  //     property MapID: Int64 read FMapID;
  //   end;
  //
  // constructor TMyMap.TDownloadMarkersContext.Create(const AOwner: TMyMap);
  // begin
  //   inherited Create(AOwner);
  //   MapID := AOwner.MapID;
  // end;
  //
  // function TMyMap.TDownloadMarkersContext.GetOwner: TMyMap;
  // begin
  //   Result := TMyMap(FOwner);
  // end;
  //
  // constructor TMyMap.Create(const AMapID: Int64);
  // begin
  //   inherited create;
  //   FMapID := AMapID;
  //   DownloadMarkers;
  // end;
  //
  // procedure TMyMap.BeforeDestruction;
  // begin
  //   if BeforeDestructionExecuted then exit;
  //   CancelDownloadMarkers;
  //   inherited;
  // end;
  //
  // procedure TMyMap.DownloadMarkers;
  // begin
  //   FDownloadMarkersContext := TDownloadMarkersContext.Create(Self);
  //   Try
  //     TALNetHttpClientPool.Instance.Execute(
  //       DownloadMarkersBackgroundProc, // const AProc: TALWorkerThreadExecuteObjProc;
  //       FDownloadMarkersContext); // const AContext: Tobject; // Context will be free by the worker thread
  //   except
  //     ALFreeAndNil(FDownloadMarkersContext);
  //     Raise;
  //   End;
  // end;
  //
  // class procedure TMyMap.DownloadMarkersBackgroundProc(var AContext: Tobject);
  // begin
  //   var LContext := TDownloadMarkersContext(AContext);
  //   if LContext.FOwner = nil then exit;
  //
  //   var LHtml: String := '';
  //   try
  //     var LNetHttpClient := ALCreateNetHTTPClient;
  //     try
  //       LHtml := LNetHttpClient.Get('...MapID...');
  //     finally
  //       ALFreeAndNil(LNetHttpClient);
  //     end;
  //   Except
  //     On E: Exception do begin
  //       ALLog('TMyMap.DownloadMarkersBackgroundProc', E);
  //       LHtml := '';
  //     end;
  //   end;
  //
  //   if LContext.FOwner = nil then exit;
  //   TThread.queue(nil,
  //     procedure
  //     begin
  //       Try
  //         if LContext.FOwner <> nil then begin
  //           var LOwner := LContext.owner;
  //           LOwner.FDownloadMarkersContext := nil;
  //           // Success
  //           if LHtml <> '' then ...
  //           // Error
  //           else ...
  //         end;
  //       finally
  //         ALFreeAndNil(LContext);
  //       End;
  //     end);
  //   AContext := nil; // AContext will be free by TThread.queue
  // end;
  //
  // procedure TMyMap.CancelDownloadMarkers;
  // begin
  //   // The FDownloadMarkersContext pointer can only be
  //   // updated in the main thread, so there is no need
  //   // to lock its access for reading or updating.
  //   if FDownloadMarkersContext <> nil then begin
  //     var LContextToFree: TDownloadMarkersContext;
  //     var LLock := FDownloadMarkersContext.FLock;
  //     ALMonitorEnter(LLock{$IF defined(DEBUG)}, 'TMyMap.CancelDownloadMarkers'{$ENDIF});
  //     try
  //       if not FDownloadMarkersContext.FManagedByWorkerThread then LContextToFree := FDownloadMarkersContext
  //       else LContextToFree := nil;
  //       FDownloadMarkersContext.FOwner := nil;
  //       FDownloadMarkersContext := nil;
  //     Finally
  //       ALMonitorExit(LLock);
  //     End;
  //     ALFreeAndNil(LContextToFree);
  //   end;
  // end;

{$IF CompilerVersion <= 25} // xe4
type
  THorzRectAlign = (Center, Left, Right);
  TVertRectAlign = (Center, Top, Bottom);
{$ENDIF}

type

  TALBitSet32 = record
  private
    FBits: Cardinal;
  public
    procedure Clear;
    procedure MarkBit(const Index: Integer);
    procedure ClearBit(const Index: Integer);
    function HasBit(const Index: Integer): Boolean;
    function IsEmpty: Boolean;
    function FirstMarkedBit: Integer;
  end;

type

  // A fixed-size ring buffer that supports pushing/popping at both the front and back.
  // When full, pushBack overwrites the oldest element, and pushFront overwrites the element
  // at the opposite end. Random access is available via the default Items property.
  TALRingBuffer<T> = class
  private
    FBuffer: TArray<T>;
    FCapacity: Integer;  // Total capacity of the buffer.
    FBegin: Integer;     // Index of the first (oldest) element.
    FCount: Integer;     // Number of initialized elements.
    function BufferIndex(Index: Integer): Integer;
    function GetItem(Index: Integer): T;
    procedure SetItem(Index: Integer; const Value: T);
  public
    /// <summary>
    /// Creates an empty ring buffer with the given capacity.
    /// </summary>
    constructor Create(const ACapacity: Integer); overload;
    /// <summary>
    /// Removes all elements from the buffer.
    /// </summary>
    procedure Clear;
    /// <summary>
    /// Returns True if the buffer is empty.
    /// </summary>
    function Empty: Boolean;
    /// <summary>
    /// Returns the total capacity of the buffer.
    /// </summary>
    function Capacity: Integer;
    /// <summary>
    /// Returns the current number of elements in the buffer.
    /// </summary>
    function Count: Integer;
    /// <summary>
    /// Returns the oldest element.
    /// </summary>
    function Front: T;
    /// <summary>
    /// Returns the newest element.
    /// </summary>
    function Back: T;
    /// <summary>
    /// Removes and returns the front element.
    /// </summary>
    function PopFront: T;
    /// <summary>
    /// Removes and returns the back element.
    /// </summary>
    function PopBack: T;
    /// <summary>
    /// Inserts an element at the front. When full, the element at the back is overwritten.
    /// </summary>
    procedure PushFront(const AItem: T);
    /// <summary>
    /// Inserts an element at the back. When full, the element at the front is overwritten.
    /// </summary>
    procedure PushBack(const AItem: T);
    /// <summary>
    /// Random access (0 = oldest element).
    /// </summary>
    property Items[Index: Integer]: T read GetItem write SetItem; default;
  end;

type

  TALPointDType = array [0..1] of Double;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  {$IFNDEF ALCompilerVersionSupported132}
    {$MESSAGE WARN 'Check if System.Types.TPointf still having the same implementation and adjust the IFDEF'}
  {$ENDIF}
  PALPointD = ^TALPointD;
  TALPointD = record
    class function Create(const AX, AY: Double): TALPointD; overload; static; inline;
    class function Create(const APoint: TPoint): TALPointD; overload; static; inline;
    class function Create(const APoint: TpointF): TALPointD; overload; static; inline;

    class operator Add(const APoint1, APoint2: TALPointD): TALPointD;
    class operator Subtract(const APoint1, APoint2: TALPointD): TALPointD;
    class operator Equal(const APoint1, APoint2: TALPointD): Boolean;
    class operator NotEqual(const APoint1, APoint2: TALPointD): Boolean;
    class operator Implicit(const APoint: TPoint): TALPointD;
    class operator Negative(const APoint: TALPointD): TALPointD;
    class operator Multiply(const APoint1, APoint2: TALPointD): TALPointD;
    class operator Multiply(const APoint: TALPointD; const AFactor: Double): TALPointD;
    class operator Multiply(const AFactor: Double; const APoint: TALPointD): TALPointD;
    class operator Divide(const APoint: TALPointD; const AFactor: Double): TALPointD;

    class function PointInCircle(const Point, Center: TALPointD; const Radius: Double): Boolean; static; inline;
    function IsInCircle(const Center: TALPointD; const Radius: Double): Boolean;

    /// <summary> Zero point having values of (0, 0). </summary>
    class function Zero: TALPointD; inline; static;

    function Distance(const APoint: TALPointD): Double;
    // 3D cross-product with Z = 0
    function CrossProduct(const APoint: TALPointD): Double;
    function DotProduct(const APoint: TALPointD): Double; inline;

    procedure Offset(const APoint: TALPointD); overload; inline;
    procedure Offset(const APoint: TPointf); overload; inline;
    procedure Offset(const ADeltaX, ADeltaY: Double); overload; inline;
    procedure Offset(const APoint: TPoint); overload; inline;

    procedure SetLocation(const X, Y: Double); overload; deprecated 'Use ":=" assignment instead';
    procedure SetLocation(const P: TALPointD); overload; deprecated 'Use ":=" assignment instead';
    procedure SetLocation(const P: TPoint); overload; deprecated 'Use ":=" assignment instead';
    function Subtract(const Point: TALPointD): TALPointD; overload; deprecated 'Use TALPointD.Offset instead';
    function Subtract(const Point: TPoint): TALPointD; overload; deprecated 'Use TALPointD.Offset instead';
    function Add(const Point: TALPointD): TALPointD; overload; deprecated 'Use TALPointD.Offset instead';
    function Add(const Point: TPoint): TALPointD; overload; deprecated 'Use TALPointD.Offset instead';
    function Scale(const AFactor: Double): TALPointD; deprecated;
    function EqualsTo(const Point: TALPointD; const Epsilon: Double = 0): Boolean;

    function IsZero: Boolean;
    function Ceiling: TPoint;
    function Truncate: TPoint;
    function Round: TPoint;
    function RoundTo(const ADigit: TRoundToEXRangeExtended): TALPointD;
    function ReducePrecision: TPointf;
    /// <summary> Rounds the current point to the specified scale value
    /// <param name="AScale"> The scale of scene </param>
    /// <param name="APlaceBetweenPixels"> If <c>True</c> (by default) the resulting point moves to half scale </param>
    /// </summary>
    /// <returns> The current point after transformation </returns>
    function SnapToPixel(const AScale: Double; const APlaceBetweenPixels: Boolean = True): TALPointD;

    function Normalize: TALPointD;
    function Length: Double;
    function Rotate(const AAngle: Double): TALPointD;
    function Reflect(const APoint: TALPointD): TALPointD; inline;
    function MidPoint(const APoint: TALPointD): TALPointD; inline;
    function AngleCosine(const APoint: TALPointD): Double;
    function Angle(const APoint: TALPointD): Double;

    function Abs: Double;

    function ToString: String;

    case Integer of
      0: (V: TALPointDType;);
      1: (X: Double;
          Y: Double;);
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  {$IFNDEF ALCompilerVersionSupported132}
    {$MESSAGE WARN 'Check if System.Types.TPointf still having the same implementation and adjust the IFDEF'}
  {$ENDIF}
  TALPointFHelper = record helper for TPointF
    function RoundTo(const ADigit: TRoundToEXRangeExtended): TPointF;
    function ToString: String;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  {$IFNDEF ALCompilerVersionSupported132}
    {$MESSAGE WARN 'Check if System.Types.TSizef still having the same implementation and adjust the IFDEF'}
  {$ENDIF}
  PALSizeD = ^TALSizeD;
  TALSizeD = record
    cx: Double;
    cy: Double;
  public
    constructor Create(P: TALSizeD); overload;
    constructor Create(P: TSizeF); overload;
    constructor Create(const X, Y: Double); overload;
    // operator overloads
    class operator Equal(const Lhs, Rhs: TALSizeD): Boolean;
    class operator NotEqual(const Lhs, Rhs: TALSizeD): Boolean;
    class operator Add(const Lhs, Rhs: TALSizeD): TALSizeD;
    class operator Subtract(const Lhs, Rhs: TALSizeD): TALSizeD;

    /// <summary> Zero size having values of (0, 0). </summary>
    class function Zero: TALSizeD; inline; static;

    class operator Implicit(const Size: TALSizeD): TALPointD;
    class operator Implicit(const Point: TALPointD): TALSizeD;
    class operator Implicit(const Size: TSize): TALSizeD;

    function Ceiling: TSize;
    function Truncate: TSize;
    function Round: TSize;
    function RoundTo(const ADigit: TRoundToEXRangeExtended): TALSizeD;
    function ReducePrecision: TSizeF;

    // metods
    function Add(const Point: TALSizeD): TALSizeD;
    function Subtract(const Point: TALSizeD): TALSizeD;
    function Distance(const P2: TALSizeD): Double;
    function IsZero: Boolean;
    /// <summary>Returns size with swapped width and height</summary>
    function SwapDimensions: TALSizeD;
    // properties
    property Width: Double read cx write cx;
    property Height: Double read cy write cy;

    function ToString: String;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  {$IFNDEF ALCompilerVersionSupported132}
    {$MESSAGE WARN 'Check if System.Types.TSizef still having the same implementation and adjust the IFDEF'}
  {$ENDIF}
  TALSizeFHelper = record helper for TSizeF
    function ToString: String;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  {$IFNDEF ALCompilerVersionSupported132}
    {$MESSAGE WARN 'Check if System.Types.TRectf still having the same implementation and adjust the IFDEF'}
  {$ENDIF}
  PALRectD = ^TALRectD;
  TALRectD = record
  private
    function GetWidth: Double;
    procedure SetWidth(const Value: Double);
    function GetHeight: Double;
    procedure SetHeight(const Value: Double);
    function GetSize: TALSizeD;
    procedure SetSize(const Value: TALSizeD);
    function GetLocation: TALPointD;
  public
    constructor Create(const Origin: TALPointD); overload;                              // empty rect at given origin
    constructor Create(const Origin: TALPointD; const Width, Height: Double); overload; // at TPoint of origin with width and height
    constructor Create(const Left, Top, Right, Bottom: Double); overload;               // at Left, Top, Right, and Bottom
    constructor Create(const P1, P2: TALPointD; Normalize: Boolean = False); overload;  // with corners specified by p1 and p2
    constructor Create(const R: TALRectD; Normalize: Boolean = False); overload;
    constructor Create(const R: TRectF; Normalize: Boolean = False); overload;
    constructor Create(const R: TRect; Normalize: Boolean = False); overload;

    // operator overloads
    class operator Equal(const Lhs, Rhs: TALRectD): Boolean;
    class operator NotEqual(const Lhs, Rhs: TALRectD): Boolean;
    class operator Implicit(const Source: TRect): TALRectD;
    {$IFNDEF ALDPK} // << else i receive Unsupported language feature: 'operator explicit'
    class operator Explicit(const Source: TALRectD): TRect;
    {$ENDIF}

    // union of two rectangles
    class operator Add(const Lhs, Rhs: TALRectD): TALRectD;

    // intersection of two rectangles
    class operator Multiply(const Lhs, Rhs: TALRectD): TALRectD;

    class function Empty: TALRectD; inline; static;

    { This method is to be deprecated. It stretches current rectangle into designated area similarly to FitInto,
      but only when current rectangle is bigger than the area; otherwise, it only centers it. }
    function Fit(const BoundsRect: TALRectD): Double; // deprecated 'Please consider using FitInto instead.';

    { Stretches current rectangle into the designated area, preserving aspect ratio. Note that unlike Fit, when designated
      area is bigger than current rectangle, the last one will be stretched to fill designated area (while Fit would only
      center it). }
    function FitInto(const ADesignatedArea: TALRectD; out Ratio: Double): TALRectD; overload;
    function FitInto(const ADesignatedArea: TALRectD): TALRectD; overload;

    /// <summary> Places the rectangle at center of designated area without scaling </summary>
    function CenterAt(const ADesignatedArea: TALRectD): TALRectD;

    /// <summary> This method places the rectangle inside the designated area. If the rectangle is greater
    /// than the designated area then the source rectangle is scaled with aspect ratio.
    /// </summary>
    /// <param name="ADesignatedArea"> The place in which the current rectangle will be placed </param>
    /// <param name="AHorzAlign"> The horizontal arrangement, if the width of the rectangle is smaller than the width
    /// of the designated area. The <b>Center</b> by default </param>
    /// <param name="AVertAlign"> The vertical arrangement, if the height of the rectangle is smaller than the height
    /// of the designated area. The <b>Center</b> by default </param>
    /// <returns> The current rectangle after transformation </returns>
    function PlaceInto(
               const ADesignatedArea: TALRectD;
               const AHorzAlign: THorzRectAlign = THorzRectAlign.Center;
               const AVertAlign: TVertRectAlign = TVertRectAlign.Center): TALRectD;

    /// <summary> Rounds the location and size of the current rectangle to the specified value
    /// <param name="AScale"> The scale of scene </param>
    /// <param name="APlaceBetweenPixels"> If <c>True</c> (by default) the resulting rectangle moves to half scale </param>
    /// </summary>
    /// <returns> The current rectangle after transformation </returns>
    function SnapToPixel(const AScale: Double; const APlaceBetweenPixels: Boolean = True): TALRectD;

    //makes sure TopLeft is above and to the left of BottomRight
    procedure NormalizeRect;

    //returns true if left = right or top = bottom
    function IsEmpty: Boolean;

    //returns true if the point is inside the rect
    function Contains(const Pt: TALPointD): Boolean; overload;
    function Contains(const Pt: TPointf): Boolean; overload;

    // returns true if the rect encloses R completely
    function Contains(const R: TALRectD): Boolean; overload;

    // returns true if any part of the rect covers R
    function IntersectsWith(const R: TALRectD): Boolean;

    // computes an intersection of R1 and R2
    class function Intersect(const R1: TALRectD; const R2: TALRectD): TALRectD; overload; static;

    // replaces current rectangle with its intersection with R
    procedure Intersect(const R: TALRectD); overload;

    // computes a union of R1 and R2
    class function Union(const R1: TALRectD; const R2: TALRectD): TALRectD; overload; static;

    // replaces current rectangle with its union with R
    procedure Union(const R: TALRectD); overload;

    // creates a minimal rectangle that contains all points from array Points
    class function Union(const Points: Array of TALPointD): TALRectD; overload; static;

    // offsets the rectangle origin relative to current position
    procedure Offset(const DX, DY: Double); overload;
    procedure Offset(const Point: TALPointD); overload;
    procedure Offset(const Point: TPointf); overload;

    // sets new origin
    procedure SetLocation(const X, Y: Double); overload;
    procedure SetLocation(const Point: TALPointD); overload;
    procedure SetLocation(const Point: TPointf); overload;

    // inflate by DX and DY
    procedure Inflate(const DX, DY: Double); overload;

    // inflate in all directions
    procedure Inflate(const DL, DT, DR, DB: Double); overload;

    //returns the center point of the rectangle;
    function CenterPoint: TALPointD;

    function Ceiling: TRect;
    function Truncate: TRect;
    function Round: TRect;
    function RoundTo(const ADigit: TRoundToEXRangeExtended): TALRectD;
    function ReducePrecision: TRectF;

    function EqualsTo(const R: TALRectD; const Epsilon: Double = 0): Boolean;

    {
    function SplitRect(SplitType: TSplitRectType; Size: Integer): TRect; overload;
    function SplitRect(SplitType: TSplitRectType; Percent: Double): TRect; overload;
    }

    // changing the width is always relative to Left;
    property Width: Double read GetWidth write SetWidth;
    // changing the Height is always relative to Top
    property Height: Double read GetHeight write SetHeight;

    property Size: TALSizeD read GetSize write SetSize;

    property Location: TALPointD read GetLocation write SetLocation;

    function ToString: String;

  case Integer of
    0: (Left, Top, Right, Bottom: Double);
    1: (TopLeft, BottomRight: TALPointD);
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  {$IFNDEF ALCompilerVersionSupported132}
    {$MESSAGE WARN 'Check if System.Types.TRectf still having the same implementation and adjust the IFDEF'}
  {$ENDIF}
  TALRectFHelper = record helper for TRectF
    function RoundTo(const ADigit: TRoundToEXRangeExtended): TRectF;
    function ToString: String;
  end;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  {$IFNDEF ALCompilerVersionSupported132}
    {$MESSAGE WARN 'Check if System.Types.TRect still having the same implementation and adjust the IFDEF'}
  {$ENDIF}
  TALRectHelper = record helper for TRect
    function ToString: String;
  end;


{~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
{$IFNDEF ALCompilerVersionSupported132}
  {$MESSAGE WARN 'Check if System.Types.xxx functions below still have the same implementations and adjust the IFDEF'}
{$ENDIF}
function ALRectWidth(const Rect: TRect): Integer; inline; overload;
function ALRectWidth(const Rect: TRectF): Single; inline; overload;
function ALRectWidth(const Rect: TALRectD): Double; inline; overload;
function ALRectHeight(const Rect: TRect): Integer; inline; overload;
function ALRectHeight(const Rect: TRectF): Single; inline; overload;
function ALRectHeight(const Rect: TALRectD): Double; inline; overload;
function ALOffsetRect(var R: TRect; DX, DY: Integer): Boolean; inline; overload;
function ALOffsetRect(var R: TRectf; DX, DY: single): Boolean; inline; overload;
function ALOffsetRect(var R: TALRectD; DX, DY: double): Boolean; overload;
function ALRectCenter(var R: TRect; const Bounds: TRect): TRect; inline; overload;
function ALRectCenter(var R: TRectf; const Bounds: TRectf): TRectf; inline; overload;
function ALRectCenter(var R: TALRectD; const Bounds: TALRectD): TALRectD; overload;
function ALIntersectRect(out Rect: TALRectD; const R1, R2: TALRectD): Boolean;
function ALUnionRect(out Rect: TALRectD; const R1, R2: TALRectD): Boolean;
function ALScaleRect(const Rect: TRectF; const Ratio: Single): TRectF; inline; overload;
function ALScaleRect(const Rect: TALRectD; const Ratio: Double): TALRectD; inline; overload;

{**************************************************************************************************************************}
function ALRectFitInto(const R: TRectf; const Bounds: TRectf; const CenterAt: TpointF; out Ratio: Single): TRectF; overload;
function ALRectFitInto(const R: TRectf; const Bounds: TRectf; const CenterAt: TpointF): TRectF; overload;
function ALRectFitInto(const R: TRectf; const Bounds: TRectF; out Ratio: Single): TRectF; overload;
function ALRectFitInto(const R: TRectf; const Bounds: TRectF): TRectF; overload;
function ALRectPlaceInto(const R: TRectf; const Bounds: TRectf; const CenterAt: TpointF; out Ratio: Single): TRectF; overload;
function ALRectPlaceInto(const R: TRectf; const Bounds: TRectf; const CenterAt: TpointF): TRectF; overload;
function ALRectPlaceInto(const R: TRectf; const Bounds: TRectF; out Ratio: Single; const AHorzAlign: THorzRectAlign = THorzRectAlign.Center; const AVertAlign: TVertRectAlign = TVertRectAlign.Center): TRectF; overload;
function ALRectPlaceInto(const R: TRectf; const Bounds: TRectF; const AHorzAlign: THorzRectAlign = THorzRectAlign.Center; const AVertAlign: TVertRectAlign = TVertRectAlign.Center): TRectF; overload;

type

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  EALException = class(Exception)
  public
    constructor Create(const Msg: AnsiString); overload;
    constructor Create(const Msg: string); overload;
    constructor CreateFmt(const Msg: ansistring; const Args: array of const); overload;
    constructor CreateFmt(const Msg: string; const Args: array of const); overload;
  end;

{~~}
Type
  TalLogType = (VERBOSE, DEBUG, INFO, WARN, ERROR, ASSERT);
  TALCustomLogMsgProc = procedure(Const Tag: String; Const msg: String; const &Type: TalLogType) of object;
  TALCustomLogExceptionProc = procedure(Const Tag: String; Const E: Exception; const &Type: TalLogType) of object;

Var
  ALDisableLog: Boolean = False;
  /// <summary>
  ///   LogHistory is useful for error reporting, allowing the last printed logs
  ///   to be included in the report. To enable it, set ALMaxLogHistory > 0.
  /// </summary>
  ALMaxLogHistory: integer = 0;
  ALCustomLogMsgProc: TALCustomLogMsgProc = nil;
  ALCustomLogExceptionProc: TALCustomLogExceptionProc = nil;
  /// <summary>
  ///   Optional log stream. When not nil, logs are written only to this stream
  ///   and platform logging is disabled.
  /// </summary>
  ALLogStream: TStream = nil;

procedure _ALLog(
            Const Tag: String;
            Const msg: String;
            Const &Type: TalLogType;
            Const ThreadID: TThreadID;
            Const CanPreserve: boolean);
procedure ALLog(Const Tag: String; Const msg: String; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: String; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: String; Const E: Exception; const &Type: TalLogType = TalLogType.ERROR); overload;
procedure ALLog(Const Tag: String; const TagArgs: array of const; Const msg: String; const msgArgs: array of const; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: String; Const msg: String; const msgArgs: array of const; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: String; const Args: array of const; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: String; const Args: array of const; Const E: Exception; const &Type: TalLogType = TalLogType.ERROR); overload;
procedure ALLog(Const Tag: AnsiString; Const msg: AnsiString; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: AnsiString; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: AnsiString; Const E: Exception; const &Type: TalLogType = TalLogType.ERROR); overload;
procedure ALLog(Const Tag: AnsiString; const TagArgs: array of const; Const msg: AnsiString; const msgArgs: array of const; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: AnsiString; Const msg: AnsiString; const msgArgs: array of const; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: AnsiString; const Args: array of const; const &Type: TalLogType = TalLogType.VERBOSE); overload;
procedure ALLog(Const Tag: AnsiString; const Args: array of const; Const E: Exception; const &Type: TalLogType = TalLogType.ERROR); overload;
function ALGetLogHistory(const AIgnoreLastLogItemMsg: Boolean = False): String;

type

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  TALRefCountObject = Class(TObject)
  private
    FRefCount: Integer;
  public
    constructor Create; virtual;
    destructor Destroy; override;
    function GetRefCount: Integer;
    function IncreaseRefCount: TALRefCountObject; virtual;
    procedure DecreaseRefCount;
  End;

type
  TALCustomDelayedFreeObjectProc = procedure(var aObject: Tobject) of object;

var
  ALCustomDelayedFreeObjectProc: TALCustomDelayedFreeObjectProc = nil;

{$IF CompilerVersion >= 34} // sydney
Procedure ALFreeAndNil(const [ref] Obj: TObject; const ADelayed: boolean = false); inline;
{$ELSE}
Procedure ALFreeAndNil(var Obj; const ADelayed: boolean = false); inline;
{$ENDIF}

{******************************************}
Function AlBoolToInt(Value:Boolean):Integer;
Function AlIntToBool(Value:integer):boolean;
Function ALMediumPos(LTotal, LBorder, LObject : integer):Integer;
function ALTryRGBAHexToAlphaColor(const aHexValue: String; out AAlphaColor: TAlphaColor): Boolean;
function ALRGBAHexToAlphaColor(const aHexValue: String): TAlphaColor;
function ALTryARGBHexToAlphaColor(const aHexValue: String; out AAlphaColor: TAlphaColor): Boolean;
function ALARGBHexToAlphaColor(const aHexValue: String): TAlphaColor;
function ALAlphaColorToRGBHex(const aAlphaColor: TAlphaColor): String;
function ALCeil(const X: Single; const Epsilon: Single = 0): Integer; overload;
function ALCeil(const X: Double; const Epsilon: Double = 0): Integer; overload;
function ALCeil(const X: Extended; const Epsilon: Extended = 0): Integer; overload;
function ALFloor(const X: Single; const Epsilon: Single = 0): Integer; overload;
function ALFloor(const X: Double; const Epsilon: Double = 0): Integer; overload;
function ALFloor(const X: Extended; const Epsilon: Extended = 0): Integer; overload;

{**************************************************************************************************************}
function  ALIfThen(AValue: Boolean; const ATrue: Integer; const AFalse: Integer = 0): Integer; overload; inline;
function  ALIfThen(AValue: Boolean; const ATrue: Int64; const AFalse: Int64 = 0): Int64; overload; inline;
function  ALIfThen(AValue: Boolean; const ATrue: UInt64; const AFalse: UInt64 = 0): UInt64; overload; inline;
function  ALIfThen(AValue: Boolean; const ATrue: Single; const AFalse: Single = 0): Single; overload; inline;
function  ALIfThen(AValue: Boolean; const ATrue: Double; const AFalse: Double = 0): Double; overload; inline;
function  ALIfThen(AValue: Boolean; const ATrue: Extended; const AFalse: Extended = 0): Extended; overload; inline;
function  ALIfThenA(AValue: Boolean; const ATrue: AnsiString; AFalse: AnsiString = ''): AnsiString; overload; inline;
function  ALIfThenW(AValue: Boolean; const ATrue: String; AFalse: String = ''): String; overload; inline;

const
  ALMsPerSec = 1000;
  ALNanosPerMs = 1000000;
  ALNanosPerSec = 1000000000;
  ALSecondsPerNano = 1E-9;

{********************************}
function ALElapsedTimeNano: int64;
function ALElapsedTimeMillisAsDouble: Double;
function ALElapsedTimeMillisAsInt64: int64;
function ALElapsedTimeSecondsAsDouble: Double;
function ALElapsedTimeSecondsAsInt64: int64;

Type
  TALLatLng = record
    Latitude: Double;
    Longitude: Double;
    class function Create(const ALatitude: Double; const ALongitude: Double): TALLatLng; static; inline;
    function IsValid: Boolean;
  end;

function ALIsValidLatlng(const ALatitude, ALongitude: Double): Boolean;
function ALGetDistanceBetween2Points(const ALatitude1, ALongitude1, ALatitude2, ALongitude2: Double): Double{meters};

function  ALGetAppVersionA: AnsiString;
function  ALGetAppVersionW: String;
function  ALSemanticVersionToInt64(const AVersion: string): Int64;
function  ALInt64ToSemanticVersionA(const AVersion: Int64): AnsiString; overload;
function  ALInt64ToSemanticVersionW(const AVersion: Int64): string; overload;

{$IFDEF MSWINDOWS}
{$IFNDEF ALCompilerVersionSupported132}
  {$MESSAGE WARN 'Check if EnumDynamicTimeZoneInformation/SystemTimeToTzSpecificLocalTimeEx/TzSpecificLocalTimeToSystemTimeEx are still not declared in Winapi.Windows and adjust the IFDEF'}
{$ENDIF}
{$WARNINGS OFF}
function EnumDynamicTimeZoneInformation(dwIndex: DWORD; lpTimeZoneInformation: PDynamicTimeZoneInformation): DWORD; stdcall; external advapi32 delayed;
function SystemTimeToTzSpecificLocalTimeEx(lpTimeZoneInformation: PDynamicTimeZoneInformation; var lpUniversalTime, lpLocalTime: TSystemTime): BOOL; stdcall; external Kernel32 delayed;
function TzSpecificLocalTimeToSystemTimeEx(lpTimeZoneInformation: PDynamicTimeZoneInformation; var lpLocalTime, lpUniversalTime: TSystemTime): BOOL; stdcall; external Kernel32 delayed;
{$WARNINGS ON}
Function ALGetDynamicTimeZoneInformations: Tarray<TDynamicTimeZoneInformation>;
Function ALGetDynamicTimeZoneInformation(const aTimeZoneKeyName: String): TDynamicTimeZoneInformation;
function ALFileTimeToDateTime(const AFileTime: TFileTime): TDateTime;
{$ENDIF}
function AlLocalDateTimeToUTC(Const aLocalDateTime: TDateTime): TdateTime; overload;
function AlUTCDateTimeToLocal(Const aUTCDateTime: TDateTime): TdateTime; overload;
{$IFDEF MSWINDOWS}
Function AlLocalDateTimeToUTC(const aTimeZoneKeyName: String; aLocalDateTime: TdateTime): TdateTime; overload;
Function AlLocalDateTimeToUTC(const aTimeZoneInformation: TDynamicTimeZoneInformation; aLocalDateTime: TdateTime): TdateTime; overload;
Function AlUTCDateTimeToLocal(const aTimeZoneKeyName: String; aUTCDateTime: TdateTime): TdateTime; overload;
Function AlUTCDateTimeToLocal(const aTimeZoneInformation: TDynamicTimeZoneInformation; aUTCDateTime: TdateTime): TdateTime; overload;
{$ENDIF}
{$IFDEF IOS}
function ALNSDateToUTCDateTime(const ADateTime: NSDate): TDateTime;
{$ENDIF}
function ALGetIanaTimeZoneId: String;
function ALUTCNow: TDateTime;
function ALUnixMsToDateTime(const aValue: Int64): TDateTime;
function ALDateTimeToUnixMs(const aValue: TDateTime): Int64;
Function ALInc(var x: integer; const Count: integer = 1): Integer;
procedure ALAssignError(Const ASource: TObject; const ADest: Tobject);
procedure ALMove(const Source; var Dest; Count: NativeInt); inline;
function ALSameBytes(const ABytes1: TBytes; const ABytes2: TBytes): Boolean;
procedure ALMonitorEnter(const AObject: TObject {$IF defined(DEBUG)}; const ATag: string = ''{$ENDIF}); inline;
procedure ALMonitorExit(const AObject: TObject {$IF defined(DEBUG)}; const ATag: string = ''{$ENDIF}); inline;
{$IFDEF MSWINDOWS}
function ALIsAlreadyRunning(const AMutexName: String): Boolean;

type
  TALConsoleColor = (
    ccRed,
    ccDarkRed,
    ccBlue,
    ccDarkBlue,
    ccGreen,
    ccDarkGreen,
    ccYellow,
    ccDarkYellow,
    ccAqua,
    ccDarkAqua,
    ccPurple,
    ccDarkPurple,
    ccGrey,
    ccBlack,
    ccWhite,
    ccDarkWhite);

function ALConsoleForegroundColorToCode(const AColor : TALConsoleColor): Word;
function ALConsoleBackgroundColorToCode(const AColor : TALConsoleColor): Word;
function ALConsoleCodeToForegroundColor(const ACode : Word): TALConsoleColor;
function ALConsoleCodeToBackgroundColor(const ACode : Word): TALConsoleColor;
procedure ALGetConsoleColors(out AForegroundColor: TALConsoleColor; out ABackgroundColor: TALConsoleColor);
procedure ALSetConsoleColors(const AForegroundColor: TALConsoleColor; const ABackgroundColor: TALConsoleColor);
Procedure ALWriteLN(const AStr: AnsiString); overload;
Procedure ALWriteLN(const AStr: AnsiString; const aForegroundColor: TALConsoleColor); overload;
Procedure ALWriteLN(const AStr: AnsiString; const aForegroundColor: TALConsoleColor; const aBackgroundColor: TALConsoleColor); overload;
Procedure ALWriteLN(const AStr: String); overload;
Procedure ALWriteLN(const AStr: String; const aForegroundColor: TALConsoleColor); overload;
Procedure ALWriteLN(const AStr: String; const aForegroundColor: TALConsoleColor; const aBackgroundColor: TALConsoleColor); overload;
{$ENDIF}

{~~~}
const

  ALMAXUInt64: UInt64 = 18446744073709551615;
  ALMAXInt64: Int64 = 9223372036854775807;
  ALMAXUInt: cardinal = 4294967295;
  ALMAXInt: int32 = 2147483647;
  ALNullDate = 0; // There are no TDateTime values from �1 through 0
                  // dt := -0.5;
                  // writeln(formatFloat('0.0', dt));                    => -0.5
                  // writeln(DateTimeToStr(dt));                         => 1899/12/30 12:00:00.000
                  //
                  // dt := encodedatetime(1899,12,30,12,00,00,000);
                  // writeln(formatFloat('0.0', dt));                    => 0.5
                  // writeln(DateTimeToStr(dt));                         => 1899/12/30 12:00:00.000
                  //
                  // also -0.5 have the advantage to be in the form
                  // m*2^e (-1*2^-1) with mean we don't need to use
                  // samevalue to compare
                  // https://stackoverflow.com/questions/41779801/single-double-and-precision
                  //
                  // but finally -0.5 have a big drawback, if you convert it to string and back
                  // to datetime then you will obtain 0.5 ! same if you convert it to unix and
                  // back to datetime :( so i decide that 0 if more suitable than -0.5
  ALNullLatLng = 999; // 999 because 0 is a valid latitude/longitude

implementation

uses
  system.Rtti,
  System.RTLConsts,
  {$IF defined(MSWindows)}
  Winapi.MMSystem,
  {$ENDIF}
  {$IF defined(ANDROID)}
  Posix.Sched,
  Androidapi.JNI.GraphicsContentViewText,
  Androidapi.JNI.App,
  Androidapi.JNI.JavaTypes,
  Androidapi.JNI.Util,
  Androidapi.Helpers,
  Posix.Time,
  {$ENDIF}
  {$IF defined(IOS)}
  Posix.Sched,
  iOSapi.Helpers,
  Macapi.Helpers,
  Macapi.Mach,
  {$ENDIF}
  {$IF defined(ALMacOS)}
  Macapi.Foundation,
  Macapi.Helpers,
  Macapi.Mach,
  {$ENDIF}
  system.DateUtils,
  System.UIConsts,
  System.Diagnostics,
  Alcinoe.FileUtils,
  Alcinoe.Localization,
  Alcinoe.StringUtils;

{***************************************}
constructor TALPersistentObserver.Create;
begin
  inherited create;
  FUpdateCount := 0;
  FIsChanged := False;
  FOnChanged := nil;
  FSavedStates := nil;
end;

{***************************************}
destructor TALPersistentObserver.Destroy;
begin
  ALFreeAndNil(FSavedStates);
  Inherited;
end;

{*********************************************************************}
function TALPersistentObserver.CreateSavedState: TALPersistentObserver;
begin
  result := TALPersistentObserver(classtype.Create);
end;

{************************************}
procedure TALPersistentObserver.Reset;
begin
  // Virtual
end;

{******************************************}
procedure TALPersistentObserver.BeginUpdate;
begin
  Inc(FUpdateCount);
end;

{****************************************}
procedure TALPersistentObserver.EndUpdate;
begin
  if FUpdateCount > 0 then
  begin
    Dec(FUpdateCount);
    if (FUpdateCount = 0) and (FIsChanged) then
      try
        DoChanged;
      finally
        FIsChanged := False;
      end;
  end;
end;

{*************************************************}
procedure TALPersistentObserver.EndUpdateNoChanges;
begin
  if FUpdateCount > 0 then
  begin
    Dec(FUpdateCount);
    if (FUpdateCount = 0) and (FIsChanged) then
      // If execution reaches this point, it means there was no previously unclosed
      // beginUpdate since FUpdateCount is 0. Therefore, ignoring the doChanged
      // call here will not affect any prior beginUpdate operations.
      FIsChanged := False;
  end;
end;

{****************************************}
procedure TALPersistentObserver.SaveState;
begin
  if FSavedStates = nil then
    FSavedStates := TObjectStack<TALPersistentObserver>.Create(True{AOwnsObjects});
  var LSavedState := CreateSavedState;
  if LSavedState.classtype <> classtype then
    Raise Exception.create('The saved state type returned by "CreateSavedState" does not match the current object type');
  LSavedState.Assign(self);
  FSavedStates.Push(LSavedState);
end;

{*******************************************}
procedure TALPersistentObserver.RestoreState;
begin
  if (FSavedStates = nil) or
     (FSavedStates.Count = 0) then
    raise Exception.Create('No saved state available');
  var LSavedState := FSavedStates.extract;
  try
    Assign(LSavedState);
  finally
    ALFreeAndNil(LSavedState);
  end;
end;

{****************************************************}
procedure TALPersistentObserver.RestoreStateNoChanges;
begin
  BeginUpdate;
  try
    RestoreState;
  finally
    EndUpdateNoChanges;
  end;
end;

{****************************************}
procedure TALPersistentObserver.DoChanged;
begin
  if Assigned(OnChanged) then
    OnChanged(Self);
end;

{*************************************}
procedure TALPersistentObserver.Change;
begin
  FIsChanged := True;
  if (FUpdateCount = 0) then
  begin
    try
      DoChanged;
    finally
      FIsChanged := False;
    end;
  end;
end;

{************************************************************************************}
constructor TALTriplet<K,V,E>.Create(const AKey: K; const AValue: V; const AExtra: E);
begin
  Key := AKey;
  Value := AValue;
  Extra := AExtra;
end;

{********************************************************************}
constructor TALNameValuePairA.Create(const AName, AValue: ansiString);
begin
  Name := AName;
  Value := AValue;
end;

{***************************************}
constructor TALThreadQueueCleaner.Create;
begin
  // No initialization required. This thread is
  // used only as an owner for TThread.Queue callbacks.
end;

{***************************************}
destructor TALThreadQueueCleaner.Destroy;
begin
  // Cancel any pending callbacks queued with this thread as their owner.
  RemoveQueuedEvents(Self);
end;

{************************************************}
procedure TALThreadQueueCleaner.AfterConstruction;
begin
  // No post-construction processing required.
end;

{************************************************}
procedure TALThreadQueueCleaner.BeforeDestruction;
begin
  // No pre-destruction processing required.
end;

{**************************************}
procedure TALThreadQueueCleaner.Execute;
begin
  // No thread execution required. This instance is
  // used solely to identify queued callbacks.
end;

{****************************************}
constructor TALWorkerThreadRequest.Create(
              const AProc: TALWorkerThreadExecuteRefProc;
              const AContext: Tobject;
              const APriority: Int64;
              const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
              const ASignal: TEvent);
begin
  FRefProc := AProc;
  FContext := AContext;
  FPriority := APriority;
  FGetPriorityFunc := AGetPriorityFunc;
  FSignal := ASignal;
end;

{****************************************}
constructor TALWorkerThreadRequest.Create(
              const AProc: TALWorkerThreadExecuteObjProc;
              const AContext: Tobject;
              const APriority: Int64;
              const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
              const ASignal: TEvent);
begin
  FObjProc := AProc;
  FContext := AContext;
  FPriority := APriority;
  FGetPriorityFunc := AGetPriorityFunc;
  FSignal := ASignal;
end;

{****************************************}
destructor TALWorkerThreadRequest.Destroy;
begin
  ALFreeAndNil(FContext);
  inherited;
end;

{*************************************************}
function TALWorkerThreadRequest.GetPriority: Int64;
begin
  if Assigned(FGetPriorityFunc) then result := fGetPriorityFunc(FContext)
  else result := FPriority;
end;

{*******************************************************************************}
constructor TALWorkerThread.Create(const AWorkerThreadPool: TALWorkerThreadPool);
begin
  inherited Create(True);
  FSignal := TEvent.Create(nil{EventAttributes}, false{ManualReset}, false{InitialState}, ''{Name});
  FWaiting := False;
  FWorkerThreadPool := AWorkerThreadPool;
  {$IF defined(ANDROID) or defined(IOS)}
  Policy := SCHED_OTHER;
  priority := sched_get_priority_min(SCHED_OTHER);
  {$ENDIF}
end;

{*********************************}
destructor TALWorkerThread.Destroy;
begin
  Terminate;
  If Suspended then start;
  FSignal.setevent;
  WaitFor;
  ALfreeandNil(FSignal);
  inherited;
end;

{********************************}
procedure TALWorkerThread.Execute;
begin
  while not terminated do begin

    //Try to get a request in the queue
    var LWorkerThreadRequest := FWorkerThreadPool.DequeueRequest;
    if LWorkerThreadRequest <> nil then begin
      try
        try
          {$IF defined(ios)}
          //If you write a loop that creates many temporary objects.
          //You may use an autorelease pool block inside the loop to
          //dispose of those objects before the next iteration. Using an
          //autorelease pool block in the loop helps to reduce the maximum
          //memory footprint of the application.
          var LAutoReleasePool := TNSAutoreleasePool.Create;
          try
          {$ENDIF}
            {$IFDEF DEBUG}
            //ALLog(
            //  ClassName + '.Execute',
            //  'Request.Priority:' + ALIntToStrW(LWorkerThreadRequest.Priority) + ' | ' +
            //  'PriorityStartingPoint:' + ALIntToStrW(FWorkerThreadPool.PriorityStartingPoint) + ' | ' +
            //  'PriorityDirection:' + TRttiEnumerationType.GetName(FWorkerThreadPool.PriorityDirection));
            {$ENDIF}
            if assigned(LWorkerThreadRequest.ObjProc) then LWorkerThreadRequest.ObjProc(LWorkerThreadRequest.FContext)
            else LWorkerThreadRequest.RefProc(LWorkerThreadRequest.FContext);
          {$IF defined(ios)}
          finally
            LAutoReleasePool.release;
          end;
          {$ENDIF}
        finally
          if LWorkerThreadRequest.Signal <> nil then LWorkerThreadRequest.Signal.SetEvent;
          alFreeAndNil(LWorkerThreadRequest);
        end;
      except
        on E: Exception do
          ALLog('TALWorkerThread.Execute', E);
      end;
    end

    // else wait the signal
    else begin
      FWaiting := True;
      fSignal.WaitFor(INFINITE);
      FWaiting := False;
    end;

  end;
end;

{******************************************}
constructor TALWorkerThreadPool.TParallelContext.Create;
begin
  inherited;
  RefProc := nil;
  ObjProc := nil;
  Context := nil;
  CurrentIndex := 0;
  ToIndex := 0;
  Continue := 1;
  Exhausted := False;
  ActiveThreadCount := 0;
  Error := nil;
  Signal := TEvent.Create(nil{EventAttributes}, false{ManualReset}, false{InitialState}, ''{Name});
end;

{**********************************}
destructor TALWorkerThreadPool.TParallelContext.Destroy;
begin
  ALFreeAndNil(Error);
  ALFreeAndNil(Signal);
  Inherited;
end;

{*********************************************************************}
constructor TALWorkerThreadPool.Create(const AMaxThreadCount: integer);
begin
  if AMaxThreadCount <= 0 then raise EArgumentOutOfRangeException.Create('AMaxThreadCount');
  FMaxThreadCount := AMaxThreadCount;
  fPriorityStartingPoint := 0;
  fPriorityDirection := TPriorityDirection.GreaterThan;
  fThreads:= TObjectList<TALWorkerThread>.create(true{aOwnObjects});
  fRequests:= TObjectList<TALWorkerThreadRequest>.create(true{aOwnObjects});
end;

{*************************************}
destructor TALWorkerThreadPool.Destroy;
begin
  ALFreeandNil(fThreads);
  ALFreeandNil(fRequests);
  inherited;
end;

{***********************************************************}
function TALWorkerThreadPool.GetPriorityStartingPoint: int64;
begin
  result := AtomicCmpExchange(FPriorityStartingPoint{Target},0{NewValue},0{Comparand});
end;

{***************************************************************************************}
function TALWorkerThreadPool.GetPriorityStartingPointExt(const AContext: Tobject): Int64;
begin
  result := GetPriorityStartingPoint;
end;

{*************************************************************************}
procedure TALWorkerThreadPool.SetPriorityStartingPoint(const Value: int64);
begin
  AtomicExchange(FPriorityStartingPoint{Target},Value{Value});
end;

{***********************************************************************************}
procedure TALWorkerThreadPool.EnqueueRequest(const ARequest: TALWorkerThreadRequest);
begin

  // Keep the request inaccessible until a worker has been started or signalled.
  // On failure, return ownership to Execute before propagating the exception.
  TMonitor.Enter(fRequests);
  try
    TMonitor.Enter(fThreads);
    try
      fRequests.Add(ARequest);
      try
        for var I := 0 to fThreads.Count - 1 do begin
          if fThreads[I].Waiting then begin
            fThreads[I].Signal.SetEvent;
            fThreads[I].Waiting := False;
            Exit;
          end;
        end;

        if fThreads.Count < FMaxThreadCount then begin
          // Reserve the list slot before starting a thread.
          fThreads.Capacity := Max(fThreads.Capacity, fThreads.Count + 1);
          var LWorkerThread := TALWorkerThread.Create(Self);
          try
            LWorkerThread.Start;
          except
            ALFreeAndNil(LWorkerThread);
            raise;
          end;
          fThreads.Add(LWorkerThread);
        end
        else begin
          for var I := 0 to fThreads.Count - 1 do
            fThreads[I].Signal.SetEvent;
        end;
      except
        fRequests.Extract(ARequest);
        raise;
      end;
    finally
      TMonitor.Exit(fThreads);
    end;
  finally
    TMonitor.Exit(fRequests);
  end;

end;

{******************************************************************}
function TALWorkerThreadPool.DequeueRequest: TALWorkerThreadRequest;
begin
  var LPriorityStartingPoint := GetPriorityStartingPoint;
  TMonitor.Enter(fRequests);
  try

    var LLesserThanFoundIndex := -1;
    Var LLesserThanFoundCompare := -ALMaxint64;
    var LGreaterThanFoundIndex := -1;
    Var LGreaterThanFoundCompare := ALMaxint64;

    for Var I := 0 to fRequests.Count - 1 do begin
      var LCompare := fRequests[i].Priority - LPriorityStartingPoint;
      if (LCompare > 0) then begin
        if (LCompare <= LGreaterThanFoundCompare) then begin
          LGreaterThanFoundCompare := LCompare;
          LGreaterThanFoundIndex := i;
        end
      end
      else if (LCompare < 0) then begin
        if (LCompare >= LLesserThanFoundCompare) then begin
          LLesserThanFoundCompare := LCompare;
          LLesserThanFoundIndex := i;
        end
      end
      else begin
        LGreaterThanFoundIndex := i;
        LLesserThanFoundIndex := i;
        break;
      end;
    end;

    if (PriorityDirection = TPriorityDirection.GreaterThan) then begin
      if LGreaterThanFoundIndex > -1 then result := fRequests.ExtractAt(LGreaterThanFoundIndex)
      else if LLesserThanFoundIndex > -1 then result := fRequests.ExtractAt(LLesserThanFoundIndex)
      else result := nil;
    end
    else begin
      if LLesserThanFoundIndex > -1 then result := fRequests.ExtractAt(LLesserThanFoundIndex)
      else if LGreaterThanFoundIndex > -1 then result := fRequests.ExtractAt(LGreaterThanFoundIndex)
      else result := nil;
    end;

  finally
    TMonitor.Exit(fRequests);
  end;
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteRefProc;
            const AContext: Tobject; // Context will be free by the worker thread
            const APriority: Int64;
            const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
            Const AAsync: Boolean = True);
begin
  Var LSignal: TEvent := nil;
  if not AAsync then LSignal := TEvent.Create(nil{EventAttributes}, false{ManualReset}, false{InitialState}, ''{Name});
  try
    var LWorkerThreadRequest := TALWorkerThreadRequest.Create(
                                  AProc, // const AProc: TALWorkerThreadExecuteRefProc;
                                  AContext, // const AContext: Tobject;
                                  APriority, // const APriority: Int64;
                                  AGetPriorityFunc, // const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                                  LSignal); // const ASignal: TEvent
    try
      EnqueueRequest(LWorkerThreadRequest);
    except
      LWorkerThreadRequest.FContext := nil;
      ALFreeAndNil(LWorkerThreadRequest);
      Raise;
    end;
    if assigned(LSignal) then LSignal.WaitFor(INFINITE);
  finally
    ALFreeAndNil(LSignal);
  end;
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteRefProc;
            const AContext: Tobject; // Context will be free by the worker thread
            const APriority: Int64;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, AContext, APriority, nil{AGetPriorityFunc}, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteRefProc;
            const AContext: Tobject; // Context will be free by the worker thread
            const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, AContext, 0{APriority}, AGetPriorityFunc, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteRefProc;
            const APriority: Int64;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, nil{AContext}, APriority, nil{AGetPriorityFunc}, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteRefProc;
            const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, nil{AContext}, 0{APriority}, AGetPriorityFunc, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteRefProc;
            const AContext: Tobject; // Context will be free by the worker thread
            Const AAsync: Boolean = True);
begin
  Execute(AProc, AContext, 0{APriority}, GetPriorityStartingPointExt, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteRefProc;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, nil{AContext}, 0{APriority}, GetPriorityStartingPointExt, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteObjProc;
            const AContext: Tobject; // Context will be free by the worker thread
            const APriority: Int64;
            const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
            Const AAsync: Boolean = True);
begin
  Var LSignal: TEvent := nil;
  if not AAsync then LSignal := TEvent.Create(nil{EventAttributes}, false{ManualReset}, false{InitialState}, ''{Name});
  try
    var LWorkerThreadRequest := TALWorkerThreadRequest.Create(
                                  AProc, // const AProc: TALWorkerThreadExecuteObjProc;
                                  AContext, // const AContext: Tobject;
                                  APriority, // const APriority: Int64;
                                  AGetPriorityFunc, // const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
                                  LSignal); // const ASignal: TEvent
    try
      EnqueueRequest(LWorkerThreadRequest);
    except
      LWorkerThreadRequest.FContext := nil;
      ALFreeAndNil(LWorkerThreadRequest);
      Raise;
    end;
    if assigned(LSignal) then LSignal.WaitFor(INFINITE);
  finally
    ALFreeAndNil(LSignal);
  end;
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteObjProc;
            const AContext: Tobject; // Context will be free by the worker thread
            const APriority: Int64;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, AContext, APriority, nil{AGetPriorityFunc}, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteObjProc;
            const AContext: Tobject; // Context will be free by the worker thread
            const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, AContext, 0{APriority}, AGetPriorityFunc, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteObjProc;
            const APriority: Int64;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, nil{AContext}, APriority, nil{AGetPriorityFunc}, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteObjProc;
            const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, nil{AContext}, 0{APriority}, AGetPriorityFunc, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteObjProc;
            const AContext: Tobject; // Context will be free by the worker thread
            Const AAsync: Boolean = True);
begin
  Execute(AProc, AContext, 0{APriority}, GetPriorityStartingPointExt, AAsync);
end;

{************************************}
procedure TALWorkerThreadPool.Execute(
            const AProc: TALWorkerThreadExecuteObjProc;
            Const AAsync: Boolean = True);
begin
  Execute(AProc, nil{AContext}, 0{APriority}, GetPriorityStartingPointExt, AAsync);
end;

{**********************************************************************}
procedure TALWorkerThreadPool.ParallelWorkerProc(var AContext: TObject);
begin
  var LContext := TParallelContext(AContext);
  AContext := nil;
  try
    try

      while AtomicCmpExchange(LContext.Continue, 0, 0) <> 0 do begin

        var LIndex: Int64;
        TMonitor.Enter(LContext);
        try
          if LContext.Exhausted then break;
          LIndex := LContext.CurrentIndex;
          if LIndex = LContext.ToIndex then LContext.Exhausted := True
          else Inc(LContext.CurrentIndex);
        finally
          TMonitor.Exit(LContext);
        end;

        var LContinue: boolean := True;
        if Assigned(LContext.ObjProc) then LContext.ObjProc(LIndex, LContext.Context, LContinue)
        else LContext.RefProc(LIndex, LContext.Context, LContinue);

        if not LContinue then begin
          AtomicExchange(LContext.Continue, 0);
          break;
        end;

      end;

    except
      AtomicExchange(LContext.Continue, 0);
      var LError := Exception(AcquireExceptionObject);
      if AtomicCmpExchange(Pointer(LContext.Error), Pointer(LError), nil) <> nil then
        ALFreeAndNil(LError);
    end;
  finally
    if AtomicDecrement(LContext.ActiveThreadCount) = 0 then
      LContext.Signal.SetEvent;
  end;
end;

{*************************************}
procedure TALWorkerThreadPool.Parallel(
            const AFromIndex: Int64;
            const AToIndex: Int64;
            const AProc: TALWorkerThreadParallelRefProc;
            const AContext: TObject);
begin
  if AFromIndex > AToIndex then exit;
  if not Assigned(AProc) then raise EArgumentNilException.Create('AProc');
  var LParallelContext := TParallelContext.Create;
  Try
    LParallelContext.RefProc := AProc;
    LParallelContext.Context := AContext;
    LParallelContext.CurrentIndex := AFromIndex;
    LParallelContext.ToIndex := AToIndex;
    // Avoid signed overflow, including ranges spanning all Int64 values.
    var LTotalThreadCount := fMaxThreadCount;
    if (AFromIndex >= 0) or (AToIndex < 0) then
      if AToIndex - AFromIndex < fMaxThreadCount - 1 then
        LTotalThreadCount := Integer(AToIndex - AFromIndex) + 1;
    if (AFromIndex < 0) and (AToIndex >= 0) and
       (AFromIndex > -Int64(fMaxThreadCount)) and (AToIndex < fMaxThreadCount) then
      LTotalThreadCount := Min(AToIndex - AFromIndex + 1, fMaxThreadCount);
    // A worker must not wait for work queued to its own saturated pool.
    var LRunInline := (TThread.CurrentThread is TALWorkerThread) and
                      (TALWorkerThread(TThread.CurrentThread).FWorkerThreadPool = Self);
    if LRunInline then LTotalThreadCount := 1;
    LParallelContext.ActiveThreadCount := LTotalThreadCount;
    For var I := 0 to LTotalThreadCount - 1 do begin
      Try
        if LRunInline then begin
          var LContext: TObject := LParallelContext;
          ParallelWorkerProc(LContext);
        end
        else
          Execute(
            ParallelWorkerProc, // const AProc: TALWorkerThreadExecuteObjProc;
            LParallelContext); // ParallelWorkerProc keeps ownership with this call.
      except
        AtomicExchange(LParallelContext.Continue, 0);
        var LError := Exception(AcquireExceptionObject);
        if AtomicCmpExchange(Pointer(LParallelContext.Error), Pointer(LError), nil) <> nil then
          ALFreeAndNil(LError);
        if AtomicDecrement(LParallelContext.ActiveThreadCount) = 0 then
          LParallelContext.Signal.SetEvent;
      end;
    end;
    LParallelContext.Signal.WaitFor(INFINITE);
    if LParallelContext.Error <> nil then begin
      var LError := LParallelContext.Error;
      LParallelContext.Error := nil;
      Raise LError;
    end;
  finally
    ALFreeAndNil(LParallelContext);
  end;
end;

{*************************************}
procedure TALWorkerThreadPool.Parallel(
            const AFromIndex: Int64;
            const AToIndex: Int64;
            const AProc: TALWorkerThreadParallelRefProc);
begin
  Parallel(
    AFromIndex, // const AFromIndex: Int64;
    AToIndex, // const AToIndex: Int64;
    AProc, // const AProc: TALWorkerThreadParallelRefProc;
    nil); // const AContext: TObject
end;

{*************************************}
procedure TALWorkerThreadPool.Parallel(
            const AFromIndex: Int64;
            const AToIndex: Int64;
            const AProc: TALWorkerThreadParallelObjProc;
            const AContext: TObject);
begin
  if AFromIndex > AToIndex then exit;
  if not Assigned(AProc) then raise EArgumentNilException.Create('AProc');
  var LParallelContext := TParallelContext.Create;
  Try
    LParallelContext.ObjProc := AProc;
    LParallelContext.Context := AContext;
    LParallelContext.CurrentIndex := AFromIndex;
    LParallelContext.ToIndex := AToIndex;
    // Avoid signed overflow, including ranges spanning all Int64 values.
    var LTotalThreadCount := fMaxThreadCount;
    if (AFromIndex >= 0) or (AToIndex < 0) then
      if AToIndex - AFromIndex < fMaxThreadCount - 1 then
        LTotalThreadCount := Integer(AToIndex - AFromIndex) + 1;
    if (AFromIndex < 0) and (AToIndex >= 0) and
       (AFromIndex > -Int64(fMaxThreadCount)) and (AToIndex < fMaxThreadCount) then
      LTotalThreadCount := Min(AToIndex - AFromIndex + 1, fMaxThreadCount);
    // A worker must not wait for work queued to its own saturated pool.
    var LRunInline := (TThread.CurrentThread is TALWorkerThread) and
                      (TALWorkerThread(TThread.CurrentThread).FWorkerThreadPool = Self);
    if LRunInline then LTotalThreadCount := 1;
    LParallelContext.ActiveThreadCount := LTotalThreadCount;
    For var I := 0 to LTotalThreadCount - 1 do begin
      Try
        if LRunInline then begin
          var LContext: TObject := LParallelContext;
          ParallelWorkerProc(LContext);
        end
        else
          Execute(
            ParallelWorkerProc, // const AProc: TALWorkerThreadExecuteObjProc;
            LParallelContext); // ParallelWorkerProc keeps ownership with this call.
      except
        AtomicExchange(LParallelContext.Continue, 0);
        var LError := Exception(AcquireExceptionObject);
        if AtomicCmpExchange(Pointer(LParallelContext.Error), Pointer(LError), nil) <> nil then
          ALFreeAndNil(LError);
        if AtomicDecrement(LParallelContext.ActiveThreadCount) = 0 then
          LParallelContext.Signal.SetEvent;
      end;
    end;
    LParallelContext.Signal.WaitFor(INFINITE);
    if LParallelContext.Error <> nil then begin
      var LError := LParallelContext.Error;
      LParallelContext.Error := nil;
      Raise LError;
    end;
  finally
    ALFreeAndNil(LParallelContext);
  end;
end;

{*************************************}
procedure TALWorkerThreadPool.Parallel(
            const AFromIndex: Int64;
            const AToIndex: Int64;
            const AProc: TALWorkerThreadParallelObjProc);
begin
  Parallel(
    AFromIndex, // const AFromIndex: Int64;
    AToIndex, // const AToIndex: Int64;
    AProc, // const AProc: TALWorkerThreadParallelObjProc;
    nil); // const AContext: TObject
end;

{*********************************************************}
constructor TALWorkerContext.Create(const AOwner: TObject);
begin
  inherited Create;
  FLock := TObject.Create;
  FManagedByWorkerThread := True;
  FOwner := AOwner;
end;

{**********************************}
destructor TALWorkerContext.Destroy;
begin
  ALFreeAndNil(FLock);
  inherited
end;

{**************************}
procedure TALBitSet32.Clear;
begin
  FBits := 0;
end;

{**************************************************}
procedure TALBitSet32.MarkBit(const Index: Integer);
begin
  FBits := FBits or (1 shl Index);
end;

{***************************************************}
procedure TALBitSet32.ClearBit(const Index: Integer);
begin
  FBits := FBits and not (1 shl Index);
end;

{*********************************************************}
function TALBitSet32.HasBit(const Index: Integer): Boolean;
begin
  Result := (FBits and (1 shl Index)) <> 0;
end;

{************************************}
function TALBitSet32.IsEmpty: Boolean;
begin
  Result := FBits = 0;
end;

{*******************************************}
function TALBitSet32.FirstMarkedBit: Integer;
begin
  for var I := 0 to 31 do
    if (FBits and (1 shl I)) <> 0 then
      Exit(I);
  Result := -1;
end;

{************************************************************}
constructor TALRingBuffer<T>.Create(const ACapacity: Integer);
begin
  if ACapacity <= 0 then
    raise Exception.Create('Capacity must be greater than zero');
  FCapacity := ACapacity;
  SetLength(FBuffer, FCapacity);
  FBegin := 0;
  FCount := 0;
end;

{*************************************************************}
function TALRingBuffer<T>.BufferIndex(Index: Integer): Integer;
begin
  if (Index < 0) or (Index >= FCount) then
    raise Exception.CreateFmt('Index out of bounds: %d', [Index]);
  Result := (FBegin + Index) mod FCapacity;
end;

{***************************************************}
function TALRingBuffer<T>.GetItem(Index: Integer): T;
begin
  Result := FBuffer[BufferIndex(Index)];
end;

{*****************************************************************}
procedure TALRingBuffer<T>.SetItem(Index: Integer; const Value: T);
begin
  FBuffer[BufferIndex(Index)] := Value;
end;

{***************************************}
function TALRingBuffer<T>.Empty: Boolean;
begin
  Result := FCount = 0;
end;

{******************************************}
function TALRingBuffer<T>.Capacity: Integer;
begin
  Result := FCapacity;
end;

{***************************************}
function TALRingBuffer<T>.Count: Integer;
begin
  Result := FCount;
end;

{*********************************}
function TALRingBuffer<T>.Front: T;
begin
  if Empty then
    raise Exception.Create('Buffer is empty');
  Result := FBuffer[FBegin];
end;

{********************************}
function TALRingBuffer<T>.Back: T;
begin
  if Empty then
    raise Exception.Create('Buffer is empty');
  var Index := (FBegin + FCount - 1) mod FCapacity;
  Result := FBuffer[Index];
end;

{*******************************}
procedure TALRingBuffer<T>.Clear;
begin
  FCount := 0;
  FBegin := 0;
end;

{************************************}
function TALRingBuffer<T>.PopFront: T;
begin
  if Empty then
    raise Exception.Create('Buffer is empty');
  Result := FBuffer[FBegin];
  FBegin := (FBegin + 1) mod FCapacity;
  Dec(FCount);
end;

{***********************************}
function TALRingBuffer<T>.PopBack: T;
begin
  if Empty then
    raise Exception.Create('Buffer is empty');
  var Index := (FBegin + FCount - 1) mod FCapacity;
  Result := FBuffer[Index];
  Dec(FCount);
end;

{***************************************************}
procedure TALRingBuffer<T>.PushFront(const AItem: T);
begin
  // Move mBegin one step backward (wrap-around if needed)
  FBegin := (FBegin - 1 + FCapacity) mod FCapacity;
  FBuffer[FBegin] := AItem;
  if FCount < FCapacity then
    Inc(FCount);
  // Else when full, pushing to front overwrites the last element.
end;

{**************************************************}
procedure TALRingBuffer<T>.PushBack(const AItem: T);
begin
  if FCount < FCapacity then begin
    var Index := (FBegin + FCount) mod FCapacity;
    FBuffer[Index] := AItem;
    Inc(FCount);
  end
  else begin
    // When full, pushing back overwrites the front element.
    FBuffer[FBegin] := AItem;
    FBegin := (FBegin + 1) mod FCapacity;
  end;
end;

{***********************************************}
function ALRectWidth(const Rect: TRect): Integer;
begin
  Result := RectWidth(Rect);
end;

{***********************************************}
function ALRectWidth(const Rect: TRectF): Single;
begin
  Result := RectWidth(Rect);
end;

{*************************************************}
function ALRectWidth(const Rect: TALRectD): Double;
begin
  Result := Rect.Right - Rect.Left;
end;

{************************************************}
function ALRectHeight(const Rect: TRect): Integer;
begin
  Result := RectHeight(Rect);
end;

{************************************************}
function ALRectHeight(const Rect: TRectF): Single;
begin
  Result := RectHeight(Rect);
end;

{**************************************************}
function ALRectHeight(const Rect: TALRectD): Double;
begin
  Result := Rect.Bottom - Rect.Top;
end;

{**************************************************************}
function ALRectCenter(var R: TRect; const Bounds: TRect): TRect;
begin
  result := RectCenter(R, Bounds);
end;

{*****************************************************************}
function ALRectCenter(var R: TRectf; const Bounds: TRectf): TRectf;
begin
  result := RectCenter(R, Bounds);
end;

{***********************************************************************}
function ALRectCenter(var R: TALRectD; const Bounds: TALRectD): TALRectD;
var
  Offset: TALPointD;
begin
  Offset := Bounds.CenterPoint - R.CenterPoint;
  ALOffsetRect(R, Offset.X, Offset.Y);
  Result := R;
end;

{************************************************************}
function ALOffsetRect(var R: TRect; DX, DY: Integer): Boolean;
begin
  result := OffsetRect(R, DX, DY);
end;

{************************************************************}
function ALOffsetRect(var R: TRectf; DX, DY: single): Boolean;
begin
  result := system.types.OffsetRect(R, DX, DY);
end;

{**************************************************************}
function ALOffsetRect(var R: TALRectD; DX, DY: double): Boolean;
begin
  if @R <> nil then // Test to increase compatiblity with Windows
  begin
    R.Left := R.Left + DX;
    R.Right := R.Right + DX;
    R.Top := R.Top + DY;
    R.Bottom := R.Bottom + DY;
    Result := True;
  end
  else
    Result := False;
end;

{****************************************************************************}
function ALIntersectRect(out Rect: TALRectD; const R1, R2: TALRectD): Boolean;
var
  tmpRect: TALRectD;
begin
  tmpRect := R1;
  if R2.Left > R1.Left then tmpRect.Left := R2.Left;
  if R2.Top > R1.Top then tmpRect.Top := R2.Top;
  if R2.Right < R1.Right then tmpRect.Right := R2.Right;
  if R2.Bottom < R1.Bottom then tmpRect.Bottom := R2.Bottom;
  Result := not tmpRect.IsEmpty;
  if not Result then
  begin
    tmpRect.Top := 0.0;
    tmpRect.Bottom := 0.0;
    tmpRect.Left := 0.0;
    tmpRect.Right := 0.0;
  end;
  Rect := tmpRect;
end;

{************************************************************************}
function ALUnionRect(out Rect: TALRectD; const R1, R2: TALRectD): Boolean;
var
  tmpRect: TALRectD;
begin
  tmpRect := R1;
  if not ((R2.Right < R2.Left) or (R2.Bottom < R2.Top)) then
  begin
    if R2.Left < R1.Left then tmpRect.Left := R2.Left;
    if R2.Top < R1.Top then tmpRect.Top := R2.Top;
    if R2.Right > R1.Right then tmpRect.Right := R2.Right;
    if R2.Bottom > R1.Bottom then tmpRect.Bottom := R2.Bottom;
  end;
  Result := not tmpRect.IsEmpty;
  if not Result then
  begin
    tmpRect.Top :=0.0;
    tmpRect.Bottom := 0.0;
    tmpRect.Left := 0.0;
    tmpRect.Right := 0.0;
  end;
  Rect := tmpRect;
end;

{********************************************************************}
function ALScaleRect(const Rect: TRectF; const Ratio: Single): TRectF;
begin
  Result := Rect;
  Result.Top := Result.Top * Ratio;
  Result.Bottom := Result.Bottom * Ratio;
  Result.Left := Result.Left * Ratio;
  Result.Right := Result.Right * Ratio;
end;

{************************************************************************}
function ALScaleRect(const Rect: TALRectD; const Ratio: Double): TALRectD;
begin
  Result := Rect;
  Result.Top := Result.Top * Ratio;
  Result.Bottom := Result.Bottom * Ratio;
  Result.Left := Result.Left * Ratio;
  Result.Right := Result.Right * Ratio;
end;

{***********}
/// <summary>
///   Resizes the current rectangle, preserving its proportions, to best fit into the given bounds,
///   and returns the scaled rectangle positioned inside the bounds.
///
///   Behavior:
///   - If any dimension of the rectangle is larger than the corresponding dimension of the bounds,
///     the rectangle is scaled down to fit.
///   - If both dimensions are smaller, the rectangle is stretched up to best fit.
///   - If any bound dimension is zero, the original rectangle is returned and Ratio is set to 1.
///
///   The scaled or stretched rectangle is centered in the bounds according to <c>CenterAt</c>.
///   <c>CenterAt</c> is expressed in normalized coordinates [0..1]:
///     � (0,0) = top-left
///     � (0.5,0.5) = center
///     � (1,1) = bottom-right
///
///   Example: to center the result on a face located in the upper third of the image, use
///   <c>CenterAt.Y = 0.33</c>.
/// </summary>
function ALRectFitInto(const R: TRectf; const Bounds: TRectf; const CenterAt: TpointF; out Ratio: Single): TRectF;
begin

  if (Bounds.Width <= 0) or (Bounds.Height <= 0) then
  begin
    Ratio := 1;
    Exit(R);
  end;

  if (R.Width / Bounds.Width) > (R.Height / Bounds.Height) then
    Ratio := R.Width / Bounds.Width
  else
    Ratio := R.Height / Bounds.Height;

  if Ratio = 0 then
    Exit(R)
  else
  begin

    Result := TRectF.Create(0, 0, R.Width / Ratio, R.Height / Ratio);

    system.types.OffsetRect(Result, -Result.Left, -Result.Top);
    system.types.OffsetRect(Result, max(0, (Bounds.Width * CenterAt.x) - (Result.Width / 2)), max(0, (Bounds.Height * CenterAt.Y) - (Result.height / 2)));
    system.types.OffsetRect(Result, -max(0, Result.Right - Bounds.Width), -max(0, Result.bottom - Bounds.height));
    system.types.OffsetRect(Result, Bounds.Left, Bounds.Top);

  end;

end;

{*********************************************************************************************}
function ALRectFitInto(const R: TRectf; const Bounds: TRectf; const CenterAt: TpointF): TRectF;
var
  Ratio: Single;
begin
  Result := ALRectFitInto(R, Bounds, CenterAt, Ratio);
end;

{******************************************************************************************************************}
//this is the same as TRectf.fitInto but it is here for old delphi version (like xe4) with don't have it implemented
function ALRectFitInto(const R: TRectf; const Bounds: TRectF; out Ratio: Single): TRectF;
begin
  if (Bounds.Width <= 0) or (Bounds.Height <= 0) then
  begin
    Ratio := 1;
    Exit(R);
  end;

  if (R.Width / Bounds.Width) > (R.Height / Bounds.Height) then
    Ratio := R.Width / Bounds.Width
  else
    Ratio := R.Height / Bounds.Height;

  if Ratio = 0 then
    Exit(R)
  else
  begin
    Result := TRectF.Create(0, 0, R.Width / Ratio, R.Height / Ratio);
    RectCenter(Result, Bounds);
  end;
end;

{******************************************************************************************************************}
//this is the same as TRectf.fitInto but it is here for old delphi version (like xe4) with don't have it implemented
function ALRectFitInto(const R: TRectf; const Bounds: TRectF): TRectF;
var
  Ratio: Single;
begin
  Result := ALRectFitInto(R, Bounds, Ratio);
end;

{***********}
/// <summary>
///   Places the current rectangle inside the given bounds, scaling it down if necessary to ensure it fits,
///   and returns the resulting rectangle.
///
///   Behavior:
///   - If the rectangle�s width or height is larger than the corresponding dimension of <c>Bounds</c>,
///     the rectangle is scaled down (preserving aspect ratio) to fit inside <c>Bounds</c>.
///   - Otherwise, the rectangle is not scaled and is simply placed inside <c>Bounds</c>.
///   - If any bound dimension is zero, the original rectangle is returned and <c>Ratio</c> is set to 1.
///
///   The resulting rectangle is aligned within <c>Bounds</c> according to <c>CenterAt</c>.
///   <c>CenterAt</c> is expressed in normalized coordinates [0..1]:
///     � (0,0) = top-left
///     � (0.5,0.5) = center
///     � (1,1) = bottom-right
/// </summary>
function ALRectPlaceInto(
           const R: TRectf;
           const Bounds: TRectf;
           const CenterAt: TpointF;
           out Ratio: Single): TRectF;
begin

  if (R.Width > Bounds.Width) or (R.Height > Bounds.Height) then Result := ALRectFitInto(R, Bounds, CenterAt, Ratio)
  else begin

    Result := R;
    system.types.OffsetRect(Result, -Result.Left, -Result.Top);
    system.types.OffsetRect(Result, max(0, (Bounds.Width * CenterAt.x) - (Result.Width / 2)), max(0, (Bounds.Height * CenterAt.Y) - (Result.height / 2)));
    system.types.OffsetRect(Result, -max(0, Result.Right - Bounds.Width), -max(0, Result.bottom - Bounds.height));
    system.types.OffsetRect(Result, Bounds.Left, Bounds.Top);

  end;

end;

{***********************************************************************************************}
function ALRectPlaceInto(const R: TRectf; const Bounds: TRectf; const CenterAt: TpointF): TRectF;
var
  Ratio: Single;
begin
  Result := ALRectPlaceInto(R, Bounds, CenterAt, Ratio);
end;

{********************************************************************************************************************}
//this is the same as TRectf.PlaceInto but it is here for old delphi version (like xe4) with don't have it implemented
function ALRectPlaceInto(
           const R: TRectf;
           const Bounds: TRectF;
           out Ratio: Single;
           const AHorzAlign: THorzRectAlign = THorzRectAlign.Center;
           const AVertAlign: TVertRectAlign = TVertRectAlign.Center): TRectF;
var
  LLocation: TPointF;
begin
  Result := R;
  if (R.Width > Bounds.Width) or (R.Height > Bounds.Height) then
    Result := ALRectFitInto(Result, Bounds, Ratio)
 else
    Ratio := 1;
  case AHorzAlign of
    THorzRectAlign.Center: LLocation.X := (Bounds.Left + Bounds.Right - Result.Width) / 2;
    THorzRectAlign.Left: LLocation.X := Bounds.Left;
    THorzRectAlign.Right: LLocation.X := Bounds.Right - Result.Width;
  end;
  case AVertAlign of
    TVertRectAlign.Center: LLocation.Y := (Bounds.Top + Bounds.Bottom - Result.Height) / 2;
    TVertRectAlign.Top: LLocation.Y := Bounds.Top;
    TVertRectAlign.Bottom: LLocation.Y := Bounds.Bottom - Result.Height;
  end;
  Result.SetLocation(LLocation);
end;

{********************************************************************************************************************}
//this is the same as TRectf.PlaceInto but it is here for old delphi version (like xe4) with don't have it implemented
function ALRectPlaceInto(
           const R: TRectf;
           const Bounds: TRectF;
           const AHorzAlign: THorzRectAlign = THorzRectAlign.Center;
           const AVertAlign: TVertRectAlign = TVertRectAlign.Center): TRectF;
var
  LRatio: Single;
begin
  Result := ALRectPlaceInto(R, Bounds, LRatio, AHorzAlign, AVertAlign);
end;

{***************************************************************}
class function TALPointD.Create(const AX, AY: Double): TALPointD;
begin
  Result.X := AX;
  Result.Y := AY;
end;

{***************************************************************}
class function TALPointD.Create(const APoint: TPoint): TALPointD;
begin
  Result.X := APoint.X;
  Result.Y := APoint.Y;
end;

{****************************************************************}
class function TALPointD.Create(const APoint: TPointF): TALPointD;
begin
  Result.X := APoint.X;
  Result.Y := APoint.Y;
end;

{*************************************************************************}
class operator TALPointD.Add(const APoint1, APoint2: TALPointD): TALPointD;
begin
  Result.X := APoint1.X + APoint2.X;
  Result.Y := APoint1.Y + APoint2.Y;
end;

{******************************************************************************}
class operator TALPointD.Subtract(const APoint1, APoint2: TALPointD): TALPointD;
begin
  Result.X := APoint1.X - APoint2.X;
  Result.Y := APoint1.Y - APoint2.Y;
end;

{*************************************************************************}
class operator TALPointD.Equal(const APoint1, APoint2: TALPointD): Boolean;
begin
  Result := SameValue(APoint1.X, APoint2.X) and SameValue(APoint1.Y, APoint2.Y);
end;

{**********************************************************************************}
function TALPointD.EqualsTo(const Point: TALPointD; const Epsilon: Double): Boolean;
begin
  Result := SameValue(X, Point.X, Epsilon) and SameValue(Y, Point.Y, Epsilon);
end;

{****************************************************************************}
class operator TALPointD.NotEqual(const APoint1, APoint2: TALPointD): Boolean;
begin
  Result := not (APoint1 = APoint2);
end;

{*****************************************************************}
class operator TALPointD.Implicit(const APoint: TPoint): TALPointD;
begin
  Result.X := APoint.X;
  Result.Y := APoint.Y;
end;

{********************************************************************}
class operator TALPointD.Negative(const APoint: TALPointD): TALPointD;
begin
  Result.X := - APoint.X;
  Result.Y := - APoint.Y;
end;

{******************************************************************************}
class operator TALPointD.Multiply(const APoint1, APoint2: TALPointD): TALPointD;
begin
  Result.X := APoint1.X * APoint2.X;
  Result.Y := APoint1.Y * APoint2.Y;
end;

{*******************************************************************************************}
class operator TALPointD.Multiply(const APoint: TALPointD; const AFactor: Double): TALPointD;
begin
  Result.X := APoint.X * AFactor;
  Result.Y := APoint.Y * AFactor;
end;

{*******************************************************************************************}
class operator TALPointD.Multiply(const AFactor: Double; const APoint: TALPointD): TALPointD;
begin
  Result.X := AFactor * APoint.X;
  Result.Y := AFactor * APoint.Y;
end;

{*****************************************************************************************}
class operator TALPointD.Divide(const APoint: TALPointD; const AFactor: Double): TALPointD;
var
  InvFactor: Double;
begin
  if AFactor <> 0 then
  begin
    InvFactor := 1 / AFactor;

    Result.X := APoint.X * InvFactor;
    Result.Y := APoint.Y * InvFactor;
  end else
    Result := APoint;
end;

{********************************************************}
function TALPointD.Add(const Point: TALPointD): TALPointD;
begin
  Result.X := Self.X + Point.X;
  Result.Y := Self.Y + Point.Y;
end;

{*****************************************************}
function TALPointD.Add(const Point: TPoint): TALPointD;
begin
  Result.X := Self.X + Point.X;
  Result.Y := Self.Y + Point.Y;
end;

{***********************************************************}
function TALPointD.Distance(const APoint: TALPointD): Double;
begin
  Result := (APoint - Self).Length;
end;

{***************************************************************}
function TALPointD.CrossProduct(const APoint: TALPointD): Double;
begin
  Result := Self.X * APoint.Y - Self.Y * APoint.X;
end;

{*************************************************************}
function TALPointD.DotProduct(const APoint: TALPointD): Double;
begin
  Result := (Self.X * APoint.X) + (Self.Y * APoint.Y);
end;

{**************************************************}
procedure TALPointD.Offset(const APoint: TALPointD);
begin
  Self := Self + APoint;
end;

{************************************************}
procedure TALPointD.Offset(const APoint: TPointf);
begin
  Self.Offset(TALPointD.Create(APoint));
end;

{*********************************************************}
procedure TALPointD.Offset(const ADeltaX, ADeltaY: Double);
begin
  Self.Offset(TALPointD.Create(ADeltaX, ADeltaY));
end;

{***********************************************}
procedure TALPointD.Offset(const APoint: TPoint);
begin
  Self.Offset(TALPointD.Create(APoint));
end;

{************************************************************************************}
function TALPointD.IsInCircle(const Center: TALPointD; const Radius: Double): Boolean;
var
  D: Double;
begin
  D := Distance(Center);
  Result := (D < Radius) or SameValue(D, Radius);
end;

{****************************************************************************************************}
class function TALPointD.PointInCircle(const Point, Center: TALPointD; const Radius: Double): Boolean;
begin
  Result := Point.IsInCircle(Center, Radius);
end;

{***************************************}
class function TALPointD.Zero: TALPointD;
begin
  Result.X := 0;
  Result.Y := 0;
end;

{*********************************}
function TALPointD.IsZero: Boolean;
begin
  Result := SameValue(X, 0.0) and SameValue(Y, 0.0);
end;

{*********************************}
function TALPointD.Ceiling: TPoint;
begin
  Result.X := Ceil(X);
  Result.Y := Ceil(Y);
end;

{**********************************}
function TALPointD.Truncate: TPoint;
begin
  Result.X := Trunc(X);
  Result.Y := Trunc(Y);
end;

{*******************************}
function TALPointD.Round: TPoint;
begin
  Result.X := System.Round(X);
  Result.Y := System.Round(Y);
end;

{***************************************************************************}
function TALPointD.RoundTo(const ADigit: TRoundToEXRangeExtended): TALPointD;
begin
  Result.X := System.Math.RoundTo(X, ADigit);
  Result.Y := System.Math.RoundTo(Y, ADigit);
end;

{******************************************}
function TALPointD.ReducePrecision: TPointf;
begin
  Result.X := Single(X);
  Result.Y := Single(Y);
end;

{**************************************************************************************************}
function TALPointD.SnapToPixel(const AScale: Double; const APlaceBetweenPixels: Boolean): TALPointD;
var
  LScale: Double;
begin
  if AScale <= 0 then
    LScale := 1
  else
    LScale := AScale;
  Result.X := System.Round(Self.X * LScale) / LScale;
  Result.Y := System.Round(Self.Y * LScale) / LScale;
  if APlaceBetweenPixels then
  begin
    LScale := LScale / 2;
    Result.Offset(LScale, LScale);
  end;
end;

{*********************************************************}
function TALPointD.Scale(const AFactor: Double): TALPointD;
begin
  Result := Self * AFactor;
end;

{**************************************}
function TALPointD.Normalize: TALPointD;
var
  Len: Double;
begin
  Len := Sqrt(Sqr(X) + Sqr(Y));

  if (Len <> 0.0) then
  begin
    Result.X := X / Len;
    Result.Y := Y / Len;
  end
  else
    Result := Self;
end;

{********************************}
function TALPointD.Length: Double;
begin
  Result := Sqrt(Sqr(X) + Sqr(Y));
end;

{***********************************************}
procedure TALPointD.SetLocation(const P: TPoint);
begin
  Self.X := P.X;
  Self.Y := P.Y;
end;

{**************************************************}
procedure TALPointD.SetLocation(const P: TALPointD);
begin
  Self := P;
end;

{**************************************************}
procedure TALPointD.SetLocation(const X, Y: Double);
begin
  Self.X := X;
  Self.Y := Y;
end;

{*************************************************************}
function TALPointD.Subtract(const Point: TALPointD): TALPointD;
begin
  Result.X := Self.X - Point.X;
  Result.Y := Self.Y - Point.Y;
end;

{**********************************************************}
function TALPointD.Subtract(const Point: TPoint): TALPointD;
begin
  Result.X := Self.X - Point.X;
  Result.Y := Self.Y - Point.Y;
end;

{****************************************************************}
procedure SinCosDouble(const Theta: Double; var Sin, Cos: Double);
var
{$IF SizeOf(Extended) > SizeOf(Double)}
  S, C: Extended;
{$ELSE}
  S, C: Double;
{$ENDIF}
begin
  System.SineCosine(Theta, S, C);
  Sin := S;
  Cos := C;
end;

{*********************************************************}
function TALPointD.Rotate(const AAngle: Double): TALPointD;
var
  Sine, Cosine: Double;
begin
  SinCosDouble(AAngle, Sine, Cosine);
  Result.X := X * Cosine - Y * Sine;
  Result.Y := X * Sine + Y * Cosine;
end;

{*************************************************************}
function TALPointD.Reflect(const APoint: TALPointD): TALPointD;
begin
  Result := -Self + APoint * (2 * Self.DotProduct(APoint) / APoint.DotProduct(APoint));
end;

{**************************************************************}
function TALPointD.MidPoint(const APoint: TALPointD): TALPointD;
begin
  Result.X := (Self.X + APoint.X) / 2;
  Result.Y := (Self.Y + APoint.Y) / 2;
end;

{********************************************************}
function TALPointD.Angle(const APoint: TALPointD): Double;
begin
  Result := Arctan2(Self.Y - APoint.Y, Self.X - APoint.X);
end;

{*****************************}
function TALPointD.Abs: Double;
begin
  Result := Sqrt(Sqr(self.X) + Sqr(self.Y));
end;

{**************************************************************}
function TALPointD.AngleCosine(const APoint: TALPointD): Double;
begin
  Result := Self.Length * APoint.Length;

  if system.Abs(Result) > Epsilon then
    Result := Self.DotProduct(APoint) / Result
  else
    Result := Self.DotProduct(APoint) / Epsilon;

  Result := Max(Min(Result, 1), -1);
end;

{**********************************}
function TALPointD.ToString: String;
begin
  Result := ALFormatW(
              'X=%g Y=%g',
              [x, y],
              ALDefaultFormatSettingsW);
end;

{*******************************************************************************}
function TALPointFHelper.RoundTo(const ADigit: TRoundToEXRangeExtended): TPointF;
begin
  Result.X := System.math.RoundTo(X, ADigit);
  Result.Y := System.math.RoundTo(Y, ADigit);
end;

{****************************************}
function TALPointFHelper.ToString: String;
begin
  Result := ALFormatW(
              'X=%g Y=%g',
              [x, y],
              ALDefaultFormatSettingsW);
end;

{*****************************************************************}
constructor TALRectD.Create(const R: TALRectD; Normalize: Boolean);
begin
  Self := R;
  if Normalize then NormalizeRect;
end;

{***************************************************************}
constructor TALRectD.Create(const R: TRectF; Normalize: Boolean);
begin
  Self.Left := R.Left; Self.Top := R.Top;
  Self.Right := R.Right; Self.Bottom := R.Bottom;
  if Normalize then NormalizeRect;
end;

{**************************************************************}
constructor TALRectD.Create(const R: TRect; Normalize: Boolean);
begin
  Self.Left := R.Left;
  Self.Top  := R.Top;
  Self.Right := R.Right;
  Self.Bottom := R.Bottom;
  if Normalize then NormalizeRect;
end;

{***************************************************}
constructor TALRectD.Create(const Origin: TALPointD);
begin
  TopLeft := Origin;
  BottomRight := Origin;
end;

{******************************************************************}
constructor TALRectD.Create(const Left, Top, Right, Bottom: Double);
begin
  Self.Left := Left; Self.Top := Top;
  Self.Right := Right; Self.Bottom := Bottom;
end;

{***********************************************************************}
constructor TALRectD.Create(const P1, P2: TALPointD; Normalize: Boolean);
begin
  Self.TopLeft := P1;
  Self.BottomRight := P2;
  if Normalize then NormalizeRect;
end;

{********************************************************************************}
constructor TALRectD.Create(const Origin: TALPointD; const Width, Height: Double);
begin
  Self.TopLeft := Origin;
  Self.Width := Width;
  Self.Height := Height;
end;

{***************************************************************}
class operator TALRectD.Equal(const Lhs, Rhs: TALRectD): Boolean;
begin
  Result := (Lhs.TopLeft = Rhs.TopLeft) and
            (Lhs.BottomRight = Rhs.BottomRight);
end;

{****************************************************************************}
function TALRectD.EqualsTo(const R: TALRectD; const Epsilon: Double): Boolean;
begin
  Result := TopLeft.EqualsTo(R.TopLeft, Epsilon) and BottomRight.EqualsTo(R.BottomRight, Epsilon);
end;

{**************************************************************************************}
function TALRectD.FitInto(const ADesignatedArea: TALRectD; out Ratio: Double): TALRectD;
begin
  if (ADesignatedArea.Width <= 0) or (ADesignatedArea.Height <= 0) then
  begin
    Ratio := 1;
    Exit(Self);
  end;

  if (Self.Width / ADesignatedArea.Width) > (Self.Height / ADesignatedArea.Height) then
    Ratio := Self.Width / ADesignatedArea.Width
  else
    Ratio := Self.Height / ADesignatedArea.Height;

  if Ratio = 0 then
    Exit(Self)
  else
  begin
    Result := TALRectD.Create(0, 0, Self.Width / Ratio, Self.Height / Ratio);
    ALRectCenter(Result, ADesignatedArea);
  end;
end;

{*******************************************************************}
function TALRectD.FitInto(const ADesignatedArea: TALRectD): TALRectD;
var
  Ratio: Double;
begin
  Result := FitInto(ADesignatedArea, Ratio);
end;

{********************************************************************}
function TALRectD.CenterAt(const ADesignatedArea: TALRectD): TALRectD;
begin
  Result := Self;
  ALRectCenter(Result, ADesignatedArea);
end;

{**************************}
function TALRectD.PlaceInto(
           const ADesignatedArea: TALRectD;
           const AHorzAlign: THorzRectAlign;
           const AVertAlign: TVertRectAlign): TALRectD;
var
  LLocation: TALPointD;
begin
  Result := Self;
  if (Self.Width > ADesignatedArea.Width) or (Self.Height > ADesignatedArea.Height) then
    Result := Result.FitInto(ADesignatedArea);
 case AHorzAlign of
   THorzRectAlign.Center: LLocation.X := (ADesignatedArea.Left + ADesignatedArea.Right - Result.Width) / 2;
   THorzRectAlign.Left: LLocation.X := ADesignatedArea.Left;
   THorzRectAlign.Right: LLocation.X := ADesignatedArea.Right - Result.Width;
 end;
 case AVertAlign of
   TVertRectAlign.Center: LLocation.Y := (ADesignatedArea.Top + ADesignatedArea.Bottom - Result.Height) / 2;
   TVertRectAlign.Top: LLocation.Y := ADesignatedArea.Top;
   TVertRectAlign.Bottom: LLocation.Y := ADesignatedArea.Bottom - Result.Height;
 end;
 Result.SetLocation(LLocation);
end;

{************************************************************************************************}
function TALRectD.SnapToPixel(const AScale: Double; const APlaceBetweenPixels: Boolean): TALRectD;
var
  LScale, HalfPixel: Double;
begin
  if AScale <= 0 then
    LScale := 1
  else
    LScale := AScale;
  Result.Left := System.Trunc(Self.Left * LScale) / LScale;
  Result.Top := System.Trunc(Self.Top * LScale) / LScale;
  Result.Width := System.Round(Self.Width * LScale) / LScale;
  Result.Height := System.Round(Self.Height * LScale) / LScale;
  if APlaceBetweenPixels then
  begin
    HalfPixel := 1 / (2 * LScale);
    Result.Offset(HalfPixel, HalfPixel);
  end;
end;

{********************************************************}
function TALRectD.Fit(const BoundsRect: TALRectD): Double;
var
  Ratio: Double;
begin
  Result := 1;
  if (BoundsRect.Width <= 0) or (BoundsRect.Height <= 0) then
    Exit;

  if (Self.Width / BoundsRect.Width) > (Self.Height / BoundsRect.Height) then
    Ratio := Self.Width / BoundsRect.Width
  else
    Ratio := Self.Height / BoundsRect.Height;

  if Ratio < 1 then
    Self := TALRectD.Create(0, 0, Self.Width, Self.Height)
  else
    Self := TALRectD.Create(0, 0, Self.Width / Ratio, Self.Height / Ratio);

  Result := Ratio;
  ALRectCenter(Self, BoundsRect);
end;

{******************************************************************}
class operator TALRectD.NotEqual(const Lhs, Rhs: TALRectD): Boolean;
begin
  Result := not (Lhs = Rhs);
end;

{**************************************************************}
class operator TALRectD.Implicit(const Source: TRect): TALRectD;
begin
  Result := TALRectD.Create(Source);
end;

{*************}
{$IFNDEF ALDPK}
class operator TALRectD.Explicit(const Source: TALRectD): TRect;
begin
  Result := Source.Round;
end;
{$ENDIF}

{**************************************************************}
class operator TALRectD.Add(const Lhs, Rhs: TALRectD): TALRectD;
begin
  Result := TALRectD.Union(Lhs, Rhs);
end;

{*******************************************************************}
class operator TALRectD.Multiply(const Lhs, Rhs: TALRectD): TALRectD;
begin
  Result := TALRectD.Intersect(Lhs, Rhs);
end;

{***************************************}
function TALRectD.CenterPoint: TALPointD;
begin
  Result.X := (Right - Left)/2.0 + Left;
  Result.Y := (Bottom - Top)/2.0 + Top;
end;

{*****************************************************}
function TALRectD.Contains(const R: TALRectD): Boolean;
begin
  Result := (Self.Left <= R.Left)
        and (Self.Right >= R.Right)
        and (Self.Top <= R.Top)
        and (Self.Bottom >= R.Bottom);
end;

{*******************************************************************}
function PtInRect(const Rect: TALRectD; const P: TALPointD): Boolean;
begin
  Result := (P.X >= Rect.Left) and (P.X < Rect.Right) and (P.Y >= Rect.Top)
    and (P.Y < Rect.Bottom);
end;

{*******************************************************}
function TALRectD.Contains(const Pt: TALPointD): Boolean;
begin
  Result := (Pt.X >= Self.Left)
        and (Pt.X < Self.Right)
        and (Pt.Y >= Self.Top)
        and (Pt.Y < Self.Bottom);
end;

{*****************************************************}
function TALRectD.Contains(const Pt: TPointf): Boolean;
begin
  Result := (Pt.X >= Self.Left)
        and (Pt.X < Self.Right)
        and (Pt.Y >= Self.Top)
        and (Pt.Y < Self.Bottom);
end;

{**************************************}
class function TALRectD.Empty: TALRectD;
begin
  Result := TALRectD.Create(0,0,0,0);
end;

{**********************************}
function TALRectD.GetHeight: Double;
begin
  Result := Self.Bottom - Self.Top;
end;

{************************************************}
procedure TALRectD.SetHeight(const Value: Double);
begin
  Self.Bottom := Self.Top + Value;
end;

{*********************************}
function TALRectD.GetWidth: Double;
begin
  Result := Self.Right - Self.Left;
end;

{***********************************************}
procedure TALRectD.SetWidth(const Value: Double);
begin
  Self.Right := Self.Left + Value;
end;

{**********************************}
function TALRectD.GetSize: TALSizeD;
begin
  Result.cx := Width;
  Result.cy := Height;
end;

{************************************************}
procedure TALRectD.SetSize(const Value: TALSizeD);
begin
  Width := Value.cx;
  Height := Value.cy;
end;

{***********************************************}
procedure TALRectD.Inflate(const DX, DY: Double);
begin
  TopLeft.Offset(-DX, -DY);
  BottomRight.Offset(DX, DY);
end;

{*******************************************************}
procedure TALRectD.Inflate(const DL, DT, DR, DB: Double);
begin
  TopLeft.Offset(-DL, -DT);
  BottomRight.Offset(DR, DB);
end;

{************************************************}
procedure TALRectD.Offset(const Point: TALPointD);
begin
  TopLeft.Offset(Point);
  BottomRight.Offset(Point);
end;

{**********************************************}
procedure TALRectD.Offset(const Point: TPointf);
begin
  TopLeft.Offset(Point);
  BottomRight.Offset(Point);
end;

{**********************************************}
procedure TALRectD.Offset(const DX, DY: Double);
begin
  TopLeft.Offset(DX, DY);
  BottomRight.Offset(DX, DY);
end;

{***************************************}
function TALRectD.GetLocation: TALPointD;
begin
  Result := TopLeft;
end;

{*****************************************************}
procedure TALRectD.SetLocation(const Point: TALPointD);
begin
  Offset(Point.X - Left, Point.Y - Top);
end;

{***************************************************}
procedure TALRectD.SetLocation(const Point: TPointf);
begin
  Offset(Point.X - Left, Point.Y - Top);
end;

{*************************************************}
procedure TALRectD.SetLocation(const X, Y: Double);
begin
  Offset(X - Left, Y - Top);
end;

{***********************************************************}
function TALRectD.IntersectsWith(const R: TALRectD): Boolean;
begin
  Result := (Self.Left < R.Right)
        and (Self.Right > R.Left)
        and (Self.Top < R.Bottom)
        and (Self.Bottom > R.Top);
end;

{*********************************}
function TALRectD.IsEmpty: Boolean;
begin
  Result := (Right <= Left) or (Bottom <= Top);
end;

{*******************************}
procedure TALRectD.NormalizeRect;
var
  temp: Double;
begin
  if Top > Bottom then
  begin
    temp := Top;
    Top := Bottom;
    Bottom := temp;
  end;
  if Left > Right then
  begin
    temp := Left;
    Left := Right;
    Right := temp;
  end
end;

{*******************************}
function TALRectD.Ceiling: TRect;
begin
  Result.TopLeft := TopLeft.Ceiling;
  Result.BottomRight := BottomRight.Ceiling;
end;

{********************************}
function TALRectD.Truncate: TRect;
begin
  Result.TopLeft := TopLeft.Truncate;
  Result.BottomRight := BottomRight.Truncate;
end;

{*****************************}
function TALRectD.Round: TRect;
begin
  Result.TopLeft := TopLeft.Round;
  Result.BottomRight := BottomRight.Round;
end;

{*************************************************************************}
function TALRectD.RoundTo(const ADigit: TRoundToEXRangeExtended): TALRectD;
begin
  Result.TopLeft := TopLeft.RoundTo(ADigit);
  Result.BottomRight := BottomRight.RoundTo(ADigit);
end;

{****************************************}
function TALRectD.ReducePrecision: TRectF;
begin
  Result.TopLeft := TopLeft.ReducePrecision;
  Result.BottomRight := BottomRight.ReducePrecision;
end;

{******************************************************************}
class function TALRectD.Intersect(const R1, R2: TALRectD): TALRectD;
begin
  ALIntersectRect(Result, R1, R2);
end;

{**********************************************}
procedure TALRectD.Intersect(const R: TALRectD);
begin
  Self := Intersect(Self, R);
end;

{**************************************************************}
class function TALRectD.Union(const R1, R2: TALRectD): TALRectD;
begin
  ALUnionRect(Result, R1, R2);
end;

{******************************************}
procedure TALRectD.Union(const R: TALRectD);
begin
  Self := TALRectD.Union(Self, R);
end;

{************************************************************************}
class function TALRectD.Union(const Points: Array of TALPointD): TALRectD;
var
  I: Integer;
  TLCorner, BRCorner: TALPointD;
begin
  if Length(Points) > 0 then
  begin
    TLCorner := Points[Low(Points)];
    BRCorner := Points[Low(Points)];

    if Length(Points) > 1 then
    begin
      for I := Low(Points) + 1 to High(Points) do
      begin
        if Points[I].X < TLCorner.X then TLCorner.X := Points[I].X;
        if Points[I].X > BRCorner.X then BRCorner.X := Points[I].X;
        if Points[I].Y < TLCorner.Y then TLCorner.Y := Points[I].Y;
        if Points[I].Y > BRCorner.Y then BRCorner.Y := Points[I].Y;
      end;
    end;

    Result := TALRectD.Create(TLCorner, BRCorner);
  end
  else begin
    Result := TALRectD.Empty;
  end;
end;

{*********************************}
function TALRectD.ToString: String;
begin
  Result := ALFormatW(
              'L=%g T=%g R=%g B=%g',
              [Left, Top, Right, Bottom],
              ALDefaultFormatSettingsW);
end;

{*****************************************************************************}
function TALRectFHelper.RoundTo(const ADigit: TRoundToEXRangeExtended): TRectF;
begin
  Result.TopLeft := TopLeft.RoundTo(ADigit);
  Result.BottomRight := BottomRight.RoundTo(ADigit);
end;

{***************************************}
function TALRectFHelper.ToString: String;
begin
  Result := ALFormatW(
              'L=%g T=%g R=%g B=%g',
              [Left, Top, Right, Bottom],
              ALDefaultFormatSettingsW);
end;

{**************************************}
function TALRectHelper.ToString: String;
begin
  Result := ALFormatW(
              'L=%d T=%d R=%d B=%d',
              [Left, Top, Right, Bottom],
              ALDefaultFormatSettingsW);
end;

{*****************************************************}
function TALSizeD.Add(const Point: TALSizeD): TALSizeD;
begin
  Result.cx := cx + Point.cx;
  Result.cy := cy + Point.cy;
end;

{**************************************************************}
class operator TALSizeD.Add(const Lhs, Rhs: TALSizeD): TALSizeD;
begin
  Result.cx := Lhs.cx + Rhs.cx;
  Result.cy := Lhs.cy + Rhs.cy;
end;

{**********************************************}
constructor TALSizeD.Create(const X, Y: Double);
begin
  cx := X;
  cy := Y;
end;

{***************************************}
constructor TALSizeD.Create(P: TALSizeD);
begin
  cx := P.cx;
  cy := P.cy;
end;

{*************************************}
constructor TALSizeD.Create(P: TSizeF);
begin
  cx := P.cx;
  cy := P.cy;
end;

{*****************************************************}
function TALSizeD.Distance(const P2: TALSizeD): Double;
begin
  Result := Sqrt(Sqr(Self.cx - P2.cx) + Sqr(Self.cy - P2.cy));
end;

{*****************************************************************}
class operator TALSizeD.Implicit(const Point: TALPointD): TALSizeD;
begin
  Result.cx := Point.X;
  Result.cy := Point.Y;
end;

{****************************************************************}
class operator TALSizeD.Implicit(const Size: TALSizeD): TALPointD;
begin
  Result.X := Size.cx;
  Result.Y := Size.cy;
end;

{********************************}
function TALSizeD.IsZero: Boolean;
begin
  Result := SameValue(cx, 0.0) and SameValue(cy, 0.0);
end;

{***************************************************************}
class operator TALSizeD.Equal(const Lhs, Rhs: TALSizeD): Boolean;
begin
  Result := SameValue(Lhs.cx, Rhs.cx) and SameValue(Lhs.cy, Rhs.cy);
end;

{******************************************************************}
class operator TALSizeD.NotEqual(const Lhs, Rhs: TALSizeD): Boolean;
begin
  Result := not (Lhs = Rhs);
end;

{**********************************************************}
function TALSizeD.Subtract(const Point: TALSizeD): TALSizeD;
begin
  Result.cx := cx - Point.cx;
  Result.cy := cy - Point.cy;
end;

{*****************************************}
function TALSizeD.SwapDimensions: TALSizeD;
begin
  Result := TALSizeD.Create(Height, Width);
end;

{*******************************************************************}
class operator TALSizeD.Subtract(const Lhs, Rhs: TALSizeD): TALSizeD;
begin
  Result.cx := Lhs.cx - Rhs.cx;
  Result.cy := Lhs.cy - Rhs.cy;
end;

{*******************************}
function TALSizeD.Ceiling: TSize;
begin
  Result.cx := Ceil(cx);
  Result.cy := Ceil(cy);
end;

{*****************************}
function TALSizeD.Round: TSize;
begin
  Result.cx := Trunc(cx + 0.5);
  Result.cy := Trunc(cy + 0.5);
end;

{*************************************************************************}
function TALSizeD.RoundTo(const ADigit: TRoundToEXRangeExtended): TALSizeD;
begin
  Result.cx := system.math.RoundTo(cx, ADigit);
  Result.cy := system.math.RoundTo(cy, ADigit);
end;

{****************************************}
function TALSizeD.ReducePrecision: TSizeF;
begin
  Result.cx := Single(cx);
  Result.cy := Single(cy);
end;

{********************************}
function TALSizeD.Truncate: TSize;
begin
  Result.cx := Trunc(cx);
  Result.cy := Trunc(cy);
end;

{*************************************}
class function TALSizeD.Zero: TALSizeD;
begin
  Result.cx := 0;
  Result.cy := 0;
end;

{************************************************************}
class operator TALSizeD.Implicit(const Size: TSize): TALSizeD;
begin
  Result.cx := Size.cx;
  Result.cy := Size.cy;
end;

{*********************************}
function TALSizeD.ToString: String;
begin
  Result := ALFormatW(
              'W=%g H=%g',
              [Width, Height],
              ALDefaultFormatSettingsW);
end;

{***************************************}
function TALSizeFHelper.ToString: String;
begin
  Result := ALFormatW(
              'W=%g H=%g',
              [Width, Height],
              ALDefaultFormatSettingsW);
end;

{*****************************************************}
constructor EALException.Create(const Msg: AnsiString);
begin
  inherited create(String(Msg));
end;

{*************************************************}
constructor EALException.Create(const Msg: string);
begin
  inherited create(Msg);
end;

{************************************************************************************}
constructor EALException.CreateFmt(const Msg: ansistring; const Args: array of const);
begin
  inherited CreateFmt(String(Msg), Args);
end;

{********************************************************************************}
constructor EALException.CreateFmt(const Msg: string; const Args: array of const);
begin
  inherited CreateFmt(Msg, Args);
end;

{$IF defined(IOS)}
const
  libSystem = '/usr/lib/libSystem.dylib';
  libdyld = '/usr/lib/system/libdyld.dylib';

  OS_LOG_TYPE_DEFAULT = $00;
  OS_LOG_TYPE_INFO    = $01;
  OS_LOG_TYPE_DEBUG   = $02;
  OS_LOG_TYPE_ERROR   = $10;
  OS_LOG_TYPE_FAULT   = $11;

type
  os_log_t = Pointer;
  os_log_type_t = Byte; // uint8_t

// os_release(void *object);
procedure os_release(&object: Pointer); cdecl; external libSystem;
// os_log_t os_log_create(const char *subsystem, const char *category);
function os_log_create(subsystem: MarshaledAString; category: MarshaledAString): os_log_t; cdecl; external libSystem;
// bool os_log_type_enabled(os_log_t oslog, os_log_type_t type);
function os_log_type_enabled(oslog: os_log_t; &type: os_log_type_t): Boolean; cdecl; external libSystem;
// void _os_log_impl(void *dso, os_log_t log, os_log_type_t type, const char *format, uint8_t *buf, uint32_t size);
procedure _os_log_impl(dso: Pointer; log: os_log_t; &type: os_log_type_t; format: MarshaledAString; buf: PByte; size: Cardinal); cdecl; external libSystem;
// const struct mach_header* _dyld_get_image_header(uint32_t image_index)
function _dyld_get_image_header(image_index: Cardinal): Pointer; cdecl; external libdyld;

var
  _ImageHeader: Pointer;
  _LogHandle: Pointer;
{$ENDIF}

type

  {******************}
  _TALLogItem = record
  private
    Tag: String;
    msg: String;
    &Type: TalLogType;
    ThreadID: TThreadID;
    TimeStamp: TDateTime;
  public
    class function Create(
                     const ATag: String;
                     const AMsg: String;
                     Const AType: TalLogType;
                     Const AThreadID: TThreadID;
                     const ATimeStamp: TDateTime): _TALLogItem; static; inline;
  end;

var
  _ALLogHistory: TList<_TALLogItem> = nil;
  _ALLogHistoryIndex: integer = -1;

{********************************}
class function _TALLogItem.Create(
                 const ATag: String;
                 const AMsg: String;
                 Const AType: TalLogType;
                 Const AThreadID: TThreadID;
                 const ATimeStamp: TDateTime): _TALLogItem;
begin
  Result.Tag := aTag;
  Result.Msg := aMsg;
  Result.&Type := aType;
  Result.ThreadID := aThreadID;
  Result.TimeStamp := ATimeStamp;
end;

{*****************************************************************************}
function ALGetLogHistory(const AIgnoreLastLogItemMsg: Boolean = False): String;

  {~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~}
  function _LogItemToStr(const ALogItem: _TALLogItem; const aIgnoreLogItemMsg: Boolean): String;
  begin
    Result := ALFormatDateTimeW(
                'yyyy''-''mm''-''dd''T''hh'':''nn'':''ss''.''zzz''Z''',
                TTimeZone.Local.ToUniversalTime(ALogItem.TimeStamp),
                ALDefaultFormatSettingsW);
    case ALogItem.&Type of
      TalLogType.VERBOSE: Result := Result + ' [V]';
      TalLogType.DEBUG:   Result := Result + ' [D][V]';
      TalLogType.INFO:    Result := Result + ' [I][D][V]';
      TalLogType.WARN:    Result := Result + ' [W][I][D][V]';
      TalLogType.ERROR:   Result := Result + ' [E][W][I][D][V]';
      TalLogType.ASSERT:  Result := Result + ' [A][E][W][I][D][V]';
      else raise Exception.Create('Error 651AAEA2-4FF7-4621-A4DB-4BA299E238CE');
    end;
    if ALogItem.ThreadID <> MainThreadID then Result := Result + '['+ALIntToStrW(ALogItem.ThreadID)+']';
    if ALogItem.Tag <> '' then Result := Result + ' ' + ALogItem.Tag;
    if (not aIgnoreLogItemMsg) and (ALogItem.msg <> '') then begin
      var lMsg := ALStringReplaceW(ALogItem.msg, #13#10, #10, [rfreplaceALL]);
      lMsg := ALStringReplaceW(lMsg, #13, #10, [rfreplaceALL]);
      Result := ALTrim(ALStringReplaceW(#10+lMsg, #10, #13#10+Result+' | ', [RfReplaceALL]));
    end;
  end;

begin
  Result := '';
  if _ALLogHistory = nil then exit;
  Tmonitor.enter(_ALLogHistory);
  Try
    for var i := _ALLogHistoryIndex downto 0 do
      Result := Result + _LogItemToStr(_ALLogHistory[i], AIgnoreLastLogItemMsg and (_ALLogHistoryIndex=i)) + #13#10;
    for var i := _ALLogHistory.Count - 1 downto _ALLogHistoryIndex + 1 do
      Result := Result + _LogItemToStr(_ALLogHistory[i], false) + #13#10;
  Finally
    Tmonitor.exit(_ALLogHistory);
  End;
  Result := ALTrim(Result);
end;

{***************}
procedure _ALLog(
            Const Tag: String;
            Const msg: String;
            Const &Type: TalLogType;
            Const ThreadID: TThreadID;
            Const CanPreserve: boolean);
begin
  if ALDisableLog then exit;
  {$IF defined(ALCodeProfiler)}
  // Logging can consume time, so to ensure accurate performance statistics,
  // ignore all verbose logs.
  if &Type = TalLogType.VERBOSE then exit;
  {$ENDIF}
  if CanPreserve and (ALMaxLogHistory > 0) and (_ALLogHistory <> nil) then begin
    var LLogItem := _TALLogItem.Create(
                      Tag, // const ATag: String;
                      Msg, // const AMsg: String;
                      &Type, // Const aType: TalLogType
                      ThreadID, // Const AThreadID: TThreadID;
                      Now); // const ATimeStamp: TDateTime
    Tmonitor.enter(_ALLogHistory);
    Try
      _ALLogHistoryIndex := (_ALLogHistoryIndex + 1) mod ALMaxLogHistory;
      if _ALLogHistoryIndex <= _ALLogHistory.Count - 1 then
        _ALLogHistory[_ALLogHistoryIndex] := LLogItem
      else
        _ALLogHistoryIndex := _ALLogHistory.Add(LLogItem);
    Finally
      Tmonitor.exit(_ALLogHistory);
    End;
  end;
  //--
  var LMsg: String;
  {$IF defined(ALCodeProfiler)}
  if ALCodeProfilerIsrunning then begin
    var LMilliseconds: Double := (TStopwatch.GetTimeStamp - ALCodeProfilerAppStartTimeStamp) * ALCodeProfilerMillisecondsPerTick;
    var LMinutes: integer := Trunc(LMilliseconds) div (1000 * 60);
    LMilliseconds := LMilliseconds - (LMinutes * 1000 * 60);
    var LSeconds: integer := Trunc(LMilliseconds) div 1000;
    LMilliseconds := LMilliseconds - (LSeconds * 1000);
    var LHundredNanoseconds: integer := Round(Frac(LMilliseconds) * 10000);
    if Msg <> '' then
      LMsg := Msg + ALFormatW(' | StartTimeStamp: %.2d:%.2d:%.3d.%.5d', [{LHours,} LMinutes, LSeconds, Trunc(LMilliseconds), LHundredNanoseconds])
    else
      LMsg := ALFormatW('StartTimeStamp: %.2d:%.2d:%.3d.%.5d', [{LHours,} LMinutes, LSeconds, Trunc(LMilliseconds), LHundredNanoseconds]);
  end;
  {$ELSE}
  LMsg := msg;
  {$ENDIF}
  {$IF defined(ANDROID)}
  if LMsg = '' then LMsg := '<empty>';
  if ThreadID <> MainThreadID then LMsg := '['+ALIntToStrW(ThreadID)+'] ' + LMsg;
  case &Type of
    TalLogType.VERBOSE: TJutil_Log.JavaClass.v(StringToJString(Tag), StringToJString(LMsg));
    TalLogType.DEBUG: TJutil_Log.JavaClass.d(StringToJString(Tag), StringToJString(LMsg));
    TalLogType.INFO: TJutil_Log.JavaClass.i(StringToJString(Tag), StringToJString(LMsg));
    TalLogType.WARN: TJutil_Log.JavaClass.w(StringToJString(Tag), StringToJString(LMsg));
    TalLogType.ERROR: TJutil_Log.JavaClass.e(StringToJString(Tag), StringToJString(LMsg));
    TalLogType.ASSERT: TJutil_Log.JavaClass.wtf(StringToJString(Tag), StringToJString(LMsg)); // << wtf for What a Terrible Failure but everyone know that it's for what the fuck !
  end;
  {$ELSEIF defined(IOS)}
  If (_LogHandle = nil) or (_ImageHeader = nil) then exit;
  if LMsg <> '' then LMsg := Tag + ' | ' + LMsg
  else LMsg := Tag;
  var LThreadID: String;
  if ThreadID <> MainThreadID then LThreadID := '['+ALIntToStrW(ThreadID)+']'
  else LThreadID := '';
  //On iOS NSLog is limited to 1024 Bytes so if the
  //message is > 1024 bytes split it
  var P: integer := 1;
  while P <= length(LMsg) do begin
    var LMsgPart := ALCopyStr(LMsg, P, 950); // to stay safe
    LMsgPart := ALStringReplaceW(LMsgPart, '%', '%%', [rfReplaceAll]);
    inc(P, 950);
    var M: TMarshaller;
    var LBuf: UInt16 := 0;
    case &Type of
      // TalLogType.VERBOSE: NSLog(StringToID('[V]'+LThreadID+' ' + LMsgPart));
      // TalLogType.DEBUG:   NSLog(StringToID('[D][V]'+LThreadID+' ' + LMsgPart));
      // TalLogType.INFO:    NSLog(StringToID('[I][D][V]'+LThreadID+' ' + LMsgPart));
      // TalLogType.WARN:    NSLog(StringToID('[W][I][D][V]'+LThreadID+' ' + LMsgPart));
      // TalLogType.ERROR:   NSLog(StringToID('[E][W][I][D][V]'+LThreadID+' ' + LMsgPart));
      // TalLogType.ASSERT:  NSLog(StringToID('[A][E][W][I][D][V]'+LThreadID+' ' + LMsgPart));
      TalLogType.VERBOSE: _os_log_impl(_ImageHeader{dso}, _LogHandle{log}, OS_LOG_TYPE_DEFAULT{&type}, M.AsAnsi('[V]'+LThreadID+' '+LMsgPart).ToPointer{format}, @LBuf{buf}, SizeOf(LBuf){size});
      TalLogType.DEBUG:   _os_log_impl(_ImageHeader{dso}, _LogHandle{log}, OS_LOG_TYPE_DEFAULT{&type}, M.AsAnsi('[D][V]'+LThreadID+' '+LMsgPart).ToPointer{format}, @LBuf{buf}, SizeOf(LBuf){size});
      TalLogType.INFO:    _os_log_impl(_ImageHeader{dso}, _LogHandle{log}, OS_LOG_TYPE_DEFAULT{&type}, M.AsAnsi('[I][D][V]'+LThreadID+' '+LMsgPart).ToPointer{format}, @LBuf{buf}, SizeOf(LBuf){size});
      TalLogType.WARN:    _os_log_impl(_ImageHeader{dso}, _LogHandle{log}, OS_LOG_TYPE_DEFAULT{&type}, M.AsAnsi('[W][I][D][V]'+LThreadID+' '+LMsgPart).ToPointer{format}, @LBuf{buf}, SizeOf(LBuf){size});
      TalLogType.ERROR:   _os_log_impl(_ImageHeader{dso}, _LogHandle{log}, OS_LOG_TYPE_DEFAULT{&type}, M.AsAnsi('[E][W][I][D][V]'+LThreadID+' '+LMsgPart).ToPointer{format}, @LBuf{buf}, SizeOf(LBuf){size});
      TalLogType.ASSERT:  _os_log_impl(_ImageHeader{dso}, _LogHandle{log}, OS_LOG_TYPE_DEFAULT{&type}, M.AsAnsi('[A][E][W][I][D][V]'+LThreadID+' '+LMsgPart).ToPointer{format}, @LBuf{buf}, SizeOf(LBuf){size});
    end;
  end;
  {$ELSEIF defined(MSWINDOWS)}
  if ALLogStream <> nil then begin
    If ALPosW(#13#10, LMsg) > 0 then begin
      var LMsgParts := LMsg.Split([#13#10]);
      for var I := Low(LMsgParts) to High(LMsgParts) do
        _ALLog(
          If I = Low(LMsgParts) then Tag else '', // Const Tag: String;
          LMsgParts[I], // Const msg: String;
          &Type, // Const &Type: TalLogType;
          ThreadID, // Const ThreadID: TThreadID;
          CanPreserve); // Const CanPreserve: boolean)
      exit;
    end;
    if (Tag <> '') and (LMsg <> '') then LMsg := Tag + ' | ' + LMsg
    else if LMsg = '' then LMsg := Tag;
    var LThreadID: String;
    if ThreadID <> MainThreadID then LThreadID := '['+ALIntToStrW(ThreadID)+']'
    else LThreadID := '';
    case &Type of
      TalLogType.VERBOSE: LMsg := '[V]'+LThreadID+' ' + LMsg + #13#10;
      TalLogType.DEBUG:   LMsg := '[D][V]'+LThreadID+' ' + LMsg + #13#10;
      TalLogType.INFO:    LMsg := '[I][D][V]'+LThreadID+' ' + LMsg + #13#10;
      TalLogType.WARN:    LMsg := '[W][I][D][V]'+LThreadID+' ' + LMsg + #13#10;
      TalLogType.ERROR:   LMsg := '[E][W][I][D][V]'+LThreadID+' ' + LMsg + #13#10;
      TalLogType.ASSERT:  LMsg := '[A][E][W][I][D][V]'+LThreadID+' ' + LMsg + #13#10;
    end;
    LMsg := ALFormatDatetimeW('yyyy-mm-dd"T"hh:nn:ss.zzz"Z"', ALUtcNow) + ' ' + LMsg;
    var LBytes := TEncoding.UTF8.GetBytes(LMsg);
    TMonitor.Enter(ALLogStream);
    try
      ALLogStream.WriteBuffer(LBytes, Length(LBytes));
    finally
      TMonitor.Exit(ALLogStream);
    end;
  end
  else begin
    if LMsg <> '' then LMsg := Tag + ' | ' + stringReplace(LMsg, '%', '%%', [rfReplaceALL]) // https://quality.embarcadero.com/browse/RSP-15942
    else LMsg := Tag;
    case &Type of
      TalLogType.VERBOSE: OutputDebugString(pointer('[V] ' + LMsg + ' |'));
      TalLogType.DEBUG:   OutputDebugString(pointer('[D][V] ' + LMsg + ' |'));
      TalLogType.INFO:    OutputDebugString(pointer('[I][D][V] ' + LMsg + ' |'));
      TalLogType.WARN:    OutputDebugString(pointer('[W][I][D][V] ' + LMsg + ' |'));
      TalLogType.ERROR:   OutputDebugString(pointer('[E][W][I][D][V] ' + LMsg + ' |'));
      TalLogType.ASSERT:  OutputDebugString(pointer('[A][E][W][I][D][V] ' + LMsg + ' |'));
    end;
  end;
  {$ENDIF}
end;

{**************************************************************************************************}
procedure ALLog(Const Tag: String; Const msg: String; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  if assigned(ALCustomLogMsgProc) then
    ALCustomLogMsgProc(Tag, msg, &Type)
  else
    _ALLog(Tag, msg, &Type, TThread.Current.ThreadID, True{CanPreserve});
end;

{*******************************************************************************}
procedure ALLog(Const Tag: String; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  if assigned(ALCustomLogMsgProc) then
    ALCustomLogMsgProc(Tag, '', &Type)
  else
    _ALLog(Tag, '', &Type, TThread.Current.ThreadID, True{CanPreserve});
end;

{*************************************************************************************************}
procedure ALLog(Const Tag: String; Const E: Exception; const &Type: TalLogType = TalLogType.ERROR);
begin
  if assigned(ALCustomLogExceptionProc) then
    ALCustomLogExceptionProc(Tag, E, &Type)
  else
    _ALLog(Tag, E.message, &Type, TThread.Current.ThreadID, True{CanPreserve});
end;

{****************************************************************************************************************************************************************}
procedure ALLog(Const Tag: String; const TagArgs: array of const; Const msg: String; const msgArgs: array of const; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  ALLog(ALFormatW(Tag, TagArgs), ALFormatW(msg, msgArgs), &Type);
end;

{*********************************************************************************************************************************}
procedure ALLog(Const Tag: String; Const msg: String; const msgArgs: array of const; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  ALLog(Tag, ALFormatW(msg, msgArgs), &Type);
end;

{***********************************************************************************************************}
procedure ALLog(Const Tag: String; const Args: array of const; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  ALLog(ALFormatW(Tag, Args), &Type);
end;

{*****************************************************************************************************************************}
procedure ALLog(Const Tag: String; const Args: array of const; Const E: Exception; const &Type: TalLogType = TalLogType.ERROR);
begin
  ALLog(ALFormatW(Tag, Args), E, &Type);
end;

{**********************************************************************************************************}
procedure ALLog(Const Tag: AnsiString; Const msg: AnsiString; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  ALLog(String(Tag), String(msg), &Type);
end;

{***********************************************************************************}
procedure ALLog(Const Tag: AnsiString; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  ALLog(String(Tag), &Type);
end;

{*****************************************************************************************************}
procedure ALLog(Const Tag: AnsiString; Const E: Exception; const &Type: TalLogType = TalLogType.ERROR);
begin
  ALLog(String(Tag), E, &Type);
end;

{************************************************************************************************************************************************************************}
procedure ALLog(Const Tag: AnsiString; const TagArgs: array of const; Const msg: AnsiString; const msgArgs: array of const; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  ALLog(String(Tag), TagArgs, String(msg), msgArgs, &Type);
end;

{*****************************************************************************************************************************************}
procedure ALLog(Const Tag: AnsiString; Const msg: AnsiString; const msgArgs: array of const; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  ALLog(String(Tag), String(msg), msgArgs, &Type);
end;

{***************************************************************************************************************}
procedure ALLog(Const Tag: AnsiString; const Args: array of const; const &Type: TalLogType = TalLogType.VERBOSE);
begin
  ALLog(String(Tag), Args, &Type);
end;

{*********************************************************************************************************************************}
procedure ALLog(Const Tag: AnsiString; const Args: array of const; Const E: Exception; const &Type: TalLogType = TalLogType.ERROR);
begin
  ALLog(String(Tag), Args, E, &Type);
end;

{******************************************}
Function AlBoolToInt(Value:Boolean):Integer;
Begin
  If Value then result := 1
  else result := 0;
end;

{******************************************}
Function AlIntToBool(Value:integer):boolean;
begin
  result := Value <> 0;
end;

{***************************************************************}
Function ALMediumPos(LTotal, LBorder, LObject : integer):Integer;
Begin
  result := (LTotal - (LBorder*2) - LObject) div 2 + LBorder;
End;

{************************************************************************************************}
function ALTryRGBAHexToAlphaColor(const aHexValue: String; out AAlphaColor: TAlphaColor): Boolean;
begin
  var R, G, B, A: Integer;
  case Length(aHexValue) of
    6: // RRGGBB
      begin
        If not ALTryStrToInt('$' + AHexValue.Substring(0, 2), R) or (R < low(Byte)) or (R > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(2, 2), G) or (G < low(Byte)) or (G > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(4, 2), B) or (B < low(Byte)) or (B > high(Byte)) then exit(false);
        A := high(Byte);
      end;
    8: // RRGGBBAA
      begin
        If not ALTryStrToInt('$' + AHexValue.Substring(0, 2), R) or (R < low(Byte)) or (R > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(2, 2), G) or (G < low(Byte)) or (G > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(4, 2), B) or (B < low(Byte)) or (B > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(6, 2), A) or (A < low(Byte)) or (A > high(Byte)) then exit(false);
      end;
  else
    exit(False);
  end;
  AAlphaColor := MakeColor(R, G, B, A);
  Result := True;
end;

{*******************************************************************}
function ALRGBAHexToAlphaColor(const aHexValue: String): TAlphaColor;
begin
  if not ALTryRGBAHexToAlphaColor(aHexValue, Result) then
    raise Exception.Create('Invalid RGBA hex color format');
end;

{************************************************************************************************}
function ALTryARGBHexToAlphaColor(const aHexValue: String; out AAlphaColor: TAlphaColor): Boolean;
begin
  var R, G, B, A: Integer;
  case Length(aHexValue) of
    6: // RRGGBB
      begin
        A := high(Byte);
        If not ALTryStrToInt('$' + AHexValue.Substring(0, 2), R) or (R < low(Byte)) or (R > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(2, 2), G) or (G < low(Byte)) or (G > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(4, 2), B) or (B < low(Byte)) or (B > high(Byte)) then exit(false);
      end;
    8: // AARRGGBB
      begin
        If not ALTryStrToInt('$' + AHexValue.Substring(0, 2), A) or (A < low(Byte)) or (A > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(2, 2), R) or (R < low(Byte)) or (R > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(4, 2), G) or (G < low(Byte)) or (G > high(Byte)) then exit(false);
        If not ALTryStrToInt('$' + AHexValue.Substring(6, 2), B) or (B < low(Byte)) or (B > high(Byte)) then exit(false);
      end;
  else
    exit(False);
  end;
  AAlphaColor := MakeColor(R, G, B, A);
  Result := True;
end;

{*******************************************************************}
function ALARGBHexToAlphaColor(const aHexValue: String): TAlphaColor;
begin
  if not ALTryARGBHexToAlphaColor(aHexValue, Result) then
    raise Exception.Create('Invalid ARGB hex color format');
end;

{********************************************************************}
function ALAlphaColorToRGBHex(const aAlphaColor: TAlphaColor): String;
begin
  var R := TAlphaColorRec(aAlphaColor).R;
  var G := TAlphaColorRec(aAlphaColor).G;
  var B := TAlphaColorRec(aAlphaColor).B;
  Result := Format('%.2x%.2x%.2x', [R, G, B]);
end;

{*******************************************************************}
function ALCeil(const X: Single; const Epsilon: Single = 0): Integer;
begin
  Result := ceil(X - Epsilon);
end;

{*******************************************************************}
function ALCeil(const X: Double; const Epsilon: Double = 0): Integer;
begin
  Result := ceil(X - Epsilon);
end;

{***********************************************************************}
function ALCeil(const X: Extended; const Epsilon: Extended = 0): Integer;
begin
  Result := ceil(X - Epsilon);
end;

{********************************************************************}
function ALFloor(const X: Single; const Epsilon: Single = 0): Integer;
begin
  Result := Floor(X + Epsilon);
end;

{********************************************************************}
function ALFloor(const X: Double; const Epsilon: Double = 0): Integer;
begin
  Result := Floor(X + Epsilon);
end;

{************************************************************************}
function ALFloor(const X: Extended; const Epsilon: Extended = 0): Integer;
begin
  Result := Floor(X + Epsilon);
end;

{************************************************************************************************}
function ALIfThenA(AValue: Boolean; const ATrue: AnsiString; AFalse: AnsiString = ''): AnsiString;
begin
  if AValue then
    Result := ATrue
  else
    Result := AFalse;
end;

{************************************************************************************}
function ALIfThenW(AValue: Boolean; const ATrue: String; AFalse: String = ''): String;
begin
  if AValue then
    Result := ATrue
  else
    Result := AFalse;
end;

{*******************************************************************************************}
function ALIfThen(AValue: Boolean; const ATrue: Integer; const AFalse: Integer = 0): Integer;
begin
  if AValue then
    Result := ATrue
  else
    Result := AFalse;
end;

{*************************************************************************************}
function ALIfThen(AValue: Boolean; const ATrue: Int64; const AFalse: Int64 = 0): Int64;
begin
  if AValue then
    Result := ATrue
  else
    Result := AFalse;
end;

{****************************************************************************************}
function ALIfThen(AValue: Boolean; const ATrue: UInt64; const AFalse: UInt64 = 0): UInt64;
begin
  if AValue then
    Result := ATrue
  else
    Result := AFalse;
end;

{****************************************************************************************}
function ALIfThen(AValue: Boolean; const ATrue: Single; const AFalse: Single = 0): Single;
begin
  if AValue then
    Result := ATrue
  else
    Result := AFalse;
end;

{****************************************************************************************}
function ALIfThen(AValue: Boolean; const ATrue: Double; const AFalse: Double = 0): Double;
begin
  if AValue then
    Result := ATrue
  else
    Result := AFalse;
end;

{**********************************************************************************************}
function ALIfThen(AValue: Boolean; const ATrue: Extended; const AFalse: Extended = 0): Extended;
begin
  if AValue then
    Result := ATrue
  else
    Result := AFalse;
end;

{$IF defined(MSWindows)}
var
  ALPerformanceFrequency: TLargeInteger;
{$ENDIF}

{********************************}
function ALElapsedTimeNano: int64;
begin
  {$IFDEF ANDROID}
  var res: timespec;
  clock_gettime(CLOCK_MONOTONIC, @res);
  Result := Int64(ALNanosPerSec) * res.tv_sec + res.tv_nsec;
  {$ELSEIF defined(IOS)}
  Result := AbsoluteToNanoseconds(mach_absolute_time)
  {$ELSEIF defined(ALMacOS)}
  Result := AbsoluteToNanoseconds(mach_absolute_time)
  {$ELSEIF defined(MSWindows)}
  if ALPerformanceFrequency = -1 then begin
    if not QueryPerformanceFrequency(ALPerformanceFrequency) then
      ALPerformanceFrequency := 0;
  end;
  if ALPerformanceFrequency = 0 then Result := timeGetTime * ALNanosPerMs
  else begin
    var PerformanceCounter: Int64;
    QueryPerformanceCounter(PerformanceCounter);
    Result := trunc(PerformanceCounter / (ALPerformanceFrequency{counts per second} / ALNanosPerSec{nanos per second}));
  end;
  {$ELSE}
    Raise Exception.Create('The platform has not been implemented yet');
  {$ENDIF}
end;

{*******************************************}
function ALElapsedTimeMillisAsDouble: Double;
begin
  Result := ALElapsedTimeNano / ALNanosPerMs;
end;

{*****************************************}
function ALElapsedTimeMillisAsInt64: int64;
begin
  Result := trunc(ALElapsedTimeNano / ALNanosPerMs);
end;

{********************************************}
function ALElapsedTimeSecondsAsDouble: Double;
begin
  Result := ALElapsedTimeNano / ALNanosPerSec;
end;

{******************************************}
function ALElapsedTimeSecondsAsInt64: int64;
begin
  Result := trunc(ALElapsedTimeNano / ALNanosPerSec);
end;

{********************************************************************************************}
class function TALLatLng.Create(const ALatitude: Double; const ALongitude: Double): TALLatLng;
begin
  Result.Latitude := ALatitude;
  Result.Longitude := ALongitude;
end;

{**********************************}
function TALLatLng.IsValid: Boolean;
begin
  Result := ALIsvalidLatlng(Latitude, Longitude);
end;

{*********************************************************************}
function ALIsValidLatlng(const ALatitude, ALongitude: Double): Boolean;
begin
  result := (ALatitude >= -90) and (ALatitude <= 90) and
            (ALongitude >= -180) and (ALongitude <= 180);
end;

{*******************************************************************************************************************}
function ALGetDistanceBetween2Points(const ALatitude1, ALongitude1, ALatitude2, ALongitude2: Double): Double{meters};
begin
  // Haversine formula
  var dLat: Double := (ALatitude2 - ALatitude1) * (PI / 180); // Difference in latitude (radians)
  var dLon: Double := (ALongitude2 - ALongitude1) * (PI / 180); // Difference in longitude (radians)
  var a: Double := Sqr(Sin(dLat / 2)) + Cos(ALatitude1 * (PI / 180)) * Cos(ALatitude2 * (PI / 180)) * Sqr(Sin(dLon / 2));
  Result := 2 * 6371{Earth's mean radius in km} * ArcTan2(Sqrt(a), Sqrt(1 - a)) * 1000; // Distance in meters
end;

{*************************************}
function  ALGetAppVersionA: AnsiString;
begin
  {$IF defined(ANDROID)}
  Result := AnsiString(ALGetAppVersionW)
  {$ELSEIF defined(IOS)}
  Result := AnsiString(ALGetAppVersionW)
  {$ELSEIF defined(MSWINDOWS)}
  Result := AlGetFileVersionA(ALGetModulePathW+ALGetModuleNameW);
  {$ELSE}
  Result := 'x.x.x';
  {$ENDIF}
end;

{*********************************}
function  ALGetAppVersionW: String;
begin
  {$IF defined(ANDROID)}
  var LPackageManager := TandroidHelper.Activity.getPackageManager;
  if LPackageManager <> nil then begin
    var LPackageInfo := LPackageManager.getPackageInfo(TandroidHelper.Context.getPackageName(), TJPackageManager.JavaClass.GET_ACTIVITIES);
    if LPackageInfo <> nil then Result := JStringToString(LPackageInfo.versionName) // 1.0.8
    else Result := 'x.x.x';
  end
  else Result := 'x.x.x';
  {$ELSEIF defined(IOS)}
  var LVersionObject := TiOSHelper.MainBundle.infoDictionary.objectForKey(StringToID('CFBundleVersion'));
  if LVersionObject <> nil then Result := NSStrToStr(TNSString.Wrap(LVersionObject)) // 1.0.8
  else Result := 'x.x.x';
  {$ELSEIF defined(MSWINDOWS)}
  Result := AlGetFileVersionW(ALGetModulePathW+ALGetModuleNameW);
  {$ELSE}
  Result := 'x.x.x';
  {$ENDIF}
end;

{***************************************************************}
function ALSemanticVersionToInt64(const AVersion: string): Int64;
begin
  var LParts := AVersion.Split(['.']);
  if Length(LParts) <> 3 then
    raise Exception.CreateFmt('Invalid version format: "%s". Expected x.x.x', [AVersion]);
  var LMajor: Int64 := ALStrToInt64(LParts[0]);
  var LMinor: Int64 := ALStrToInt64(LParts[1]);
  var LPatch: Int64 := ALStrToInt64(LParts[2]);
  if (LMajor < 0) or (LMajor > 999999) or
     (LMinor < 0) or (LMinor > 999999) or
     (LPatch < 0) or (LPatch > 999999) then
    raise Exception.CreateFmt('Invalid version value: "%s". Each part must be between 0 and 999999.', [AVersion]);
  Result := (LMajor * 1000000000000) +
            (LMinor * 1000000) +
            LPatch;
end;

{********************************************************************}
function ALInt64ToSemanticVersionA(const AVersion: Int64): AnsiString;
begin
  const CPartBase: Int64 = 1000000;
  if (AVersion < 0) or (AVersion > 999999999999999999) then
    raise Exception.CreateFmt('Invalid packed version: %d.', [AVersion]);
  var LMajor: Int64 := AVersion div (CPartBase * CPartBase);
  var LMinor: Int64 := (AVersion div CPartBase) mod CPartBase;
  var LPatch: Int64 := AVersion mod CPartBase;
  Result := ALIntToStrA(LMajor) + '.' +
            ALIntToStrA(LMinor) + '.' +
            ALIntToStrA(LPatch);
end;

{****************************************************************}
function ALInt64ToSemanticVersionW(const AVersion: Int64): string;
begin
  const CPartBase: Int64 = 1000000;
  if (AVersion < 0) or (AVersion > 999999999999999999) then
    raise Exception.CreateFmt('Invalid packed version: %d.', [AVersion]);
  var LMajor: Int64 := AVersion div (CPartBase * CPartBase);
  var LMinor: Int64 := (AVersion div CPartBase) mod CPartBase;
  var LPatch: Int64 := AVersion mod CPartBase;
  Result := ALIntToStrW(LMajor) + '.' +
            ALIntToStrW(LMinor) + '.' +
            ALIntToStrW(LPatch);
end;

{****************}
{$IFDEF MSWINDOWS}
Function ALGetDynamicTimeZoneInformations: Tarray<TDynamicTimeZoneInformation>;
var LResult: Dword;
    LdynamicTimezone:TDynamicTimeZoneInformation;
    I: integer;
begin
  setlength(result, 200);
  for i := 0 to maxint do begin
    Lresult := EnumDynamicTimeZoneInformation(I, @LdynamicTimezone);
    if (Lresult = ERROR_SUCCESS) then begin
      if i >= length(result) then Setlength(Result, length(result) + 100);
      Result[i] := LdynamicTimezone;
    end
    else if (Lresult = ERROR_NO_MORE_ITEMS) then begin
      setlength(result, i);
      break
    end
    else raiseLastOsError
  end;
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Function ALGetDynamicTimeZoneInformation(const aTimeZoneKeyName: String): TDynamicTimeZoneInformation;
var LDynamicTimeZoneInformations: Tarray<TDynamicTimeZoneInformation>;
    I: integer;
begin
  LDynamicTimeZoneInformations := ALGetDynamicTimeZoneInformations;
  for I := low(LDynamicTimeZoneInformations) to High(LDynamicTimeZoneInformations) do
    if ALSameTextW(LDynamicTimeZoneInformations[i].TimeZoneKeyName, aTimeZoneKeyName) then begin
      result := LDynamicTimeZoneInformations[i];
      Exit;
    end;
  raise Exception.Create('Unknown TimeZoneKeyName');
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
function ALFileTimeToDateTime(Const AFileTime: TFileTime): TDateTime;
var LSystemTime: TSystemTime;
begin
  if not FileTimeToSystemTime(AFileTime, LSystemTime) then raiseLastOsError;
  result := SystemTimeToDateTime(LSystemTime);
end;
{$ENDIF MSWINDOWS}

{************************************************************************}
function AlLocalDateTimeToUTC(Const aLocalDateTime: TDateTime): TdateTime;
begin
  result := TTimeZone.Local.ToUniversalTime(aLocalDateTime);
end;

{****************}
{$IFDEF MSWINDOWS}
Function AlLocalDateTimeToUTC(const aTimeZoneKeyName: String; aLocalDateTime: TdateTime): TdateTime; overload;
var LDynamicTimeZoneInformations: Tarray<TDynamicTimeZoneInformation>;
    LSystemTime, LLocalTime: TSystemTime;
    I: integer;
begin
  LDynamicTimeZoneInformations := ALGetDynamicTimeZoneInformations;
  for I := low(LDynamicTimeZoneInformations) to High(LDynamicTimeZoneInformations) do begin
    if ALSameTextW(LDynamicTimeZoneInformations[i].TimeZoneKeyName, aTimeZoneKeyName) then begin
      DecodeDateTime(
        aLocalDateTime,
        LLocalTime.wYear,
        LLocalTime.wMonth,
        LLocalTime.wDay,
        LLocalTime.wHour,
        LLocalTime.wMinute,
        LLocalTime.wSecond,
        LLocalTime.wMilliseconds);
      LLocalTime.wDayOfWeek := DayOfWeek(aLocalDateTime) - 1;
      if TzSpecificLocalTimeToSystemTimeEx(@LDynamicTimeZoneInformations[i], LLocalTime, LSystemTime) then begin
        Result := EncodeDateTime(
                    LSystemTime.wYear,
                    LSystemTime.wMonth,
                    LSystemTime.wDay,
                    LSystemTime.wHour,
                    LSystemTime.wMinute,
                    LSystemTime.wSecond,
                    LSystemTime.wMilliseconds);
        exit;
      end
      else
        RaiseLastOsError;
    end;
  end;
  raise Exception.Create('Unknown TimeZoneKeyName');
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Function AlLocalDateTimeToUTC(const aTimeZoneInformation: TDynamicTimeZoneInformation; aLocalDateTime: TdateTime): TdateTime; overload;
var LSystemTime, LLocalTime: TSystemTime;
begin
  DecodeDateTime(
    aLocalDateTime,
    LLocalTime.wYear,
    LLocalTime.wMonth,
    LLocalTime.wDay,
    LLocalTime.wHour,
    LLocalTime.wMinute,
    LLocalTime.wSecond,
    LLocalTime.wMilliseconds);
  LLocalTime.wDayOfWeek := DayOfWeek(aLocalDateTime) - 1;
  if TzSpecificLocalTimeToSystemTimeEx(@aTimeZoneInformation, LLocalTime, LSystemTime) then
    Result := EncodeDateTime(
                LSystemTime.wYear,
                LSystemTime.wMonth,
                LSystemTime.wDay,
                LSystemTime.wHour,
                LSystemTime.wMinute,
                LSystemTime.wSecond,
                LSystemTime.wMilliseconds)
  else
    RaiseLastOsError;
end;
{$ENDIF}

{**********************************************************************}
function AlUTCDateTimeToLocal(Const aUTCDateTime: TDateTime): TdateTime;
begin
  result := TTimeZone.Local.ToLocalTime(aUTCDateTime);
end;

{****************}
{$IFDEF MSWINDOWS}
Function AlUTCDateTimeToLocal(const aTimeZoneKeyName: String; aUTCDateTime: TdateTime): TdateTime; overload;
var LDynamicTimeZoneInformations: Tarray<TDynamicTimeZoneInformation>;
    LSystemTime, LLocalTime: TSystemTime;
    I: integer;
begin
  LDynamicTimeZoneInformations := ALGetDynamicTimeZoneInformations;
  for I := low(LDynamicTimeZoneInformations) to High(LDynamicTimeZoneInformations) do begin
    if ALSameTextW(LDynamicTimeZoneInformations[i].TimeZoneKeyName, aTimeZoneKeyName) then begin
      DecodeDateTime(
        aUTCDateTime,
        LSystemTime.wYear,
        LSystemTime.wMonth,
        LSystemTime.wDay,
        LSystemTime.wHour,
        LSystemTime.wMinute,
        LSystemTime.wSecond,
        LSystemTime.wMilliseconds);
      LLocalTime.wDayOfWeek := DayOfWeek(aUTCDateTime) - 1;
      if SystemTimeToTzSpecificLocalTime(@LDynamicTimeZoneInformations[i], LSystemTime, LLocalTime) then begin
        Result := EncodeDateTime(
                    LLocalTime.wYear,
                    LLocalTime.wMonth,
                    LLocalTime.wDay,
                    LLocalTime.wHour,
                    LLocalTime.wMinute,
                    LLocalTime.wSecond,
                    LLocalTime.wMilliseconds);
        exit;
      end
      else
        RaiseLastOsError;
    end;
  end;
  raise Exception.Create('Unknown TimeZoneKeyName');
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Function AlUTCDateTimeToLocal(const aTimeZoneInformation: TDynamicTimeZoneInformation; aUTCDateTime: TdateTime): TdateTime; overload;
var LSystemTime, LLocalTime: TSystemTime;
begin
  DecodeDateTime(
    aUTCDateTime,
    LSystemTime.wYear,
    LSystemTime.wMonth,
    LSystemTime.wDay,
    LSystemTime.wHour,
    LSystemTime.wMinute,
    LSystemTime.wSecond,
    LSystemTime.wMilliseconds);
  LLocalTime.wDayOfWeek := DayOfWeek(aUTCDateTime) - 1;
  if SystemTimeToTzSpecificLocalTime(@aTimeZoneInformation, LSystemTime, LLocalTime) then
    Result := EncodeDateTime(
                LLocalTime.wYear,
                LLocalTime.wMonth,
                LLocalTime.wDay,
                LLocalTime.wHour,
                LLocalTime.wMinute,
                LLocalTime.wSecond,
                LLocalTime.wMilliseconds)
  else
    RaiseLastOsError;
end;
{$ENDIF}

{**********}
{$IFDEF IOS}
function ALNSDateToUTCDateTime(const ADateTime: NSDate): TDateTime;
begin
  if ADateTime <> nil then
    Result := ADateTime.TimeIntervalSince1970 / SecsPerDay + EncodeDate(1970, 1, 1)
  else
    Result := 0.0;
end;
{$ENDIF}

{***********************************}
function ALGetIanaTimeZoneId: String;
begin
  {$IF Defined(ANDROID)}
  Result := JStringToString(TJTimeZone.JavaClass.getDefault.getID);
  {$ELSEIF Defined(IOS)}
  Result := NSStrToStr(TNSTimeZone.OCClass.localTimeZone.name);
  {$ELSEIF defined(ALMACOS)}
  Result := NSStrToStr(TNSTimeZone.Wrap(TNSTimeZone.OCClass.localTimeZone).name);
  {$ELSE}
  Result := '';
  {$ENDIF}
end;

{*************************}
{The same like Now but used
 UTC-time not local time.}
function ALUTCNow: TDateTime;
begin
  result := TTimeZone.Local.ToUniversalTime(NOW);
end;

{****************************************************************}
Function ALInc(var x: integer; const Count: integer = 1): Integer;
begin
  inc(X, count);
  result := X;
end;

{********************************************************************}
procedure ALAssignError(Const ASource: TObject; const ADest: Tobject);
begin
  var LSourceName: string;
  if ASource <> nil then LSourceName := ASource.ClassName
  else LSourceName := 'nil';
  var LDestName: string;
  if ADest <> nil then LDestName := ADest.ClassName
  else LDestName := 'nil';
  raise EConvertError.CreateResFmt(@SAssignError, [LSourceName, LDestName]);
end;

{*********************************************************}
procedure ALMove(const Source; var Dest; Count: NativeInt);
begin
  Move(Source, Dest, Count);
end;

{**************************************************************************}
function ALSameBytes(const ABytes1: TBytes; const ABytes2: TBytes): Boolean;
begin
  if Length(ABytes1) <> Length(ABytes2) then Exit(False);
  if Length(ABytes1) = 0 then Exit(True);
  Result := CompareMem(Pointer(ABytes1), Pointer(ABytes2), Length(ABytes1));
end;

{*****************************************************************************************************}
procedure ALMonitorEnter(const AObject: TObject {$IF defined(DEBUG)}; const ATag: string = ''{$ENDIF});
begin
  {$IF defined(DEBUG)}
  //ALLog('ALMonitorEnter', ATag, TALLogType.verbose);
  if not TMonitor.Enter(AObject, 1{Timeout}) then begin
    if ATag <> '' then ALLog(ATag, 'Lock contention detected', TALLogType.WARN);
    TMonitor.Enter(AObject);
  end;
  {$ELSE}
  TMonitor.Enter(AObject);
  {$ENDIF}
end;

{****************************************************************************************************}
procedure ALMonitorExit(const AObject: TObject {$IF defined(DEBUG)}; const ATag: string = ''{$ENDIF});
begin
  {$IF defined(DEBUG)}
  //ALLog('ALMonitorExit', ATag, TALLogType.verbose);
  {$ENDIF}
  TMonitor.Exit(AObject);
end;

{$IF defined(MSWINDOWS)}
{*}
var
  ALRunningMutex: THandle = 0;

{*************************************************************}
function ALIsAlreadyRunning(const AMutexName: String): Boolean;
begin
  if ALRunningMutex <> 0 then Exit(False);
  ALRunningMutex := CreateMutex(nil, True, PChar('Global\' + AMutexName));
  if ALRunningMutex = 0 then RaiseLastOSError;
  Result := GetLastError = ERROR_ALREADY_EXISTS;
end;
{$ENDIF}

{******************************************************}
{Accepts number of milliseconds in the parameter aValue,
 provides 1000 times more precise value of TDateTime}
function ALUnixMsToDateTime(const aValue: Int64): TDateTime;
begin
  Result := IncMilliSecond(UnixDateDelta, aValue);
end;

{*******************************************************}
{Returns UNIX-time as the count of milliseconds since the
 UNIX epoch. Can be very useful for the purposes of
 special precision.}
function ALDateTimeToUnixMs(const aValue: TDateTime): Int64;
begin
  result := MilliSecondsBetween(UnixDateDelta, aValue);
  if aValue < UnixDateDelta then result := -result;
end;

{****************}
{$IFDEF MSWINDOWS}
function ALConsoleForegroundColorToCode(const AColor : TALConsoleColor): Word;
begin
  case AColor of
    TALConsoleColor.ccRed : Result := FOREGROUND_RED or FOREGROUND_INTENSITY;
    TALConsoleColor.ccDarkRed : Result := FOREGROUND_RED;
    TALConsoleColor.ccBlue : Result := FOREGROUND_BLUE or FOREGROUND_INTENSITY;
    TALConsoleColor.ccDarkBlue : Result := FOREGROUND_BLUE;
    TALConsoleColor.ccGreen : Result := FOREGROUND_GREEN or FOREGROUND_INTENSITY;
    TALConsoleColor.ccDarkGreen : Result := FOREGROUND_GREEN;
    TALConsoleColor.ccYellow : Result := FOREGROUND_GREEN or FOREGROUND_RED or FOREGROUND_INTENSITY;
    TALConsoleColor.ccDarkYellow : Result := FOREGROUND_GREEN or FOREGROUND_RED;
    TALConsoleColor.ccAqua : Result := FOREGROUND_GREEN or FOREGROUND_BLUE or FOREGROUND_INTENSITY;
    TALConsoleColor.ccDarkAqua : Result := FOREGROUND_GREEN or FOREGROUND_BLUE;
    TALConsoleColor.ccPurple : Result := FOREGROUND_BLUE or FOREGROUND_RED or FOREGROUND_INTENSITY;
    TALConsoleColor.ccDarkPurple : Result := FOREGROUND_BLUE or FOREGROUND_RED;
    TALConsoleColor.ccGrey : Result := FOREGROUND_INTENSITY;
    TALConsoleColor.ccBlack : Result := 0;
    TALConsoleColor.ccWhite : Result := FOREGROUND_BLUE or FOREGROUND_GREEN or FOREGROUND_RED or FOREGROUND_INTENSITY;
    TALConsoleColor.ccDarkWhite : Result := FOREGROUND_BLUE or FOREGROUND_GREEN or FOREGROUND_RED;
    else raise Exception.Create('Unknown color');
  end;
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
function ALConsoleBackgroundColorToCode(const AColor : TALConsoleColor): Word;
begin
  case AColor of
    TALConsoleColor.ccRed : Result := BACKGROUND_RED or BACKGROUND_INTENSITY;
    TALConsoleColor.ccDarkRed : Result := BACKGROUND_RED;
    TALConsoleColor.ccBlue : Result := BACKGROUND_BLUE or BACKGROUND_INTENSITY;
    TALConsoleColor.ccDarkBlue : Result := BACKGROUND_BLUE;
    TALConsoleColor.ccGreen : Result := BACKGROUND_GREEN or BACKGROUND_INTENSITY;
    TALConsoleColor.ccDarkGreen : Result := BACKGROUND_GREEN;
    TALConsoleColor.ccYellow : Result := BACKGROUND_GREEN or BACKGROUND_RED or BACKGROUND_INTENSITY;
    TALConsoleColor.ccDarkYellow : Result := BACKGROUND_GREEN or BACKGROUND_RED;
    TALConsoleColor.ccAqua : Result := BACKGROUND_GREEN or BACKGROUND_BLUE or BACKGROUND_INTENSITY;
    TALConsoleColor.ccDarkAqua : Result := BACKGROUND_GREEN or BACKGROUND_BLUE;
    TALConsoleColor.ccPurple : Result := BACKGROUND_BLUE or BACKGROUND_RED or BACKGROUND_INTENSITY;
    TALConsoleColor.ccDarkPurple : Result := BACKGROUND_BLUE or BACKGROUND_RED;
    TALConsoleColor.ccGrey : Result := BACKGROUND_INTENSITY;
    TALConsoleColor.ccBlack : Result := 0;
    TALConsoleColor.ccWhite : Result := BACKGROUND_BLUE or BACKGROUND_GREEN or BACKGROUND_RED or BACKGROUND_INTENSITY;
    TALConsoleColor.ccDarkWhite : Result := BACKGROUND_BLUE or BACKGROUND_GREEN or BACKGROUND_RED;
    else raise Exception.Create('Unknown color');
  end;
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
function ALConsoleCodeToForegroundColor(const ACode : Word): TALConsoleColor;
begin
  case ACode of
    FOREGROUND_RED or FOREGROUND_INTENSITY: Result := TALConsoleColor.ccRed;
    FOREGROUND_RED: Result := TALConsoleColor.ccDarkRed;
    FOREGROUND_BLUE or FOREGROUND_INTENSITY: Result := TALConsoleColor.ccBlue;
    FOREGROUND_BLUE: Result := TALConsoleColor.ccDarkBlue;
    FOREGROUND_GREEN or FOREGROUND_INTENSITY: Result := TALConsoleColor.ccGreen;
    FOREGROUND_GREEN: Result := TALConsoleColor.ccDarkGreen;
    FOREGROUND_GREEN or FOREGROUND_RED or FOREGROUND_INTENSITY: Result := TALConsoleColor.ccYellow;
    FOREGROUND_GREEN or FOREGROUND_RED: Result := TALConsoleColor.ccDarkYellow;
    FOREGROUND_GREEN or FOREGROUND_BLUE or FOREGROUND_INTENSITY: Result := TALConsoleColor.ccAqua;
    FOREGROUND_GREEN or FOREGROUND_BLUE: Result := TALConsoleColor.ccDarkAqua;
    FOREGROUND_BLUE or FOREGROUND_RED or FOREGROUND_INTENSITY: Result := TALConsoleColor.ccPurple;
    FOREGROUND_BLUE or FOREGROUND_RED: Result := TALConsoleColor.ccDarkPurple;
    FOREGROUND_INTENSITY: Result := TALConsoleColor.ccGrey;
    0: Result := TALConsoleColor.ccBlack;
    FOREGROUND_BLUE or FOREGROUND_GREEN or FOREGROUND_RED or FOREGROUND_INTENSITY: Result := TALConsoleColor.ccWhite;
    FOREGROUND_BLUE or FOREGROUND_GREEN or FOREGROUND_RED: Result := TALConsoleColor.ccDarkWhite;
    else raise Exception.Create('Unknown code');
  end;
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
function ALConsoleCodeToBackgroundColor(const ACode : Word): TALConsoleColor;
begin
  case ACode of
    BACKGROUND_RED or BACKGROUND_INTENSITY: Result := TALConsoleColor.ccRed;
    BACKGROUND_RED: Result := TALConsoleColor.ccDarkRed;
    BACKGROUND_BLUE or BACKGROUND_INTENSITY: Result := TALConsoleColor.ccBlue;
    BACKGROUND_BLUE: Result := TALConsoleColor.ccDarkBlue;
    BACKGROUND_GREEN or BACKGROUND_INTENSITY: Result := TALConsoleColor.ccGreen;
    BACKGROUND_GREEN: Result := TALConsoleColor.ccDarkGreen;
    BACKGROUND_GREEN or BACKGROUND_RED or BACKGROUND_INTENSITY: Result := TALConsoleColor.ccYellow;
    BACKGROUND_GREEN or BACKGROUND_RED: Result := TALConsoleColor.ccDarkYellow;
    BACKGROUND_GREEN or BACKGROUND_BLUE or BACKGROUND_INTENSITY: Result := TALConsoleColor.ccAqua;
    BACKGROUND_GREEN or BACKGROUND_BLUE: Result := TALConsoleColor.ccDarkAqua;
    BACKGROUND_BLUE or BACKGROUND_RED or BACKGROUND_INTENSITY: Result := TALConsoleColor.ccPurple;
    BACKGROUND_BLUE or BACKGROUND_RED: Result := TALConsoleColor.ccDarkPurple;
    BACKGROUND_INTENSITY: Result := TALConsoleColor.ccGrey;
    0: Result := TALConsoleColor.ccBlack;
    BACKGROUND_BLUE or BACKGROUND_GREEN or BACKGROUND_RED or BACKGROUND_INTENSITY: Result := TALConsoleColor.ccWhite;
    BACKGROUND_BLUE or BACKGROUND_GREEN or BACKGROUND_RED: Result := TALConsoleColor.ccDarkWhite;
    else raise Exception.Create('Unknown code');
  end;
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
procedure ALGetConsoleColors(out AForegroundColor: TALConsoleColor; out ABackgroundColor: TALConsoleColor);
var LConsoleInfo: _CONSOLE_SCREEN_BUFFER_INFO;
    LStdOut: THandle;
begin
  LStdOut := GetStdHandle(STD_OUTPUT_HANDLE);
  if LStdOut = INVALID_HANDLE_VALUE then RaiseLastOsError;
  if GetConsoleScreenBufferInfo(LStdOut, LConsoleInfo) then begin
    AForegroundColor := ALConsoleCodeToForegroundColor(LConsoleInfo.wAttributes and (FOREGROUND_BLUE or FOREGROUND_GREEN or FOREGROUND_RED or FOREGROUND_INTENSITY));
    ABackgroundColor := ALConsoleCodeToBackgroundColor(LConsoleInfo.wAttributes and (BACKGROUND_BLUE or BACKGROUND_GREEN or BACKGROUND_RED or BACKGROUND_INTENSITY));
  end
  else RaiseLastOsError;
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
procedure ALSetConsoleColors(const AForegroundColor: TALConsoleColor; const ABackgroundColor: TALConsoleColor);
var LStdOut: THandle;
begin
  LStdOut := GetStdHandle(STD_OUTPUT_HANDLE);
  if LStdOut = INVALID_HANDLE_VALUE then RaiseLastOsError;
  SetConsoleTextAttribute(
    LStdOut,
    ALConsoleForegroundColorToCode(AForegroundColor) or ALConsoleBackgroundColorToCode(ABackgroundColor));
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Procedure ALWriteLN(const AStr: AnsiString);
begin
  System.Write(AStr);
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Procedure ALWriteLN(const AStr: AnsiString; const aForegroundColor: TALConsoleColor);
var LForegroundColor: TALConsoleColor;
    LBackgroundColor: TALConsoleColor;
begin
  ALGetConsoleColors(LForegroundColor, LBackgroundColor);
  ALSetConsoleColors(AForegroundColor, LBackgroundColor);
  System.Writeln(AStr);
  ALSetConsoleColors(LForegroundColor, LBackgroundColor);
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Procedure ALWriteLN(const AStr: AnsiString; const aForegroundColor: TALConsoleColor; const aBackgroundColor: TALConsoleColor);
var LForegroundColor: TALConsoleColor;
    LBackgroundColor: TALConsoleColor;
begin
  ALGetConsoleColors(LForegroundColor, LBackgroundColor);
  ALSetConsoleColors(AForegroundColor, ABackgroundColor);
  System.Writeln(AStr);
  ALSetConsoleColors(LForegroundColor, LBackgroundColor);
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Procedure ALWriteLN(const AStr: String);
begin
  System.WriteLN(AStr);
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Procedure ALWriteLN(const AStr: String; const aForegroundColor: TALConsoleColor);
var LForegroundColor: TALConsoleColor;
    LBackgroundColor: TALConsoleColor;
begin
  ALGetConsoleColors(LForegroundColor, LBackgroundColor);
  ALSetConsoleColors(AForegroundColor, LBackgroundColor);
  System.Writeln(AStr);
  ALSetConsoleColors(LForegroundColor, LBackgroundColor);
end;
{$ENDIF}

{****************}
{$IFDEF MSWINDOWS}
Procedure ALWriteLN(const AStr: String; const aForegroundColor: TALConsoleColor; const aBackgroundColor: TALConsoleColor);
var LForegroundColor: TALConsoleColor;
    LBackgroundColor: TALConsoleColor;
begin
  ALGetConsoleColors(LForegroundColor, LBackgroundColor);
  ALSetConsoleColors(AForegroundColor, ABackgroundColor);
  System.Writeln(AStr);
  ALSetConsoleColors(LForegroundColor, LBackgroundColor);
end;
{$ENDIF}

{***********************************}
constructor TALRefCountObject.Create;
begin
  inherited;
  FRefCount := 1;
end;

{***********************************}
destructor TALRefCountObject.Destroy;
begin
  {$IF defined(debug)}
  If FRefCount > 0 then
    ALLog('TALRefCountObject.Destroy', 'Reference count is greater than zero', TALLogType.WARN);
  {$ENDIF}
  inherited;
end;

{**********************************************}
function TALRefCountObject.GetRefCount: Integer;
begin
  Result := AtomicCmpExchange(FRefCount, -1{NewValue}, -1{Comparand});
end;

{*************************************************************}
function TALRefCountObject.IncreaseRefCount: TALRefCountObject;
begin
  // When calling IncreaseRefCount, it means that we already have
  // a valid, strong reference to the object.
  AtomicIncrement(FRefCount);
  Result := Self;
end;

{*******************************************}
procedure TALRefCountObject.DecreaseRefCount;
begin
  if AtomicDecrement(FRefCount) = 0 then begin
    var LSelf := Self;
    ALFreeAndNil(LSelf, True{ADelayed});
  end;
end;

{***********************************}
{$IF CompilerVersion >= 34} // sydney
Procedure ALFreeAndNil(const [ref] Obj: TObject; const ADelayed: boolean = false);
{$ELSE}
Procedure ALFreeAndNil(var Obj; const ADelayed: boolean = false);
{$ENDIF}
var Temp: TObject;
begin
  {$IF CompilerVersion >= 34} // sydney
  Temp := Obj;
  if Temp = nil then exit;
  TObject(Pointer(@Obj)^) := nil;
  {$ELSE}
  Temp := TObject(Obj);
  if Temp = nil then exit;
  TObject(Obj) := nil;
  {$ENDIF}
  if ADelayed and assigned(ALCustomDelayedFreeObjectProc) then ALCustomDelayedFreeObjectProc(Temp)
  else begin
    {$IF defined(AUTOREFCOUNT)}
    //AUTOREFCOUNT was removed in 10.4 (sydney) so the
    //code below is for version < than 10.4
    if AtomicCmpExchange(temp.refcount{Target}, 0{NewValue}, 0{Compareand}) = 1 then begin // it's seam it's not an atomic operation (http://stackoverflow.com/questions/39987850/is-reading-writing-an-integer-4-bytes-atomic-on-ios-android-like-on-win32-win6)
      Temp.Free;
      Temp := nil;
    end
    else begin
      Temp.DisposeOf; // TComponent Free Notification mechanism notifies registered components that particular
                      // component instance is being freed. Notified components can handle that notification inside
                      // virtual Notification method and make sure that they clear all references they may hold on
                      // component being destroyed.
                      //
                      // Free Notification mechanism is being triggered in TComponent destructor and without DisposeOf
                      // and direct execution of destructor, two components could hold strong references to each
                      // other keeping themselves alive during whole application lifetime.
      Temp := nil;
    end;
    {$ELSE}
    Temp.Free;
    Temp := nil;
    {$ENDIF}
  end;
end;


initialization
  {$IF defined(DEBUG)}
  ALLog('Alcinoe.Common','initialization');
  {$ENDIF}
  {$IF defined(MSWindows)}
  ALPerformanceFrequency := -1;
  {$ENDIF}
  {$IF defined(IOS)}
  var M: TMarshaller;
  _LogHandle := os_log_create(M.AsAnsi(NSStrToStr(TNSBundle.OCClass.mainBundle.bundleIdentifier)).ToPointer, 'General');
  _ImageHeader := _dyld_get_image_header(0);
  {$ENDIF}
  _ALLogHistory := TList<_TALLogItem>.Create;

finalization
  {$IF defined(DEBUG)}
  ALLog('Alcinoe.Common','finalization');
  {$ENDIF}
  ALFreeAndNil(_ALLogHistory);
  ALFreeAndNil(ALLogStream);
  {$IF defined(MSWINDOWS)}
  if ALRunningMutex <> 0 then
    CloseHandle(ALRunningMutex);
  {$ENDIF}
  {$IF defined(IOS)}
  os_release(_LogHandle);
  {$ENDIF}

end.