unit ALDUnitXTestWorkerThreadPool;

interface

uses
  System.SysUtils,
  Alcinoe.Common,
  DUnitX.TestFramework;

type
  [TestFixture]
  TALDUnitXTestWorkerThreadPool = class
  private
    FCount: Integer;
    procedure CountIndex(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean);
  public
    [Test] procedure VisitsEveryIndexOnce;
    [Test] procedure HandlesInt64Boundaries;
    [Test] procedure SupportsNestedParallel;
    [Test] procedure PropagatesCallbackFailure;
    [Test] procedure StopsOnCancellation;
    [Test] procedure RejectsNilCallback;
    [Test] procedure PropagatesSubmissionFailure;
  end;

implementation

type
  TRejectingWorkerThreadPool = class(TALWorkerThreadPool)
  public
    procedure Execute(const AProc: TALWorkerThreadExecuteObjProc; const AContext: TObject;
      const APriority: Int64; const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc;
      const AAsync: Boolean = True); override;
  end;

procedure TRejectingWorkerThreadPool.Execute(const AProc: TALWorkerThreadExecuteObjProc; const AContext: TObject;
  const APriority: Int64; const AGetPriorityFunc: TALWorkerThreadGetPriorityFunc; const AAsync: Boolean);
begin
  raise EInvalidOpException.Create('submission failure');
end;

procedure TALDUnitXTestWorkerThreadPool.CountIndex(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean);
begin
  AtomicIncrement(FCount);
end;

procedure TALDUnitXTestWorkerThreadPool.VisitsEveryIndexOnce;
begin
  var LPool := TALWorkerThreadPool.Create(4);
  try
    var LVisits: array[0..255] of Integer;
    FillChar(LVisits, SizeOf(LVisits), 0);
    LPool.Parallel(0, High(LVisits),
      procedure(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean)
      begin
        AtomicIncrement(LVisits[AIndex]);
      end);
    for var I := Low(LVisits) to High(LVisits) do
      Assert.AreEqual(1, LVisits[I]);
    FCount := 0;
    LPool.Parallel(5, 4, CountIndex);
    Assert.AreEqual(0, FCount);
  finally
    LPool.Free;
  end;
end;

procedure TALDUnitXTestWorkerThreadPool.HandlesInt64Boundaries;
begin
  var LPool := TALWorkerThreadPool.Create(4);
  try
    FCount := 0;
    LPool.Parallel(Low(Int64), Low(Int64) + 2, CountIndex);
    Assert.AreEqual(3, FCount);
    FCount := 0;
    LPool.Parallel(High(Int64) - 2, High(Int64), CountIndex);
    Assert.AreEqual(3, FCount);
    FCount := 0;
    LPool.Parallel(-1, 1, CountIndex);
    Assert.AreEqual(3, FCount);
    // Exercise a range whose length cannot be represented as an Int64.
    LPool.Parallel(Low(Int64), High(Int64),
      procedure(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean)
      begin
        AContinue := False;
      end);
  finally
    LPool.Free;
  end;
end;

procedure TALDUnitXTestWorkerThreadPool.SupportsNestedParallel;
begin
  var LPool := TALWorkerThreadPool.Create(1);
  try
    FCount := 0;
    LPool.Parallel(0, 0,
      procedure(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean)
      begin
        LPool.Parallel(0, 2, CountIndex);
      end);
    Assert.AreEqual(3, FCount);
  finally
    LPool.Free;
  end;
end;

procedure TALDUnitXTestWorkerThreadPool.PropagatesCallbackFailure;
begin
  var LPool := TALWorkerThreadPool.Create(4);
  try
    var LRaised := False;
    try
      LPool.Parallel(0, 20,
        procedure(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean)
        begin
          raise EInvalidOpException.Create('parallel failure');
        end);
    except
      on E: EInvalidOpException do begin
        Assert.AreEqual('parallel failure', E.Message);
        LRaised := True;
      end;
    end;
    Assert.IsTrue(LRaised);
    FCount := 0;
    LPool.Parallel(0, 2, CountIndex);
    Assert.AreEqual(3, FCount);
  finally
    LPool.Free;
  end;
end;

procedure TALDUnitXTestWorkerThreadPool.StopsOnCancellation;
begin
  var LPool := TALWorkerThreadPool.Create(1);
  try
    FCount := 0;
    LPool.Parallel(0, 20,
      procedure(const AIndex: Int64; const AContext: TObject; var AContinue: Boolean)
      begin
        AtomicIncrement(FCount);
        AContinue := False;
      end);
    Assert.AreEqual(1, FCount);
  finally
    LPool.Free;
  end;
end;

procedure TALDUnitXTestWorkerThreadPool.RejectsNilCallback;
begin
  var LPool := TALWorkerThreadPool.Create(1);
  try
    var LRaised := False;
    try
      LPool.Parallel(0, 0, TALWorkerThreadParallelRefProc(nil));
    except
      on E: EArgumentNilException do LRaised := True;
    end;
    Assert.IsTrue(LRaised);
  finally
    LPool.Free;
  end;
end;

procedure TALDUnitXTestWorkerThreadPool.PropagatesSubmissionFailure;
begin
  var LPool := TRejectingWorkerThreadPool.Create(4);
  try
    var LRaised := False;
    try
      LPool.Parallel(0, 10, CountIndex);
    except
      on E: EInvalidOpException do begin
        Assert.AreEqual('submission failure', E.Message);
        LRaised := True;
      end;
    end;
    Assert.IsTrue(LRaised);
  finally
    LPool.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TALDUnitXTestWorkerThreadPool);

end.
