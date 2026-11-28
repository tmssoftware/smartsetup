unit Deget.CommandLine;

interface

uses
{$IFDEF MSWINDOWS}
  Winapi.Windows,
{$ENDIF}
{$IFDEF POSIX}
  Posix.Base,
  Posix.Fcntl,
{$ENDIF}
  System.SysUtils, Threading, Generics.Defaults, Generics.Collections;

type
  TStringProc = reference to procedure(const S: string);

  TCommandLine = class
  private
    class function InternalExecute(const CommandLine: string; const WorkingDirectory: string;
      CallbackProc: TStringProc; const Env: TArray<string> = nil; IsCanceledFunc: TFunc<Boolean> = nil): Integer;
  public
    class procedure Execute(const CommandLine: string); overload;
    class procedure Execute(const CommandLine: string; const WorkingDirectory: string); overload;
    class procedure Execute(const CommandLine: string; const WorkingDirectory: string; OutputCallback: TStringProc;
      const Env: TArray<string> = nil); overload;
    class function ExecuteEx(const CommandLine: string; const WorkingDirectory: string; OutputCallback: TStringProc;
     const Env: TArray<string> = nil; IsCanceledFunc: TFunc<Boolean> = nil): Integer; overload;
  end;

function ExecuteCommand(const CommandLine, WorkingDirectory: string; var Output: string; const Env: TArray<string> = nil; const ErrorsAreOk: Boolean = false): Boolean; overload;
function ExecuteCommand(const CommandLine, WorkingDirectory: string): Boolean; overload;
function ExecuteCommand(const CommandLine: string): Boolean; overload;

function QuoteCmd(const Command: string): string;

/// <summary>
/// Replaces the userinfo (user:password) of any URL inside s with "***", so it can be safely logged.
/// "git clone https://user:token@host/repo" becomes "git clone https://***@host/repo".
/// </summary>
function RedactUrlCredentials(const s: string): string;

{$IFDEF DEBUG}
procedure DegetCommandLine_TestUrlCredentialRedaction;
{$ENDIF}

implementation

uses
  ULogger, UMultiLogger, UAppTerminated;

function QuoteCmd(const Command: string): string;
begin
  if Command = '' then raise Exception.Create('Error: Empty command to execute.');

  Result := Command;
  if not Result.StartsWith('"') then Result := '"' + Result;
  if not Result.EndsWith('"') then Result := Result + '"';
  if (Result.Length < 2) or Result.Substring(1, Result.Length - 2).Contains('"') then raise Exception.Create('Error: The command ' + Result + ' includes a double quote inside.');
end;

function RedactUrlCredentials(const s: string): string;
const
  SchemeSep = '://';
begin
  Result := s;
  var SchemeIdx := Result.IndexOf(SchemeSep);
  while SchemeIdx >= 0 do
  begin
    var AuthorityStart := SchemeIdx + Length(SchemeSep);
    var AuthorityEnd := AuthorityStart;
    //Apostrophes can be part of credentials, even when URL validation rejects them.
    while (AuthorityEnd < Result.Length)
      and not CharInSet(Result.Chars[AuthorityEnd], ['/', '\', '?', '#', '"', ' ', #9, #10, #13]) do inc(AuthorityEnd);

    //The password might contain an '@', so we use the last one in the authority.
    var AtIdx := AuthorityEnd - 1;
    while (AtIdx >= AuthorityStart) and (Result.Chars[AtIdx] <> '@') do dec(AtIdx);
    if AtIdx >= AuthorityStart then
    begin
      Result := Result.Remove(AuthorityStart, AtIdx - AuthorityStart).Insert(AuthorityStart, '***');
      AuthorityEnd := AuthorityStart + Length('***') + (AuthorityEnd - AtIdx);
    end;

    SchemeIdx := Result.IndexOf(SchemeSep, AuthorityEnd);
  end;
end;

function ExecuteCommand(const CommandLine, WorkingDirectory: string): Boolean;
var
  DummyOutput: string;
begin
  Result := ExecuteCommand(CommandLine, WorkingDirectory, DummyOutput);
end;

function ExecuteCommand(const CommandLine, WorkingDirectory: string; var Output: string; const Env: TArray<string> = nil; const ErrorsAreOk: Boolean = false): Boolean; overload;
var
  LOutput: string;
begin
  Result := false;
  //The command line or its output might include urls with credentials (like https://user:token@host). Don't log those.
  Logger.StartSection(TMessageType.Command, RedactUrlCredentials(CommandLine));
  try
    var ErrorMessage := '';
    Output := '';
    LOutput := '';
    Logger.Trace('Execute command: ' + RedactUrlCredentials(CommandLine));
    Logger.Trace('Working directory: ' + WorkingDirectory);
    try
      TCommandLine.Execute(CommandLine, WorkingDirectory,
        procedure(const S: string)
        begin
          LOutput := LOutput + S;
        end,
        Env
      );
      Result := True;
    except
      on E: Exception do
      begin
        Result := False;
        ErrorMessage := 'Execution failed: ' + E.Message;
      end;
    end;

    Logger.Trace('--- Output start ---');
    Logger.Trace(RedactUrlCredentials(LOutput));
    Logger.Trace('--- Output end ---');
    Output := LOutput;

    if ErrorMessage <> '' then Logger.Trace(RedactUrlCredentials(ErrorMessage));
  finally
    Logger.FinishSection(TMessageType.Command, (not ErrorsAreOk) and (not Result));
  end;

end;

function ExecuteCommand(const CommandLine: string): Boolean;
begin
  Result := ExecuteCommand(CommandLine, '');
end;

{ TCommandLine }

class procedure TCommandLine.Execute(const CommandLine, WorkingDirectory: string; OutputCallback: TStringProc; const Env: TArray<string> = nil);
var
  ExitCode: Integer;
begin
  ExitCode := InternalExecute(CommandLine, WorkingDirectory, OutputCallback, Env);
  if ExitCode <> 0 then
    raise Exception.Create('Could not execute command line. Exit code: ' + IntToStr(ExitCode));
end;

class function TCommandLine.ExecuteEx(const CommandLine, WorkingDirectory: string; OutputCallback: TStringProc;
  const Env: TArray<string> = nil; IsCanceledFunc: TFunc<Boolean> = nil): Integer;
begin
  Result := InternalExecute(CommandLine, WorkingDirectory, OutputCallback, Env, IsCanceledFunc);
end;

class procedure TCommandLine.Execute(const CommandLine: string; const WorkingDirectory: string);
begin
  Execute(CommandLine, WorkingDirectory, nil);
end;

class procedure TCommandLine.Execute(const CommandLine: string);
begin
  Execute(CommandLine, '', nil);
end;

{$IF Defined(MSWINDOWS)}

function GetEnvironment(const Env: TArray<string>): string;
begin
   //Each process has an environment block associated with it. The environment block consists of a null-terminated block of null-terminated strings (meaning there are two null bytes at the end of the block)
   //All strings in the environment block must be sorted alphabetically by name. The sort is case-insensitive, Unicode order, without regard to locale
   Result := '';

   var RemovePath := true;

   var TmpEnv: TList<string> := TList<string>.Create;
   try
     for var item in Env do TmpEnv.Add(item.Trim);

     var HasALLUSERSPROFILE := false;
     var HasAPPDATA := false;
     var HasLOCALAPPDATA := false;
     var HasSYSTEMROOT := false;
     var HasSYSTEMDRIVE := false;
     var HasTEMP := false;
     var HasTMP := false;
     for var e in Env do
     begin
       var idx := e.IndexOf('=');
       if (idx > 0) then
       begin
         var VariableName := e.Substring(0,idx).Trim;
         if (SameText(VariableName, 'ALLUSERSPROFILE')) then HasALLUSERSPROFILE := true;
         if (SameText(VariableName, 'APPDATA')) then HasAPPDATA := true;
         if (SameText(VariableName, 'LOCALAPPDATA')) then HasLOCALAPPDATA := true;
         if (SameText(VariableName, 'SYSTEMROOT')) then HasSYSTEMROOT := true;
         if (SameText(VariableName, 'SYSTEMDRIVE')) then HasSYSTEMDRIVE := true;
         if (SameText(VariableName, 'TEMP')) then HasTEMP := true;
         if (SameText(VariableName, 'TMP')) then HasTMP := true;
         if (SameText(VariableName, 'PATH')) then RemovePath := false; //do not remove it if it was the one we want to set. Used in CE.
       end;

     end;

     if not HasALLUSERSPROFILE then TmpEnv.Add('ALLUSERSPROFILE='  + GetEnvironmentVariable('ALLUSERSPROFILE')); //used for tmp
     if not HasAPPDATA then TmpEnv.Add('APPDATA='  + GetEnvironmentVariable('APPDATA'));
     if not HasLOCALAPPDATA then TmpEnv.Add('LOCALAPPDATA='  + GetEnvironmentVariable('LOCALAPPDATA'));
     if not HasSYSTEMROOT then TmpEnv.Add('SYSTEMROOT='  + GetEnvironmentVariable('SYSTEMROOT'));
     if not HasSYSTEMDRIVE then TmpEnv.Add('SYSTEMDRIVE='  + GetEnvironmentVariable('SYSTEMDRIVE'));
     if not HasTEMP then TmpEnv.Add('TEMP='  + GetEnvironmentVariable('TEMP'));
     if not HasTMP then TmpEnv.Add('TMP='  + GetEnvironmentVariable('TMP'));


     TmpEnv.Sort(TComparer<string>.Construct(
      function(const Left, Right: string): Integer
      begin
        Result := String.Compare(Left, Right, true, TLanguages.GetLocaleIDFromLocaleName('Unicode'));
      end)
     );

     Result := '';
     for var EnvStr in TmpEnv do
     begin
       if EnvStr = '' then continue;
       if RemovePath and EnvStr.StartsWith('PATH', true) then continue;

       Result := Result + EnvStr + #0;
     end;
   finally
     TmpEnv.Free;
   end;

   Result := Result + #0;
end;

function SetKillOnJobClose(const Job: THandle; const Value: Boolean): Boolean;
var
  Info: TJobObjectExtendedLimitInformation;
begin
  FillChar(Info, SizeOf(Info), 0);
  //This sets all the limits, so keep BREAKAWAY_OK in both cases.
  //BREAKAWAY_OK: a process that asks for CREATE_BREAKAWAY_FROM_JOB gets it, as it did before we used a job.
  //Without it, that CreateProcess fails with access denied. Children that don't ask stay in the job.
  Info.BasicLimitInformation.LimitFlags := JOB_OBJECT_LIMIT_BREAKAWAY_OK;
  if Value then Info.BasicLimitInformation.LimitFlags := Info.BasicLimitInformation.LimitFlags or JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
  Result := SetInformationJobObject(Job, JobObjectExtendedLimitInformation, @Info, SizeOf(Info));
end;

function CreateKillOnCloseJob: THandle;
begin
  Result := CreateJobObject(nil, nil);
  if (Result <> 0) and not SetKillOnJobClose(Result, true) then
  begin
    CloseHandle(Result);
    Result := 0;
  end;
end;

type
  TStartupInfoExW = record
    StartupInfo: TStartupInfoW;
    lpAttributeList: Pointer;
  end;

const
  PROC_THREAD_ATTRIBUTE_HANDLE_LIST = $00020002;

//Own declarations: Winapi.Windows doesn't declare STARTUPINFOEX, and its UpdateProcThreadAttribute takes lpReturnSize as var, while it must be nil.
function InitProcThreadAttributeList(lpAttributeList: Pointer; dwAttributeCount, dwFlags: DWORD; var lpSize: NativeUInt): BOOL;
  stdcall; external kernel32 name 'InitializeProcThreadAttributeList';
function UpdateProcThreadAttr(lpAttributeList: Pointer; dwFlags: DWORD; Attribute: NativeUInt; lpValue: Pointer;
  cbSize: NativeUInt; lpPreviousValue: Pointer; lpReturnSize: Pointer): BOOL;
  stdcall; external kernel32 name 'UpdateProcThreadAttribute';
procedure DeleteProcThreadAttrList(lpAttributeList: Pointer);
  stdcall; external kernel32 name 'DeleteProcThreadAttributeList';

function IsInheritableHandle(const H: THandle): Boolean;
var
  Flags: DWORD;
begin
  Result := (H <> 0) and (H <> INVALID_HANDLE_VALUE) and GetHandleInformation(H, Flags) and (Flags and HANDLE_FLAG_INHERIT <> 0);
end;

function KillProcessTree(const Job, Process: THandle): Boolean;
begin
  Result := (Job <> 0) and TerminateJobObject(Job, ERROR_CANCELLED);
  if not Result then Result := TerminateProcess(Process, ERROR_CANCELLED);
end;

class function TCommandLine.InternalExecute(const CommandLine: string;
  const WorkingDirectory: string; CallbackProc: TStringProc; const Env: TArray<string> = nil; IsCanceledFunc: TFunc<Boolean> = nil): Integer;
var
  SA: TSecurityAttributes;
  SIEx: TStartupInfoExW;
  InheritedHandles: array[0..1] of THandle;
  InheritedHandleCount: Integer;
  AttrList: TBytes;
  AttrListSize: NativeUInt;
  AttrListInitialized: Boolean;
  PI: TProcessInformation;
  StdOutPipeRead, StdOutPipeWrite: THandle;
  Handle: Boolean;
  ExitCode: Cardinal;
  LocalCommandLine: string;
  LocalWorkingDir: PChar;
  Environment: string;
  PEnvironment: PChar;
  Job: THandle;
  Canceled, FinishedNormally: Boolean;
  DrainDeadline: UInt64;

  //Read one chunk so continuous output cannot prevent cancellation checks.
  function PumpOutput: Boolean;
  var
    Buffer: array[0..4095] of AnsiChar;
    BytesRead, TotalBytesAvail: Cardinal;
  begin
    Result := false;
    if not PeekNamedPipe(StdOutPipeRead, nil, 0, nil, @TotalBytesAvail, nil) then exit;
    if TotalBytesAvail = 0 then exit;
    if not ReadFile(StdOutPipeRead, Buffer, SizeOf(Buffer) - 1, BytesRead, nil) then exit;
    if BytesRead = 0 then exit;
    if Assigned(CallbackProc) then
    begin
      Buffer[BytesRead] := #0;
      OemToCharBuffA(Buffer, Buffer, BytesRead);
      CallbackProc(String(Buffer));
    end;
    Result := true;
  end;

begin
   if Env <> nil then
   begin
     Environment := GetEnvironment(Env);
	 //Might be enabled in debug cases. It can contain some confidential info, so we won't have it by default.
     //Logger.Trace('Environment Variables: ');
     //Logger.Trace(Environment.Replace(#0, #10));
   end else
   begin
     Environment := '';
   end;
   if Environment <> '' then PEnvironment := PChar(Environment) else PEnvironment := nil;


  LocalCommandLine := CommandLine;
  UniqueString(LocalCommandLine);
  if WorkingDirectory <> '' then
    LocalWorkingDir := PChar(WorkingDirectory)
  else
    LocalWorkingDir := nil;
  SA.nLength := SizeOf(SA);
  SA.bInheritHandle := True;
  SA.lpSecurityDescriptor := nil;
  if not CreatePipe(StdOutPipeRead, StdOutPipeWrite, @SA, 0) then
    RaiseLastOSError;
  AttrListInitialized := false;
  try
    //Our end of the pipe must never reach a child.
    SetHandleInformation(StdOutPipeRead, HANDLE_FLAG_INHERIT, 0);

    FillChar(SIEx, SizeOf(SIEx), 0);
    FillChar(PI, SizeOf(PI), 0);

    SIEx.StartupInfo.cb := SizeOf(SIEx);
    SIEx.StartupInfo.dwFlags := STARTF_USESHOWWINDOW or STARTF_USESTDHANDLES;
    SIEx.StartupInfo.wShowWindow := SW_HIDE;
    SIEx.StartupInfo.hStdInput := GetStdHandle(STD_INPUT_HANDLE); // don't redirect stdin
    SIEx.StartupInfo.hStdOutput := StdOutPipeWrite;
    SIEx.StartupInfo.hStdError := StdOutPipeWrite;

    //Only let the child inherit the handles it needs, not every inheritable handle we have.
    //Otherwise it gets our own stdout/stderr too (e.g. the pipe of PowerShell in "$result = tms install"), and if it
    //starts a process that stays running (like the adb server started by bds), that process keeps the pipe open and
    //the caller waits forever for it to close, even after we exited.
    //A non inheritable stdin wasn't passed before either: the child got a handle value that was invalid for it.
    //A console stdin is never in the list: the child gets the console anyway, and Windows 7 uses pseudo-handles
    //for consoles, which it rejects in the list with ERROR_INVALID_PARAMETER.
    InheritedHandles[0] := StdOutPipeWrite;
    InheritedHandleCount := 1;
    if IsInheritableHandle(SIEx.StartupInfo.hStdInput) and (GetFileType(SIEx.StartupInfo.hStdInput) <> FILE_TYPE_CHAR) then
    begin
      InheritedHandles[1] := SIEx.StartupInfo.hStdInput;
      InheritedHandleCount := 2;
    end;

    AttrListSize := 0;
    //Asking for the size fails with ERROR_INSUFFICIENT_BUFFER. Any other failure is a real error.
    if not InitProcThreadAttributeList(nil, 1, 0, AttrListSize) and (GetLastError <> ERROR_INSUFFICIENT_BUFFER) then
      RaiseLastOSError;
    if AttrListSize = 0 then
      raise Exception.Create('Could not get the size of the process attribute list.');
    SetLength(AttrList, AttrListSize);
    if not InitProcThreadAttributeList(@AttrList[0], 1, 0, AttrListSize) then
      RaiseLastOSError;
    AttrListInitialized := true;
    if not UpdateProcThreadAttr(@AttrList[0], 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST, @InheritedHandles[0],
      InheritedHandleCount * SizeOf(THandle), nil, nil) then
      RaiseLastOSError;
    SIEx.lpAttributeList := @AttrList[0];

    //Everything the child launches goes into this job, so a cancel can kill the whole tree and not only the direct child.
    //If we die without cleaning up, closing the job kills the tree too.
    Job := CreateKillOnCloseJob;
    FinishedNormally := false;
    try
      //No CREATE_NEW_PROCESS_GROUP: in the cli, the child gets the user's Ctrl-C too, and can start stopping by itself before we kill it.
      //CREATE_SUSPENDED: the child can't launch anything before it is in the job.
      Handle := CreateProcess(nil, PChar(LocalCommandLine), nil, nil, True,
        NORMAL_PRIORITY_CLASS or CREATE_UNICODE_ENVIRONMENT or CREATE_SUSPENDED or EXTENDED_STARTUPINFO_PRESENT,
        PEnvironment, PChar(LocalWorkingDir), SIEx.StartupInfo, PI);
      CloseHandle(StdOutPipeWrite);
      StdOutPipeWrite := 0;
      if not Handle then
        RaiseLastOSError;

      try
        if (Job <> 0) and not AssignProcessToJobObject(Job, PI.hProcess) then
        begin
          //Can happen on Windows 7 if we are already inside a job. We can still kill the direct child.
          CloseHandle(Job);
          Job := 0;
        end;
        ResumeThread(PI.hThread);

        repeat
          Canceled := AppIsTerminated or (Assigned(IsCanceledFunc) and IsCanceledFunc());
          if Canceled then break;
          if not PumpOutput then
            if WaitForSingleObject(PI.hProcess, 50) = WAIT_OBJECT_0 then break;
        until false;

        //Kill the whole tree, not only the direct child. If even that fails, don't wait for a process that may never exit.
        if Canceled and KillProcessTree(Job, PI.hProcess) then
          WaitForSingleObject(PI.hProcess, 5000);

        //Before draining: if the output callback raises, we still keep what the child detached on purpose.
        FinishedNormally := not Canceled;
        //The child already exited, so what is left is at most a pipe buffer. Bound it anyway: a grandchild that inherited
        //the pipe (and that we keep alive on a normal finish) could keep writing forever.
        DrainDeadline := GetTickCount64 + 2000;
        while (GetTickCount64 < DrainDeadline) and PumpOutput do
          if not Canceled and (AppIsTerminated or (Assigned(IsCanceledFunc) and IsCanceledFunc())) then break;

        GetExitCodeProcess(PI.hProcess, ExitCode);
        //The child might have exited with 0 just before we killed it. Not 0, or a canceled run reads as a success.
        if Canceled and (ExitCode = 0) then ExitCode := ERROR_CANCELLED;
        if Canceled and Assigned(CallBackProc) then CallBackProc(#10 + #10 + '**CANCELED**');
        {$R-}
        Result := ExitCode;
        {$R+}
        CheckAppTerminated;
      finally
        CloseHandle(PI.hThread);
        CloseHandle(PI.hProcess);
      end;
    finally
      if Job <> 0 then
      begin
        //After a normal run, keep anything the child detached on purpose (like git's background gc), same as before we used a job.
        //Canceled or failed: closing the job kills whatever is still running in it.
        if FinishedNormally then SetKillOnJobClose(Job, false);
        CloseHandle(Job);
      end;
    end;
  finally
    if AttrListInitialized then DeleteProcThreadAttrList(@AttrList[0]);
    if StdOutPipeWrite <> 0 then CloseHandle(StdOutPipeWrite); //only if we failed before CreateProcess.
    CloseHandle(StdOutPipeRead);
  end;
end;
{$ELSEIF Defined(POSIX)}
// Adapted from https://stackoverflow.com/questions/43020737/delphi-capture-osx-console-output
type
  PIOFile = Pointer;

//Create a new stream connected to a pipe running the given command.
function popen(const Command: PAnsiChar; Modes: PAnsiChar): PIOFile; cdecl; external libc name _PU + 'popen';

//Close a stream opened by popen and return the status of its child.
function pclose(Stream: PIOFile): Integer; cdecl; external libc name _PU + 'pclose';

//Return the EOF indicator for STREAM.
function feof(Stream: PIOFile): Integer; cdecl; external libc name _PU + 'feof';

//Read chunks of generic data from STREAM.
function fread(Ptr: Pointer; Size: LongWord; N: LongWord;
  Stream: PIOFile): LongWord; cdecl; external libc name _PU + 'fread';

//Wait for a child to die.  When one does, put its status in *STAT_LOC
//and return its process ID.  For errors, return (pid_t) -1.
function wait(__stat_loc: PInteger): Integer; cdecl;
  external libc name _PU + 'wait';

class function TCommandLine.InternalExecute(const CommandLine: string;
  const WorkingDirectory: string; CallbackProc: TStringProc; const Env: TArray<string> = nil;
  IsCanceledFunc: TFunc<Boolean> = nil): Integer;

var
  Output: PIOFile;
  Buffer: TBytes;
  BytesRead: Integer;
const
  BufferSize: Integer = 1024;
begin
  Buffer := nil;
  SetLength(Buffer, BufferSize + 1);
  var FullCommandLine := CommandLine;
  if WorkingDirectory <> '' then FullCommandLine := 'cd "' + WorkingDirectory + '";' + FullCommandLine;
  
  Output := popen(PAnsiChar(Ansistring(FullCommandLine)), 'r');
  if Assigned(Output) then
  begin
    try
      while feof(Output) = 0 do
      begin
        BytesRead := fread(Buffer, 1, BufferSize, Output);
        CallbackProc(TEncoding.UTF8.GetString(Buffer, 0, BytesRead));
      end;
    finally
      //see https://man7.org/linux/man-pages/man3/popen.3.html
      Result := pclose(output);
      wait(nil);
    end;
  end
  else Result := -1
end;
{$ELSE}
begin
  raise Exception.Create('Command line execution not implemented in this platform.');
end;
{$IFEND}

{$IFDEF DEBUG}
procedure DegetCommandLine_TestUrlCredentialRedaction;
  procedure Check(const Input, Expected: string);
  begin
    if RedactUrlCredentials(Input) <> Expected then
      raise Exception.Create('URL credential redaction test failed. Expected "' + Expected + '" but got "' + RedactUrlCredentials(Input) + '"');
  end;
begin
  Check('https://user:pa''ss@host/repo', 'https://***@host/repo');
  Check('Invalid URL: "https://us''er:pa''ss@host/repo"', 'Invalid URL: "https://***@host/repo"');
  Check('''https://user:pa''ss@host/repo''', '''https://***@host/repo''');
  Check('https://user:pa''ss@word@host/repo', 'https://***@host/repo');
  Check('https://user:token@one/repo file://user:pa''ss@two/repo',
    'https://***@one/repo file://***@two/repo');
  Check('https://host/pa''th@name', 'https://host/pa''th@name');
end;
{$ENDIF}
end.

