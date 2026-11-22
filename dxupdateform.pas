{-------------------------------------------------------------------------------

    Copyright 2015-2025 Pavel Duborkin ( mydataexpress@mail.ru )

    Licensed under the Apache License, Version 2.0 (the "License");
    you may not use this file except in compliance with the License.
    You may obtain a copy of the License at

       http://www.apache.org/licenses/LICENSE-2.0

    Unless required by applicable law or agreed to in writing, software
    distributed under the License is distributed on an "AS IS" BASIS,
    WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
    See the License for the specific language governing permissions and
    limitations under the License.

-------------------------------------------------------------------------------}

unit DXUpdateForm;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, ComCtrls,
  StdCtrls, FileUtil, LazUtf8, IniFiles, Translations, LclProc, LclIntf,
  process, Utf8Process, mylogger, dxupdatestrconsts{$IFDEF LINUX}, BaseUnix{$ENDIF};

const
  DataExpressExe = {$ifdef windows}'dataexpress.exe'{$else}'dataexpress'{$endif};

type

  { TDXUpdateFm }

  TDXUpdateFm = class(TForm)
    Image1: TImage;
    ImageList1: TImageList;
    Msg: TLabel;
    Progress: TProgressBar;
    Shape1: TShape;
    Timer: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure TimerTimer(Sender: TObject);
  private
    procedure DoUpdate;
  public
  end;

var
  DXUpdateFm: TDXUpdateFm;
  IsLocalCfg: Boolean;

implementation

uses
  {$ifdef windows}ShellApi, WinDirs, {$endif}LazStringUtils;

{$R *.lfm}

function Translate(Name,Value : AnsiString; Hash : Longint; arg:pointer) : AnsiString;
begin
  case StringCase(Value,['&Retry', 'Abort']) of
   0: Result:=rsRetry;
   1: Result:=rsAbort;
   else Result:='';
  end;
end;

procedure LogString(const S: String);
begin
  MyLog.WriteToFile(S);
end;

function AppPath: String;
begin
  Result := ExtractFilePath(Application.ExeName);
end;

function AppUserCfgPath: String;
begin
  {$ifdef windows}
  Result := IncludeTrailingPathDelimiter(GetWindowsSpecialDir(CSIDL_LOCAL_APPDATA)) +
    'DataExpress' + PathDelim;
  {$else}
  Result := IncludeTrailingPathDelimiter(GetUserDir) + '.dataexpress' + PathDelim;
  {$endif}
end;

function GlobalConfigFileName: String;
begin
  Result := AppPath + 'dataexpress.cfg';
end;

function LocalConfigFileName: String;
begin
  Result := AppUserCfgPath + 'dataexpress.cfg';
end;

function IsLocalUserSettings: Boolean;
begin
  with TIniFile.Create(GlobalConfigFileName) do
  try
    Result := ReadBool('UI', 'LocalUserSettings', False);
  finally
    Free;
  end;
end;

function GetLanguage: String;
var
  FlNm: String;
begin
  if IsLocalCfg and FileExists(LocalConfigFileName) then
    FlNm := LocalConfigFileName
  else
    FlNm := GlobalConfigFileName;
  with TIniFile.Create(FlNm) do
  try
    Result := ReadString('UI', 'Language', 'ru');
  finally
    Free;
  end;
end;

procedure DoTranslate;
var
  lng, S: String;
begin
  lng := GetLanguage;
  S := AppPath + 'languages' + PathDelim + lng + PathDelim + 'dxupdate.' + lng + '.po';
  TranslateUnitResourceStrings('dxupdatestrconsts', S);
  SetResourceStrings(@Translate, nil);
end;

procedure ErrMsg(const Msg: String; E: Exception);
var
  S: String;
begin
  if E <> nil then
    S := Format(rsFullErrMsg, [Msg, E.ClassName, E.Message])
  else
    S := Msg;
  MessageDlg(rsError, S, mtError, [mbOk], 0);
  LogString(S);
end;

function RetryMsg(const Msg: String): Integer;
begin
  Result := MessageDlg(rsError, Msg, mtConfirmation, [mbRetry, mbAbort], 0);
  LogString(Msg);
end;

procedure InfoMsg(const Msg: String);
begin
  MessageDlg(rsWarning, Msg, mtInformation, [mbOk], 0);
  LogString(Msg);
end;

(*procedure ParamsToArray(Params: String; var Arr: TStringArray);
var
  p, Size: Integer;
begin
  Size := 0;
  while Length(Params) > 0 do
  begin
    Trim(Params);
    if Params[1] = '"' then
    begin
      Delete(Params, 1, 1);
      p := Pos('"', Params);
      if p = 0 then Break;
    end
    else
    begin
      p := Pos(' ', Params);
      if p = 0 then p := Length(Params) + 1;
    end;
    SetLength(Arr, Size + 1);
    Arr[Size] := Copy(Params, 1, p - 1);
    Delete(Params, 1, p);
  end;
end;    *)

function RemoveQuotes(const S: String): String;
var
  Len: Integer;
begin
  Len := Length(S);
  if (Copy(S, 1, 1) = '"') and (Copy(S, Len, 1) = '"') then
  	Result := Copy(S, 2, Len - 2)
  else
  	Result := S;
end;

function IsUrl(S: String): Boolean;
begin
  S := Utf8LowerCase(S);
  Result := (Copy(S, 1, 7) = 'http://') or (Copy(S, 1, 8) = 'https://') or
    (Copy(S, 1, 4) = 'www.');
end;

function IsMail(var S: String): Boolean;
begin
  Result := Pos('@', S) > 0;
  if Result and (Pos('mailto:', Utf8LowerCase(S)) = 0) then
    S := 'mailto:' + S;
end;

function ShellExec(const Operation, FileName, Params, WorkDir: String;
  ShowCmd: LongInt): Boolean;
var
  S: String;
begin
  {$ifdef windows}
  Result := ShellExecute(0, PChar(Operation), PChar(Utf8ToWinCP(FileName)),
    PChar(Utf8ToWinCP(Params)), PChar(Utf8ToWinCP(WorkDir)), ShowCmd) > 32;
  {$else}
  S := RemoveQuotes(FileName);
  if IsUrl(S) or IsMail(S) then
    Result := LclIntf.OpenUrl(S)
  else if ExtractFileExt(S) <> '' then
    Result := LclIntf.OpenDocument(S)
  else
  begin
    with TProcessUtf8.Create(nil) do
    try
      InheritHandles := False;
      ShowWindow := TShowWindowOptions(ShowCmd);
      CurrentDirectory := WorkDir;
      ParseCmdLine(FileName + ' ' + Params);
      Execute;
    finally
      Free;
    end;
  end;
  {$endif}
end;

function CheckWriteFile(const FileName: String): Boolean;
begin
  try
    TFileStream.Create(FileName, fmOpenReadWrite + fmShareExclusive).Free;
    Result := True;
  except
    Result := False;
  end;
end;

{ TDXUpdateFm }

procedure TDXUpdateFm.FormShow(Sender: TObject);
begin
  Msg.Caption := rsUpdating;
  Timer.Enabled := True;
end;

procedure TDXUpdateFm.FormCreate(Sender: TObject);
begin
  IsLocalCfg := IsLocalUserSettings;
  if IsLocalCfg then
    MyLog.FileName := AppUserCfgPath + 'logs' + PathDelim + 'dxupdate.log'
  else
    MyLog.FileName := AppPath + 'logs' + PathDelim + 'dxupdate.log';
  MyLog.Enabled := True;
  DoTranslate;
end;

procedure TDXUpdateFm.TimerTimer(Sender: TObject);
begin
  Timer.Enabled := False;
  Progress.Style := pbstMarquee;
  DoUpdate;
end;

procedure TDXUpdateFm.DoUpdate;
var
  TmpDir, S, Dest: String;
  SrcL, DestL: TStringList;
  i: Integer;
begin
  TmpDir := GetTempDir + 'dxupdates.tmp' + PathDelim;
  Application.ProcessMessages;
  SrcL := FindAllFiles(TmpDir, AllFilesMask);
  if SrcL.Count = 0 then
  begin
    SrcL.Free;
    Application.Terminate;
    Exit;
  end;
  Application.ProcessMessages;
  DestL := FindAllFiles(AppPath, AllFilesMask);

  try

  LogString('Begin update');
  LogString('Checking overwrite files');
  // Проверяем возможность перезаписи файлов
  for i := 0 to SrcL.Count - 1 do
  begin
    S := SrcL[i];
    Delete(S, 1, Length(TmpDir));
    S := AppPath + S;
    if DestL.IndexOf(S) >= 0 then
    begin
      while not CheckWriteFile(S) do
        if RetryMsg(Format(rsStartUpdateError, [S])) <> mrRetry then
        begin
          InfoMsg(rsUpdateAbortedUser);
          Exit;
        end;
    end;
  end;
  Application.ProcessMessages;

  try
    for i := 0 to SrcL.Count - 1 do
    begin
      S := SrcL[i];
      Dest := S;
      Delete(Dest, 1, Length(TmpDir));
      Dest := AppPath + Dest;
      LogString('Copying file ' + S + ' to ' + Dest);
      CopyFile(S, Dest, [cffOverwriteFile, cffPreserveTime, cffCreateDestDirectory], True);
      LogString('Copy OK');
      Application.ProcessMessages;
    end;
    if not DeleteDirectory(TmpDir, True) then
      LogString('Cleaning folder ' + TmpDir + ' undone.');
    LogString('Update success');
  except
    on E: Exception do
    begin
      ErrMsg(Format(rsCopyFileError, [S, Dest]), E);
      LogString('Update ended with errors');
    end;
  end;

  {$ifdef linux}
  FpChmod(AppPath + DataExpressExe, &755);
  {$endif}
  ShellExec('open', AppPath + DataExpressExe, '', '', 5);

  finally
    SrcL.Free;
    DestL.Free;
    Application.Terminate;
  end;
end;

end.

