program _buildEvents;

{$APPTYPE CONSOLE}

{$R *.res}

uses
  system.sysUtils,
  winapi.windows,
  winapi.shellapi;

begin
  var vBatFile := paramStr(1);
  var vExePath := extractFilePath(paramStr(0));

  case lowerCase(paramStr(1)) = 'debug'    of TRUE: vBatFile := vExePath + '_buildEventsDebug.bat';   end;
  case lowerCase(paramStr(1)) = 'release'  of TRUE: vBatFile := vExePath + '_buildEventsRelease.bat'; end;

//  messageBox(0, pchar(paramStr(1) + ' = ' + vBatFile), 'Caption', MB_OK or MB_ICONINFORMATION);

  shellExecute(0, 'open', 'cmd.exe', PChar('/c ' + vBatFile), NIL, SW_HIDE);
end.
