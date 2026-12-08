#ifndef AppVersion
  #error AppVersion doit provenir de PackageContents.xml via Build-Installer.ps1.
#endif

#define BundleName "JHR.Tool2D.bundle"
#define BundleSource "..\dist\" + BundleName
#define BundleTarget "{commonpf64}\Autodesk\ApplicationPlugins\" + BundleName

[Setup]
AppId=JHR.Tool2D
AppName=JHR Tool 2D
AppVersion={#AppVersion}
AppPublisher=JHR
DefaultDirName={#BundleTarget}
DisableDirPage=yes
UsePreviousAppDir=no
DisableProgramGroupPage=yes
DirExistsWarning=no
PrivilegesRequired=admin
ArchitecturesAllowed=x64os
ArchitecturesInstallIn64BitMode=x64os
UninstallDisplayName=JHR Tool 2D pour Autodesk 2027
UninstallFilesDir={commonpf64}\JHR\JHR Tool 2D
CloseApplications=no
RestartApplications=no
WizardStyle=modern
Compression=lzma2
SolidCompression=yes
OutputDir=..\dist
OutputBaseFilename=JHR.Tool2D-{#AppVersion}-Autodesk-2027-x64
VersionInfoVersion={#AppVersion}
#ifdef SignInstaller
SignTool=JHRAuthenticode
SignedUninstaller=yes
#endif

[Languages]
Name: "fr"; MessagesFile: "compiler:Languages\French.isl"
Name: "en"; MessagesFile: "compiler:Default.isl"

[CustomMessages]
fr.AutodeskMissing=Installez d’abord un produit basé sur AutoCAD 2027 avec prise en charge des compléments .NET.
en.AutodeskMissing=Install an AutoCAD 2027-based product that supports .NET add-ins first.
fr.CadRunning=Enregistrez vos dessins, fermez AutoCAD ou Advance Steel ainsi que leurs consoles, puis relancez cette opération.
en.CadRunning=Save your drawings, close AutoCAD or Advance Steel and their consoles, then retry.
fr.CadStateUnknown=Windows ne permet pas de vérifier si AutoCAD ou Advance Steel est en cours d’exécution.
en.CadStateUnknown=Windows could not determine whether AutoCAD or Advance Steel is running.
fr.FixedDestination=L’installation doit utiliser le dossier des compléments Autodesk sous Program Files.
en.FixedDestination=Setup must use the Autodesk plug-ins folder under Program Files.

[Files]
Source: "{#BundleSource}\Contents\*"; DestDir: "{app}\Contents"; Flags: ignoreversion recursesubdirs
Source: "{#BundleSource}\PackageContents.xml"; DestDir: "{app}"; Flags: ignoreversion
Source: "..\LICENSE"; DestDir: "{app}"; Flags: ignoreversion

[Code]
const
  RegistryKey = 'SOFTWARE\Autodesk\AutoCAD\R26.0';

function Autodesk2027Installed: Boolean;
var
  Products: TArrayOfString;
  Index: Integer;
  Location: String;
begin
  Result := False;
  if RegGetSubkeyNames(HKLM64, RegistryKey, Products) then
    for Index := 0 to GetArrayLength(Products) - 1 do
      if RegQueryStringValue(HKLM64, RegistryKey + '\' + Products[Index], 'AcadLocation', Location) then
        if (Location <> '') and FileExists(AddBackslash(Location) + 'acad.exe') then
        begin
          Result := True;
          Exit;
        end;
end;

function CadInUseMessage: String;
var
  Locator, Services, Processes: Variant;
begin
  Result := '';
  try
    Locator := CreateOleObject('WbemScripting.SWbemLocator');
    Services := Locator.ConnectServer('.', 'root\CIMV2');
    Processes := Services.ExecQuery(
      'SELECT Name FROM Win32_Process WHERE Name = ''acad.exe'' OR Name = ''accoreconsole.exe''');
    if Processes.Count > 0 then
      Result := CustomMessage('CadRunning');
  except
    Log(GetExceptionMessage);
    Result := CustomMessage('CadStateUnknown');
  end;
end;

function PrepareToInstall(var NeedsRestart: Boolean): String;
begin
  if CompareText(ExpandConstant('{app}'), ExpandConstant('{#BundleTarget}')) <> 0 then
    Result := CustomMessage('FixedDestination')
  else if not Autodesk2027Installed then
    Result := CustomMessage('AutodeskMissing')
  else
    Result := CadInUseMessage;
end;

function InitializeUninstall: Boolean;
var
  MessageText: String;
begin
  MessageText := CadInUseMessage;
  Result := MessageText = '';
  if not Result then
    SuppressibleMsgBox(MessageText, mbError, MB_OK, IDOK);
end;
