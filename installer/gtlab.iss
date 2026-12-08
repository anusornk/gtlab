; Inno Setup script for GTLab (built by GitHub Actions, see .github/workflows/build-windows.yml)
#ifndef AppVersion
  #define AppVersion "0.3.1"
#endif

[Setup]
AppId={{6F3C1B52-8D1A-4C77-9B54-2E0A7C5D1A01}
AppName=GTLab
AppVersion={#AppVersion}
AppPublisher=Asst. Prof. Anusorn Koedsri
AppComments=Generalizability Theory toolkit and Shiny application in R - GNU GPL v3 or later; please cite
DefaultDirName={localappdata}\Programs\GTLab
DefaultGroupName=GTLab
DisableProgramGroupPage=yes
PrivilegesRequired=lowest
OutputDir=..\dist
OutputBaseFilename=GTLab-Setup
Compression=lzma2/max
SolidCompression=yes
WizardStyle=modern
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
UninstallDisplayName=GTLab
LicenseFile=..\LICENSE.txt

[Tasks]
Name: "desktopicon"; Description: "Create a &desktop shortcut"; GroupDescription: "Shortcuts:"

[Files]
Source: "..\build\app\*"; DestDir: "{app}"; Flags: recursesubdirs createallsubdirs ignoreversion
Source: "..\build\R\*"; DestDir: "{app}\R"; Flags: recursesubdirs createallsubdirs ignoreversion
Source: "GTLab-Launch.bat"; DestDir: "{app}"; Flags: ignoreversion

[Icons]
Name: "{autoprograms}\GTLab"; Filename: "{app}\GTLab-Launch.bat"; WorkingDir: "{app}"; Flags: runminimized
Name: "{autodesktop}\GTLab"; Filename: "{app}\GTLab-Launch.bat"; WorkingDir: "{app}"; Flags: runminimized; Tasks: desktopicon

[Run]
Filename: "{app}\GTLab-Launch.bat"; WorkingDir: "{app}"; Description: "Start GTLab now"; Flags: postinstall nowait skipifsilent runminimized
