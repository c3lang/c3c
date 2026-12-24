Unicode true
SetCompressor lzma
RequestExecutionLevel user

!include "MUI2.nsh"

Name "C3 Compiler"
!ifndef INSTALLER_NAME
  !define INSTALLER_NAME "c3-setup-default.exe"
!endif

OutFile "${INSTALLER_NAME}"
InstallDir "$LOCALAPPDATA\c3"

!define MUI_ABORTWARNING
!define MUI_ICON "logo.ico"

!define MUI_FINISHPAGE_NOAUTOCLOSE

!insertmacro MUI_PAGE_WELCOME
!insertmacro MUI_PAGE_LICENSE "..\..\LICENSE"
!insertmacro MUI_PAGE_COMPONENTS
!insertmacro MUI_PAGE_DIRECTORY
Page Custom ShowMSVCLicensePage LeaveMSVCLicensePage
!insertmacro MUI_PAGE_INSTFILES
!insertmacro MUI_PAGE_FINISH

!insertmacro MUI_UNPAGE_CONFIRM
!insertmacro MUI_UNPAGE_INSTFILES

!insertmacro MUI_LANGUAGE "English"

!ifndef BUILD_DIR
  !define BUILD_DIR "build"
!endif

Function .onInit
  SetRegView 64
FunctionEnd

Function un.onInit
  SetRegView 64
FunctionEnd

Section "C3 Compiler"
  SectionIn RO
  SetOutPath "$INSTDIR"
  File "..\..\LICENSE"
  File "..\..\README.md"
  File "..\..\releasenotes.md"
  File "..\..\MANUAL.md"
  File "..\..\${BUILD_DIR}\c3c.exe"
  File /nonfatal "..\..\${BUILD_DIR}\c3c.pdb"
  File /nonfatal "..\..\c3ls.exe"

  SetOutPath "$INSTDIR\c3c_rt"
  File /nonfatal /r "..\..\${BUILD_DIR}\c3c_rt\*"

  SetOutPath "$INSTDIR\lib"
  File /r "..\..\lib\*"
  WriteUninstaller "$INSTDIR\Uninstall.exe"
SectionEnd

Section "Add to PATH" SecPath
  DetailPrint "Adding $INSTDIR to PATH..."
  
  EnVar::Check "Path" "$INSTDIR"
  Pop $0
  ${If} $0 != 0
    EnVar::AddValue "Path" "$INSTDIR"
    Pop $0
  ${EndIf}
SectionEnd

; needed by MSVC setup script and page
Var MSVCChoice

Section "Setup MSVC SDK" SecMSVC
  ${If} $MSVCChoice == "0"
    DetailPrint "MSVC License declined. Skipping SDK setup."
    Return
  ${EndIf}
  
  DetailPrint "MSVC License accepted. Fetching SDK..."

  nsExec::Exec '"$INSTDIR\c3c.exe" fetch-sdk windows --accept-license'
  Pop $0
SectionEnd

!include "MSVCLicense.nsh"

Section "Uninstall"
  Delete "$INSTDIR\LICENSE"
  Delete "$INSTDIR\Uninstall.exe"
  Delete "$INSTDIR\c3c.exe"
  Delete "$INSTDIR\c3c.pdb"
  Delete "$INSTDIR\c3ls.exe"
  ; bundled by older installers
  Delete "$INSTDIR\c3fmt.exe"
  Delete "$INSTDIR\README.md"
  Delete "$INSTDIR\releasenotes.md"
  Delete "$INSTDIR\MANUAL.md"
  RMDir /r "$INSTDIR\c3c_rt"
  RMDir /r "$INSTDIR\msvc_sdk"
  RMDir /r "$INSTDIR\lib"

  EnVar::Check "Path" "$INSTDIR"
  Pop $0
  ${If} $0 == 0
    EnVar::DeleteValue "Path" "$INSTDIR"
    Pop $0
  ${EndIf}

  RMDir "$INSTDIR"
SectionEnd
