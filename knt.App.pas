unit knt.App;

(****** LICENSE INFORMATION **************************************************

 - This Source Code Form is subject to the terms of the Mozilla Public
 - License, v. 2.0. If a copy of the MPL was not distributed with this
 - file, You can obtain one at http://mozilla.org/MPL/2.0/.

------------------------------------------------------------------------------
 (c) 2000-2005 Marek Jedlinski <marek@tranglos.com> (Poland)
 (c) 2007-2026 Daniel Prado Velasco <dprado.keynote@gmail.com> (Spain) [^]

 [^]: Changes since v. 1.7.0. Fore more information, please see 'README.md'
     and 'doc/README_SourceCode.txt' in https://github.com/dpradov/keynote-nf

 *****************************************************************************)


interface
uses
   Winapi.Windows,
   Winapi.Messages,
   Winapi.ShellAPI,
   Winapi.RichEdit,
   System.Classes,
   System.SysUtils,
   System.StrUtils,
   System.AnsiStrings,
   System.IniFiles,
   System.IOUtils,
   Vcl.Clipbrd,
   Vcl.Graphics,
   Vcl.FileCtrl,
   Vcl.Controls,
   Vcl.ComCtrls,
   Vcl.Forms,
   Vcl.Dialogs,
   Vcl.ExtCtrls,

   VirtualTrees,

   gf_misc,
   gf_miscvcl,
   kn_ImagesMng,
   kn_AlertMng,
   kn_global,
   kn_info,
   kn_const,
   kn_cmd,
   kn_KntFile,
   kn_KntFolder,
   knt.model.note,
   kn_EditorUtils,
   knt.ui.editor,
   knt.ui.tree,
   kn_Main
   ;

type
   TKeyboardState = record     //==================== KEYBOARD / HOTKEY
      HotKeySuccess : boolean;        // if true, we registered the hotkey successully, so we will remember to unregister it when we shut down
      OtherCommandsKeys: TList;       // List of TKeyOtherCommandItem
      LastRTFKey : TKeyCode;
      RxRTFKeyProcessed : boolean;    // for TAB handling; some tabs are eaten by TRichEdit, others must not be
      RTFUpdating : boolean;          // TRUE while in RxRTFSelectionChange; some things cannot be done during that time
   end;
   TTagsState = (tsHidden, tsPendingUpdate, tsVisible);

   TNNodeSelectedEvent = procedure(NNode: TNoteNode) of object;
   TFolderSelectedEvent = procedure(Folder: TKntFolder) of object;

   TKntRichEditList =  TSimpleObjList<TKntRichEdit>;


   TKntApp = class
   private class var
      fInstance: TKntApp;   // For Singleton pattern

   public class var
      Kbd: TKeyboardState;

      //================================================== OPTIONS
      { These options are seperate from KeyOptions, because then may also be set via commandline. Basically, the logic is:
        opt_XXX := ( commandline_argument_XXX OR inifile_options_XXX );
      }
      opt_Minimize : boolean; // minimize on startup
      //opt_Setup : boolean; // run setup (OBSOLETE, unused)
      opt_Debug : boolean; // debug info
      opt_NoRegistry : boolean; // use .MRU file instead, do not use registry
      opt_NoReadOpt : boolean; // do not read config files (if TRUE, then opt_NoSaveOpt is also set to TRUE)
      opt_NoSaveOpt : boolean; // do not save config files
      opt_NoDefaults : boolean; // do not load .DEF file (editor and tree defaults)
      opt_RegExt : boolean; // register .KNT and .KNE extensions
      opt_SaveDefaultIcons : boolean; // save default tab icons to file
      opt_NoUserIcons : boolean; // do not use custom .ICN file
      opt_SaveToolbars : boolean; // save default toolbar state (debug)
      opt_SaveMenus : boolean; // save menu item information
      opt_DoNotDisturb : boolean; // Ignore for purposes of "SingleInstance"
      opt_Title: string; // Title to use in main window (mainly for its use with kntLauncher)
      opt_Clean : boolean; // Clean the file, actually looking for invalid hyperlinks (see issue #59: http://code.google.com/p/keynote-nf/issues/detail?id=59
      opt_ConvKNTLinks: boolean;  // Convert Knt Links to the new format (using GID)
      opt_ConvLinksForColor: boolean;  // Convert links to allow for proper text color management (see issue #923)

      ShowingImageOnTrack: boolean;

   private
      fNNodeSelected:   TNNodeSelectedEvent;
      fFolderSelected: TFolderSelectedEvent;
      fAvailableEditors: TKntRichEditList;

      fVirtualUnEncryptWarningDone: boolean;
      fUI_RTL: boolean;
      fTagsState: TTagsState;

      FLockStream: TStream;                      // for locking of main (.knt) file
      FLckStream: TStream;                       // for locking of .lck file
      FActiveFileEditedByOtherUser: boolean;

      FInmersiveMode: boolean;

      constructor Create;
      procedure Initialize;

   protected
      procedure EditorSelected (Editor: TKntRichEdit; Focused: boolean); overload;
      procedure FolderSelected(Folder: TKntFolder; PrevFolder: TKntFolder);
      procedure NNodeSelected(NNode: TNoteNode);
      procedure MarkNEntryAsModified (NEntry: TNoteEntry; Note: TNote; Folder: TKntFolder);
      procedure NEntryModified_NecessaryActions(NEntry: TNoteEntry; Note: TNote; Editor: TKntRichEdit = nil; ReloadOtherEditors: boolean = True);

      procedure ShowWordCountInfoInStatusBar(const str: string);
      function GetWordCountInfoInStatusBar: string;

   public
      class function GetInstance: TKntApp; static;

      class procedure FileSetModified; inline;

      procedure ApplyBiDiMode;
      procedure ApplyBiDiModeOnForm(Form: TForm);
      property UI_RTL: boolean read fUI_RTL write fUI_RTL;
      property OnNNodeSelected: TNNodeSelectedEvent read FNNodeSelected write FNNodeSelected;
      property OnFolderSelected: TFolderSelectedEvent read FFolderSelected write FFolderSelected;

      procedure AuxEditorFocused(Sender: TObject);
      procedure SetTopMost(hWND: HWND; OnlyWithFloatingEditor: boolean = True);
      procedure HideNestedFloatingEditors;
      procedure EnsureContentEditorUpdated (Editor: TKntRichEdit);
      procedure ModifiedMetadataOfEntry(NEntry: TNoteEntry; Note: TNote; Folder: TKntFolder);

      procedure UpdateEnabledActionsAndRTFState(Editor: TKntRichEdit);

      procedure EditorAvailable (Editor: TKntRichEdit);
      procedure EditorUnavailable (Editor: TKntRichEdit);
      procedure EditorFocused (Editor: TKntRichEdit);
      procedure EditorReloaded (Editor: TKntRichEdit; Focused: boolean);
      procedure EditorSaved (Editor: TKntRichEdit);
      procedure ChangeInEditor (Editor: TKntRichEdit);
      procedure NEntrySelected (Editor: TKntRichEdit; NEntry: TNoteEntry);
      procedure NEntryModified (NEntry: TNoteEntry; Note: TNote; Folder: TKntFolder);         // To inform of a change made from a readonly editor (inserting a marker in a MultiEntry panel)
      procedure DeleteActiveNEntry;
      procedure ActiveNEntryHiddenChanged;
      procedure ReconsiderVisibilityOfEntries(Note: TNote = nil);
      procedure ActiveNEntryReadOnlyChanged;
      procedure ActiveNEntryMain;
      procedure EditorPropertiesModified (Editor: TKntRichEdit);
      procedure SetEditorZoom( ZoomValue : integer; const ZoomString : string; Increment: integer= 0);
      procedure ShowCurrentZoom (Zoom: integer);
      procedure SaveEditorModifiedWithNEntry (NEntry: TNoteEntry);
      procedure ClearFindFilterInAllFolders;

      procedure TreeFocused (Tree: TKntTreeUI);
      procedure NNodeFocused(NNode: TNoteNode);
      procedure FolderDeleted (Folder: TKntFolder; TabIndex: integer);
      procedure FolderPropertiesModified (Folder: TKntFolder);

      property InmersiveMode: boolean read FInmersiveMode write FInmersiveMode;

      procedure FileNew (aFile: TKntFile);
      function  FileOpening (aFile: TKntFile; const FN: string; var OpenReadOnly: boolean): boolean;
      procedure FileOpen (aFile: TKntFile; const FN: string);
      procedure FileClosed (aFile: TKntFile);
      function  LockFile (const FN: string; ReportError: boolean; OfferContinueReadOnly: boolean; var ContinueReadOnly: boolean): boolean;
      procedure ReportLockedFile(const FN: string; OfferContinueReadOnly: boolean; var ContinueReadOnly: boolean; AdditionalMsg: string = ''; OnlyIfFileExists: boolean = false);
      procedure ReleaseLockedFile (FN: string);
      procedure UnlockFileTemporarily (FN: string);
      procedure SaveLockInfo(FN: string);
      function FileIsLockedByOtherUser (FN: string): boolean;
      property LockStream: TStream read FLockStream;
      property LckStream: TStream read FLckStream;
      property ActiveFileEditedByOtherUser: boolean read FActiveFileEditedByOtherUser write FActiveFileEditedByOtherUser;


      procedure ActivateFolder (Folder: TKntFolder); overload;
      procedure ActivateFolder (TabIndex: Integer); overload;

      procedure NoteNameModified(Note: TNote);

      property WordCountInfoInStatusBar: string read GetWordCountInfoInStatusBar write ShowWordCountInfoInStatusBar;
      procedure ShowStatistics;
      procedure ShowTipOfTheDay;

      function CheckActiveEditor: boolean;
      function CheckActiveEditorNotReadOnly(AllowMultiEntries: boolean = false): boolean;

      procedure TagsUpdated;
      property TagsState: TTagsState read fTagsState write fTagsState;

      procedure ShowInfoInStatusBar(const str: string);
      procedure WarnFolderIsReadOnly(Folder: TKntFolder);
      procedure WarnEditorIsReadOnly;
      procedure WarnNoTextSelected;
      procedure WarnEntryIsReadOnly;

      function DoMessageBox(const Str: string; DlgType: TMsgDlgType;
                            const Buttons: TMsgDlgButtons;
                            DefButton: TMsgDlgDefBtn = def1;
                            HelpCtx: Longint = 0; hWnd: HWND= 0): integer;
      function PopUpMessage(const Str: string; const mType: TMsgDlgType;
                            const Buttons: TMsgDlgButtons;
                            const DefButton: TMsgDlgDefBtn = def1;
                            const HelpCtx: integer= 0): word;
      procedure InfoPopup(const aStr: string);
      procedure WarningPopup(const aStr: string);
      procedure ErrorPopup(const aStr: string; const E: Exception = nil); overload;
      procedure ErrorPopup(const E: Exception = nil; const Str: string = ''); overload;
      procedure WarnFunctionNotImplemented(const aStr: string);
      procedure WarnCommandNotImplemented(const aStr: string);

      property Virtual_UnEncrypt_Warning_Done: boolean read fVirtualUnEncryptWarningDone write fVirtualUnEncryptWarningDone;
   end;


  function GetCurrentTreeNode : PVirtualNode;
  function GetTreeUI(TV: TVirtualStringTree): TKntTreeUI;

  procedure Application_Minimize; inline;
  procedure Application_Restore; inline;
  procedure Application_BringToFront; inline;

var
   App: TKntApp;

   ActiveFile   : TKntFile;
   ActiveFolder : TKntFolder;
   ActiveNNode  : TNoteNode;
   ActiveNEntry : TNoteEntry;

   ActiveEditor : TKntRichEdit;
   ActiveTreeUI : TKntTreeUI;

   Form_Main:  TForm_Main;
   ImageMng:   TImageMng;
   AlarmMng:   TAlarmMng;
   ClipCapMng: TClipCapMng;

   ActiveFileIsBusy : boolean;
   AFileIsLoading: boolean;
   HandlingTimerTick: boolean;
   UpdatingTextPlain: boolean;
   CreatingNewEntry: boolean;


   IgnoringEditorChanges: boolean;
   FloatingEditorCannotBeSaved: boolean;
   EditorToBeCheckedForContentUpdate: TKntRichEdit;
   DisableChangedInEmptyPanelAt: TDateTime;
   FrameResizePendingInNoteUI: TObject;  // TKntNoteUI

   ModalFormWithTxtTagsVisible: boolean;
   InformingSomeoneChangedOurFile: boolean;
   IGNORE_TVFocusChanged: boolean;

   //================================================ APPLICATION OPTIONS
   // these are declared in kn_Info.pas
   KeyOptions : TKeyOptions; // general program config
   TabOptions : TTabOptions; // options related to tabs, icons etc
   ClipOptions : TClipOptions; // clipboard capture options
   EditorOptions : TEditorOptions;
   ResPanelOptions : TResPanelOptions;
   KntTreeOptions : TKntTreeOptions;
   FindOptions : TFindOptions;

   //================================================== DEFAULT PROPERTIES
   DefaultEditorProperties : TFolderEditorProperties;
   DefaultTabProperties : TFolderTabProperties;
   DefaultEditorChrome : TChrome;
   DefaultTreeChrome : TChrome;
   DefaultTreeProperties : TFolderTreeProperties;
   DefaultNoteAdvOptions: TNoteAdvancedOptions;

   LongDateToFileSettings: TFormatSettings;


implementation
uses
   GFTipDlg,
   GFLog,
   gf_streams,
   gf_files,
   gf_strings,
   gf_Lang,
   kn_MacroMng,
   kn_VCLControlsMng,
   kn_LinksMng,
   kn_FindReplaceMng,
   kn_NoteFileMng,
   knt.ui.TagMng,
   knt.ui.tagSelector,
   knt.ui.note,
   knt.ui.noteEntries,
   knt.RS;



//---------------------------------------------------------------------------------

// Safe replacements to use with MainFormOnTaskbar := True

{ *1
 It seems that the change needed to solve issue #830 is the cause of this issue #854, besides issue #858
 I have solved issue #858 while maintaining the change necessary to fix issue #830 (Application.MainFormOnTaskbar := True)
 but the impact in other aspects, like this issue #854, are more complex, specially by the influence on other controls like VirtualTreeView and RichText.
 I think I will revert that change in #830. Only when all other issues are identified and solved I will try to reincorporate it.
}

procedure Application_Minimize; inline;
begin
   Application.Minimize;
{ *1
   Form_Main.WindowState := wsMinimized;
   Form_Main.AppMinimize(Form_Main);
}
end;

procedure Application_Restore; inline;
begin
  Application.Restore;
{ *1
  Form_Main.WindowState := wsNormal;
  Form_Main.AppRestore(Form_Main);
}
end;

procedure Application_BringToFront; inline;
begin
  Application.BringToFront;
{ *1
  if Form_Main.WindowState = wsMinimized then
     Form_Main.WindowState := wsNormal;
  SetForegroundWindow(Form_Main.Handle);
}
end;


//---------------------------------------------------------------------------------


constructor TKntApp.Create;
begin
  inherited Create;

  Initialize;
end;

class function TKntApp.GetInstance: TKntApp;
begin
  if (fInstance = nil) then                                // Singleton pattern
     fInstance:= TKntApp.Create;
  result:= fInstance;
end;


procedure TKntApp.Initialize;
begin
   Kbd.RTFUpdating := false;
   ShowingImageOnTrack:= false;
   fUI_RTL:= false;

   opt_Minimize := false;
   //opt_Setup := false;
   opt_Debug := false;
   opt_NoRegistry := false;
   opt_NoReadOpt := false;
   opt_NoSaveOpt := false;
   opt_NoDefaults := false;
   opt_RegExt := false;
   opt_SaveDefaultIcons  := false;
   opt_NoUserIcons := false;
   opt_SaveToolbars := false;
   opt_SaveMenus := false;
   opt_DoNotDisturb:= false;
   opt_Title:= '';
   opt_Clean := false;
   opt_ConvKNTLinks:= false;

   fAvailableEditors:= TKntRichEditList.Create;
   fVirtualUnEncryptWarningDone:= false;

   ActiveFile := nil;
   ActiveEditor := nil;
   ActiveFolder := nil;
   ActiveFileIsBusy := false;
   FLockStream:= nil;
   FLckStream := nil;

   IgnoringEditorChanges:= false;
   HandlingTimerTick:= false;
   UpdatingTextPlain:= false;
   CreatingNewEntry:= false;
   fTagsState:= tsPendingUpdate;
   ModalFormWithTxtTagsVisible:= false;
   InformingSomeoneChangedOurFile:= false;
   EditorToBeCheckedForContentUpdate:= nil;
   DisableChangedInEmptyPanelAt:= 0;
   FrameResizePendingInNoteUI:= nil;
   IGNORE_TVFocusChanged:= false;

   LongDateToFileSettings:= TFormatSettings.Create;
   with LongDateToFileSettings do begin
      DateSeparator := _DATESEPARATOR;
      TimeSeparator := _TIMESEPARATOR;
      ShortDateFormat := _SHORTDATEFMT;
      LongDateFormat := _LONG_DATETIME_TOFILE;    // I don't thik this field is used to parse a string..
      LongTimeFormat := _LONGTIMEFMT;             // Idem..
   end;

end;


procedure TKntApp.ApplyBiDiMode;
var
  BiDi: TBidiMode;
  i: integer;
begin
   if Form_Main = nil then exit;

   BiDi:= bdLeftToRight;
   if fUI_RTL then
      BiDi:= bdRightToLeft;

   if Form_Main.BiDiMode <> BiDi then begin
      Form_Main.BiDiMode:= BiDi;
      Form_Main.Menu_TV.BiDiMode:= BiDi;
      Form_Main.Menu_RTF.BiDiMode:= BiDi;

      if BiDi = bdRightToLeft then
         BiDi:= bdRightToLeftNoAlign;
      Form_Main.Combo_Font.BiDiMode:= BiDi;

      // *1 To ensure icon is shown after changing BiDiMode
      //    TabSheet  (TTab95Sheet) is an old component and has not BiDiMode property..
      if ActiveFile <> nil then
         for i := 0 to ActiveFile.Folders.Count -1 do begin
             ActiveFile.Folders[i].UpdateTabSheet;       // *1
             ActiveFile.Folders[i].TreeUI.ApplyBiDiMode;
         end;
   end;

   if (BiDI = bdLeftToRight) and IsRightToLeftLanguage() then begin  // UserDefaultUILanguage is RTL...
      Form_Main.Combo_ResFind.BiDiMode:= bdRightToLeft;
      Form_Main.Dock_Top.BiDiMode:= bdRightToLeftNoAlign;
      Form_Main.Dock_Bottom.BiDiMode:= bdRightToLeftNoAlign;
      if ActiveFile <> nil then
         for i := 0 to ActiveFile.Folders.Count -1 do
             ActiveFile.Folders[i].TreeUI.ApplyBiDiMode;
   end;

end;

procedure TKntApp.ApplyBiDiModeOnForm(Form: TForm);
begin
  if fUI_RTL = (Form.BiDiMode = bdRightToLeft) then exit;

  if fUI_RTL then begin
     Form.BiDiMode:= bdRightToLeft;
     AdjustRTLControls(Form);
  end
  else
     Form.BiDiMode:= bdLeftToRight;
end;



function TKntApp.CheckActiveEditor: boolean;
begin
    Result:= False;
    if not assigned(ActiveEditor) then begin
       ShowInfoInStatusBar(GetRS(sApp02));
       exit;
    end;

    Result:= True;
end;

function TKntApp.CheckActiveEditorNotReadOnly(AllowMultiEntries: boolean = false): boolean;
begin
    Result:= False;
    if not assigned(ActiveEditor) then begin
       ShowInfoInStatusBar(GetRS(sApp02));
       exit;
    end;

    if ActiveEditor.ReadOnly and not (AllowMultiEntries and ActiveEditor.MultiEntry) then begin
       WarnEditorIsReadOnly;
       exit;
    end;

    Result:= True;
end;

procedure TKntApp.ActivateFolder (TabIndex: integer);
begin
    ActivateFolder (ActiveFile.GetFolderByTabIndex(TabIndex));
end;


procedure TKntApp.ActivateFolder (Folder: TKntFolder);
var
 TabIndex: integer;
 FocusedOk: boolean;
begin
    if not assigned(ActiveFile) then exit;

    with Form_Main do begin
       if not assigned(Folder) then begin
          Folder:= ActiveFile.GetFolderByID(ActiveFile.SavedActiveFolderID);
       end;

       if assigned(Folder) then
          TabIndex:= Folder.TabIndex
       else begin
          TabIndex:= 0;
          Folder:= ActiveFile.GetFolderByTabIndex(TabIndex);
       end;

       if ( Pages.PageCount > TabIndex ) then
          Pages.ActivePage := Pages.Pages[TabIndex];

       if assigned(Folder) then begin
          FocusedOk:= false;
          if not Initializing and  (Folder.FocusMemory <> focNil) then
             try
                if (Folder.FocusMemory = focTree) and not Folder.TreeHidden then
                   Folder.TV.SetFocus
                else
                   Folder.Editor.SetFocus;

                FocusedOk:= true;
             except
                 // On E : Exception do ShowMessage( E.Message );
             end;

          if not FocusedOk or (ActiveFolder <> Folder) then      // (ActiveFolder <> Folder) Puede ocurrir si se ha ejecutado Editor.BeginUpdate ...
             EditorSelected(Folder.Editor, false);

          if not initializing then
             CheckFilterOnTags(True);
       end;
    end;
end;

procedure TKntApp.NoteNameModified(Note: TNote);
var
  i: integer;
  nnf: TNoteNodeInFolder;
  Folder: TKntFolder;
begin
   if ActiveFileIsBusy or AFileIsLoading then exit;

   for i:= 0 to High(Note.NNodes) do begin
       nnf:= Note.NNodes[i];
       Folder:= TKntFolder(nnf.Folder);
       TKntFolder(nnf.Folder).NoteNameModified(nnf.NNode);
   end;

end;


procedure TKntApp.UpdateEnabledActionsAndRTFState(Editor: TKntRichEdit);
var
  Edit_PlainText, Edit_SupportsImages, Edit_SupportsRegImages, Edit_NoteObj, Edit_Enabled: boolean;
  Edit_HasMultipleEntries: boolean;
  Edit_HasAnyEntryNonVisible: boolean;
  Edit_DisplayingAnyHiddenEntry: boolean;

begin
  Edit_HasAnyEntryNonVisible:= false;
  Edit_DisplayingAnyHiddenEntry:= false;

  if (Editor = nil) or not Editor.Enabled then begin
      Edit_PlainText:= true;
      Edit_SupportsImages:= false;
      Edit_SupportsRegImages:= false;
      Edit_NoteObj:= false;
      Edit_Enabled:= false;
      Edit_HasMultipleEntries:= false;
  end
  else begin
      Edit_PlainText:= Editor.PlainText;
      Edit_SupportsImages:= Editor.SupportsImages;
      Edit_SupportsRegImages:= Editor.SupportsRegisteredImages;
      Edit_NoteObj:= (Editor.NNodeObj <> nil);
      Edit_Enabled:= not Editor.ReadOnly;

      Edit_HasMultipleEntries:= Edit_NoteObj and (TNoteNode(Editor.NNodeObj).Note.NumEntries > 1);
      if Edit_NoteObj then begin
         Edit_HasAnyEntryNonVisible:=   (TKntNoteEntriesUI(Editor.NEntriesUIObj)).HasAnyEntryNonVisible;
         Edit_DisplayingAnyHiddenEntry:=(TKntNoteEntriesUI(Editor.NEntriesUIObj)).DisplayingAnyHiddenEntry;
      end;
  end;

  Form_Main.EnableActionsForEditor(not Edit_PlainText, Edit_Enabled);
  Form_Main.EnableActionsForEditor(Edit_NoteObj, Edit_SupportsImages, Edit_SupportsRegImages, Edit_HasMultipleEntries, Edit_HasAnyEntryNonVisible, Edit_DisplayingAnyHiddenEntry);
  Form_Main.RxChangedSelection(Editor, true);
  Form_Main.UpdateWordWrap;
  ClipCapMng.ShowState;
end;


procedure TKntApp.SetTopMost(hWND: HWND; OnlyWithFloatingEditor: boolean = True);
begin
   if IntroducingTagsState = itWithTagSelector then begin
      IgnoreSelectorForTagSubsr := cTagSelector.SelectedTagName;
      cTagSelector.CloseTagSelector(false);
      SetForegroundWindow(hWND);
   end;
   TagMng.CancelTxtTagIntrod;

   if OnlyWithFloatingEditor and ((ActiveFolder = nil) or (ActiveFolder.Editor.FloatingEditor = nil)) then exit;

   SetWindowPos(hWND, HWND_TOPMOST, 0, 0, 0, 0, SWP_NOMOVE or SWP_NOSIZE)
end;

procedure TKntApp.HideNestedFloatingEditors;
begin
  if (ActiveFolder <> nil) and (ActiveFolder.Editor.FloatingEditor <> nil) then
      ActiveFolder.Editor.HideNestedFloatingEditor;
end;


procedure TKntApp.AuxEditorFocused(Sender: TObject);
begin
  EditorFocused(TKntRichEdit(Sender));
end;


procedure TKntApp.EditorFocused (Editor: TKntRichEdit);
begin
   EditorSelected(Editor, true);
   if Form_Main.ShortcutAltDownMenuItem <> nil then
      Form_Main.ShortcutAltDownMenuItem.Enabled:= True;
end;

procedure TKntApp.EditorReloaded (Editor: TKntRichEdit; Focused: boolean);
begin
   if (Editor = nil) then exit;

   EditorSelected(Editor, Focused);     // Focused=False: Will not set ActiveFolder.FocusMemory:= focRTF (but will not set := focTree either)
end;


procedure TKntApp.EditorSelected (Editor: TKntRichEdit; Focused: boolean);
var
   OldNNode: TNoteNode;
   OldFolder: TKntFolder;
begin
    Log_StoreTick('TKntApp.EditorSelected - BEGIN', 4, +1);

    if Focused and ((Editor.NEntryObj <> nil) or (Editor.MultiEntry)) then
       EditorToBeCheckedForContentUpdate:= Editor;

    ActiveEditor:= Editor;

    if assigned(Editor.NNodeObj) then begin
       OldFolder:= ActiveFolder;
       OldNNode:= ActiveNNode;

       ActiveNEntry:= TNoteEntry(Editor.NEntryObj);
       ActiveNNode:= TNoteNode(Editor.NNodeObj);
       ActiveFolder:= TKntFolder(Editor.FolderObj);
       ActiveFile:= TKntFile(Editor.FileObj);
       ActiveTreeUI:= nil;
       if ActiveFolder <> nil then
          ActiveTreeUI:= ActiveFolder.TreeUI;

       if Focused and assigned(ActiveFolder) and assigned(ActiveTreeUI) then begin
          ActiveFolder.FocusMemory:= focRTF;
          if (ActiveTreeUI.TV.SelectedCount <> 1) and (ActiveTreeUI.TV.FocusedNode <> nil) then begin
             ActiveTreeUI.TV.ClearSelection;
             ActiveTreeUI.TV.Selected[ActiveTreeUI.TV.FocusedNode] := True;
          end;
       end;

       if OldFolder <> ActiveFolder then
          FolderSelected(ActiveFolder, OldFolder);
       if OldNNode <> ActiveNNode then
          NNodeSelected(ActiveNNode);
    end;

    if Focused and not Initializing then begin
       UpdateEnabledActionsAndRTFState(Editor);
       ShowCurrentZoom(Editor.GetZoom);
       Editor.UpdateCursorPos;
    end;


{$IFDEF KNT_DEBUG}
{
   var str: string;
   if Editor = nil then
      str:= 'EditorSelected: nil'
   else begin
      str:= Editor.GetTextRange(0,20) + '...';
      if ActiveNNode = nil then
         str:= #13 + '- ActiveNNode: nil '
      else
         str:= #13 + '- ActiveNNode.Note: ' + ActiveNNode.NoteName;

      if ActiveNEntry = nil then
         str:= str + #13 + '- ActiveNEntry: nil '
      else
         str:= str + #13 + '- ActiveNEntry.ID: ' + ActiveNEntry.ID.ToString + ' TextPlain: ' + ActiveNEntry.TextPlain.Substring(0,10) + '...';

      str:= str + #13 + '- EditorSelected: ' + Editor.GetTextRange(0,20) + '...';

   end;
   Form_Main.Res_RTF.Text:= '=========     ' + str + #13#13 + Form_Main.Res_RTF.Text;
}
{$ENDIF}

    Log_StoreTick('TKntApp.EditorSelected - END', 4, -1);
end;

procedure TKntApp.EditorAvailable (Editor: TKntRichEdit);
begin
   if fAvailableEditors.IndexOf(Editor) < 0 then
      fAvailableEditors.Add(Editor);
end;

procedure TKntApp.EditorUnavailable (Editor: TKntRichEdit);
begin
   fAvailableEditors.Remove(Editor);
end;

procedure TKntApp.NEntryModified_NecessaryActions(NEntry: TNoteEntry; Note: TNote; Editor: TKntRichEdit = nil; ReloadOtherEditors: boolean = True);
var
   NNode: TNoteNode;
   E: TKntRichEdit;
   NEntriesUI: TKntNoteEntriesUI;
   i: integer;

   procedure ExecuteOnNEntriesUI(DoFreeCustomizeInfo: boolean);
   var
      i: integer;
   begin
      for i:= 0 to fAvailableEditors.Count-1 do begin
         E:= fAvailableEditors[i];
         if not DoFreeCustomizeInfo and (E = Editor) then continue;
         NNode:= TNoteNode(E.NNodeObj);
         if assigned(NNode) and (NNode.Note = Note) then begin
            NEntriesUI:= TKntNoteEntriesUI(E.NEntriesUIObj);
            if assigned(NEntriesUI) and (NEntriesUI.PanelConfig <> nil) then begin
               if DoFreeCustomizeInfo then begin
                  NEntriesUI.PanelConfig.ClearCustomizeInfo(NEntry);
                  NEntriesUI.CleanCustomizeInfo(NEntry);
               end
               else begin
                  NEntriesUI.SavePositionInPanel;
                  NEntriesUI.SaveCustomizeInfo(NEntriesUI.GetIndexOfSelectedEntry);
                  NEntriesUI.ReloadFromDataModel(false, NEntry, aModified, false);
               end;
            end;
         end;
      end;
   end;

begin

   // Clear any saved filtering information related to the modified entry so that it is recalculated.
   ExecuteOnNEntriesUI(true);    // Some of its PanelConfigs may not have been saved to Folder.NNodesUIConfig yet
   for i := 0 to ActiveFile.Folders.Count -1 do
      ActiveFile.Folders[i].ClearFilterInfo(NEntry);

   if not ReloadOtherEditors then exit;

   ExecuteOnNEntriesUI(false);
end;


procedure TKntApp.EditorSaved (Editor: TKntRichEdit);
var
   NNodeSavedEditor: TNoteNode;
   NoteSavedEditor: TNote;
   NEntrySaved: TNoteEntry;
   NEntriesUI: TKntNoteEntriesUI;
   ReloadOtherEditors: boolean;
begin
   if Editor = nil then exit;

   Log_StoreTick('TKntApp.EditorSaved - BEGIN', 4, +1);

   NNodeSavedEditor:= TNoteNode(Editor.NNodeObj);
   if NNodeSavedEditor = nil then exit;
   NoteSavedEditor:= NNodeSavedEditor.Note;

   NEntriesUI:= TKntNoteEntriesUI(Editor.NEntriesUIObj);
   NEntrySaved:= NEntriesUI.NEntry;
   ReloadOtherEditors:= (NoteSavedEditor.NumNNodes > 1) or NEntriesUI.NoteUI.MultipleVisibleEditors;

   NEntryModified_NecessaryActions(NEntrySaved, NoteSavedEditor, Editor, ReloadOtherEditors);

   Log_StoreTick('TKntApp.EditorSaved - END', 4, -1);
end;


procedure TKntApp.EnsureContentEditorUpdated (Editor: TKntRichEdit);
var
   NNodeSelecEditor, NNode: TNoteNode;
   NoteSelecEditor: TNote;
   E: TKntRichEdit;
   NEntriesUI: TKntNoteEntriesUI;
   i: integer;
begin
   if EditorToBeCheckedForContentUpdate = nil then exit;

   EditorToBeCheckedForContentUpdate:= nil;
   if Editor = nil then exit;

   NNodeSelecEditor:= TNoteNode(Editor.NNodeObj);
   if NNodeSelecEditor = nil then exit;
   NoteSelecEditor:= NNodeSelecEditor.Note;

   NEntriesUI:= TKntNoteEntriesUI(Editor.NEntriesUIObj);
   if not ( (NoteSelecEditor.NumNNodes > 1) or NEntriesUI.NoteUI.MultipleVisibleEditors) then exit;

   Log_StoreTick('TKntApp.EnsureContentEditorUpdated - BEGIN', 4, +1);

   for i:= 0 to fAvailableEditors.Count-1 do begin
      E:= fAvailableEditors[i];
      if (E = Editor) then continue;

      NNode:= TNoteNode(E.NNodeObj);
      if NNode = nil then continue;
      NEntriesUI:= TKntNoteEntriesUI(E.NEntriesUIObj);
      if (NEntriesUI = nil) or (NEntriesUI.PanelConfig = nil) then continue;
      if (NoteSelecEditor = NNode.Note) and E.Modified then begin
         NEntriesUI.SaveToDataModel;
         exit;
      end;
   end;

   Log_StoreTick('TKntApp.EnsureContentEditorUpdated - END', 4, -1);

end;


procedure TKntApp.ModifiedMetadataOfEntry(NEntry: TNoteEntry; Note: TNote; Folder: TKntFolder);
var
   i: integer;
begin
   Log_StoreTick('TKntApp.ModifiedMetadataOfEntry - BEGIN', 4, +1);

   MarkNEntryAsModified(NEntry, Note, Folder);


   for i := 0 to ActiveFile.Folders.Count -1 do
      ActiveFile.Folders[i].NoteUI.ModifiedMetadataOfEntry(NEntry);


   Log_StoreTick('TKntApp.ModifiedMetadataOfEntry - END', 4, -1);
end;

procedure TKntApp.SaveEditorModifiedWithNEntry (NEntry: TNoteEntry);
var
   E: TKntRichEdit;
   NEntriesUI: TKntNoteEntriesUI;
   i: integer;
begin
   for i:= 0 to fAvailableEditors.Count-1 do begin
      E:= fAvailableEditors[i];
      if not E.Modified then continue;
      if TNoteEntry(E.NEntryObj) <> NEntry then continue;

      NEntriesUI:= TKntNoteEntriesUI(E.NEntriesUIObj);
      if (NEntriesUI <> nil) and (NEntriesUI.PanelConfig <> nil) then
         NEntriesUI.SaveToDataModel;
   end;
end;


procedure TKntApp.NNodeFocused(NNode: TNoteNode);
begin
   ActiveNNode:= NNode;
   NNodeSelected(NNode);
end;

procedure TKntApp.NNodeSelected(NNode: TNoteNode);
begin
   if assigned(NNode) then begin
      if ActiveFolder.FocusMemory = focTree then
         Form_Main.ShowNodeChromeState (ActiveFolder.TreeUI);
   end
   else
      UpdateEnabledActionsAndRTFState(TKntRichEdit(nil));

   if assigned(fNNodeSelected) then
      OnNNodeSelected(NNode);
end;


procedure TKntApp.ChangeInEditor (Editor: TKntRichEdit);
var
   NNodeObj, NEntryObj, FolderObj: TObject;

begin
  with Form_Main do begin
     TB_EditUndo.Enabled := Editor.CanUndo;
     TB_EditRedo.Enabled := Editor.CanRedo;
     RTFMUndo.Enabled := TB_EditUndo.Enabled;
  end;

  if CopyFormatMode= cfEnabled then
     EnableCopyFormat(False);

  if not Editor.VinculatedNNode(NNodeObj, NEntryObj, FolderObj) then exit;     // Eg. Scratchpad  (or a floating editor of Scratchpad) (or a 'blank' editor of a panel, with NEntryObj= nil)

  MarkNEntryAsModified (TNoteEntry(NEntryObj), TNoteNode(NNodeObj).Note, TKntFolder(FolderObj));
end;


procedure TKntApp.NEntrySelected (Editor: TKntRichEdit; NEntry: TNoteEntry);
begin
   if (Editor = nil) or (ActiveEditor <> Editor) then exit;

   ActiveNEntry:= NEntry;
   UpdateEnabledActionsAndRTFState(ActiveEditor);

{$IFDEF KNT_DEBUG}
{
   var str: string;

   if ActiveNEntry = nil then
      str:= str + #13 + '- New ActiveNEntry: nil '
   else
      str:= str + #13 + '- New ActiveNEntry.ID: ' + ActiveNEntry.ID.ToString + ' TextPlain: ' + ActiveNEntry.TextPlain.Substring(0,10) + '...';

   Form_Main.Res_RTF.Text:= '-------     ' + str + #13#13 + Form_Main.Res_RTF.Text;
}
{$ENDIF}

end;


procedure TKntApp.NEntryModified (NEntry: TNoteEntry; Note: TNote; Folder: TKntFolder);
begin
   MarkNEntryAsModified(NEntry, Note, Folder);
   NEntryModified_NecessaryActions(NEntry, Note, nil, True);
end;

procedure TKntApp.MarkNEntryAsModified(NEntry: TNoteEntry; Note: TNote; Folder: TKntFolder);
begin
  if ActiveFileIsBusy then exit;

  NEntry.Modified:= true;
  Note.Modified:= true;         // Will also update last modified in note
  Folder.Modified := true;      // => KntFile.Modified := true;
end;


procedure TKntApp.DeleteActiveNEntry;
var
   NEntry: TNoteEntry;
   E: TKntRichEdit;
   NEntriesUI: TKntNoteEntriesUI;
   i: integer;
   wasMain: boolean;

  function CheckEntryHasEncryptedContent: boolean;
  var
    HasEncrypContent: boolean;
  begin
    HasEncrypContent:= NEntry.IsEncrypted;
    if not HasEncrypContent then begin
       if ImageMng.FileContainsEncryptedImages then
          HasEncrypContent:= ImageMng.ContainsEncryptedImages(NEntry);
    end;
    Result:= True;
    if HasEncrypContent then
       if (App.DoMessageBox (GetRS(sEntry03), mtWarning, [mbYes,mbNo]) <> mrYes) then
          Result:= False
       else
          Result:= ActiveFile.CheckAuthorized(false);
  end;


begin
   NEntry:= ActiveNEntry;

   if ActiveNNode.Note.NumEntries = 1 then begin
      if NEntry = nil then begin
         ActiveFolder.NoteUI.LoadFromNNode(ActiveNNode, True, neQueryLayout);
         UpdateEnabledActionsAndRTFState(ActiveEditor);
      end;
      exit;
   end;

   if NEntry = nil then exit;
   if ActiveTreeUI.CheckReadOnly then exit;
   if NEntry.IsReadOnly then begin
      WarnEntryIsReadOnly;
      exit;
   end;
   if not CheckEntryHasEncryptedContent then exit;

   if KntTreeOptions.ConfirmNodeDelete and (App.DoMessageBox(Format(GetRS(sEntry01), [NEntry.GetFirstLinesOfText]), mtWarning, [mbYes,mbNo,mbCancel]) <> mrYes) then exit;

   Log_StoreTick('TKntApp.DeleteNEntry - BEGIN', 4, +1);
   try
     WasMain:= NEntry.IsMain;

     for i:= 0 to fAvailableEditors.Count-1 do begin
        E:= fAvailableEditors[i];
        NEntriesUI:= TKntNoteEntriesUI(E.NEntriesUIObj);
        if (NEntriesUI <> nil) and (NEntriesUI.PanelConfig <> nil) then
           NEntriesUI.NEntryDeleted(NEntry);
     end;

     ActiveNNode.Note.DeleteEntry(ActiveNNode.Note.GetEntryIndex(NEntry));
     ActiveFolder.Modified := true;      // => KntFile.Modified := true;
     if ActiveNNode.Note.NumEntries = 1 then
        ActiveFolder.NoteUI.LoadFromNNode(ActiveNNode, True, neQueryLayout);

     if WasMain then begin
        ActiveFolder.NoteUI.RefreshTags;
        for i := 0 to ActiveFile.Folders.Count -1 do
            ActiveFile.Folders[i].NoteUI.RefreshTags;
     end;

     UpdateEnabledActionsAndRTFState(ActiveEditor);

   except
     on E : Exception do
       App.ErrorPopup(E, GetRS(sEntry04));
   end;
   Log_StoreTick('TKntApp.DeleteNEntry - END', 4, -1);

end;


procedure TKntApp.ActiveNEntryHiddenChanged;
var
   E: TKntRichEdit;
   Note: TNote;
   NEntry: TNoteEntry;
   NEntriesUI: TKntNoteEntriesUI;
   i: integer;
   CreatedBeforeIt: string;
   CreatedBefore: TDateTime;
   ToIsHidden: boolean;
   AlsoToCreatedBeforeIt: boolean;

begin
   NEntry:= ActiveNEntry;
   Note:= ActiveNNode.Note;

   AlsoToCreatedBeforeIt:= CtrlDown;             // Ctrl : Apply to selected entry and to all created before it

   if AlsoToCreatedBeforeIt then begin
      CreatedBeforeIt:= GetRS(sEntry08);
      CreatedBefore:= NEntry.Created;
   end;

   ToIsHidden:= not NEntry.IsHidden;
   if ToIsHidden then
     if App.DoMessageBox(Format(GetRS(sEntry05), [CreatedBeforeIt, NEntry.GetFirstLinesOfText]), mtConfirmation, [mbYes,mbNo,mbCancel]) <> mrYes then exit;

   Log_StoreTick('TKntApp.ActiveNEntryHiddenChanged - BEGIN', 4, +1);
   try

     if AlsoToCreatedBeforeIt then begin
        for i:= Note.NumEntries-1 downto 0 do begin
            if (Note.Entries[i].Created <= CreatedBefore) then
                Note.Entries[i].IsHidden:= ToIsHidden;
        end;
        NEntry:= nil;
     end
     else
        NEntry.IsHidden:= ToIsHidden;

     Note.SetModified;
     ActiveFolder.Modified:= True;
     UpdateEnabledActionsAndRTFState(ActiveEditor);

     for i:= 0 to fAvailableEditors.Count-1 do begin
        E:= fAvailableEditors[i];
        NEntriesUI:= TKntNoteEntriesUI(E.NEntriesUIObj);
        if (NEntriesUI <> nil) and (NEntriesUI.PanelConfig <> nil) then begin
           NEntriesUI.NEntryHidden(NEntry, ToIsHidden, CreatedBefore);
           if ToIsHidden and (E = ActiveEditor) then
              NEntriesUI.SelectNextEntry(false);
        end
     end;

   except
     on E : Exception do
       App.ErrorPopup(E, GetRS(sEntry06));
   end;

   Log_StoreTick('TKntApp.ActiveNEntryHiddenChanged - END', 4, -1);
end;


procedure TKntApp.ReconsiderVisibilityOfEntries(Note: TNote = nil);
var
   i: integer;
begin
   if Note <> nil then begin
      ActiveNNode.Note.SetModified;
      ActiveFolder.Modified:= True;
   end;

   for i := 0 to ActiveFile.Folders.Count -1 do
      ActiveFile.Folders[i].NoteUI.ReconsiderVisibilityOfEntries;

   UpdateEnabledActionsAndRTFState(ActiveEditor);
end;


procedure TKntApp.ActiveNEntryReadOnlyChanged;
var
   E: TKntRichEdit;
   NEntry: TNoteEntry;
   NEntriesUI: TKntNoteEntriesUI;
   i: integer;
begin
   NEntry:= ActiveNEntry;

   Log_StoreTick('TKntApp.ActiveNEntryReadOnlyChanged - BEGIN', 4, +1);

   NEntry.IsReadOnly:= not NEntry.IsReadOnly;
   ActiveNNode.Note.SetModified;
   ActiveFolder.Modified:= True;
   UpdateEnabledActionsAndRTFState(ActiveEditor);

   for i:= 0 to fAvailableEditors.Count-1 do begin
      E:= fAvailableEditors[i];
      NEntriesUI:= TKntNoteEntriesUI(E.NEntriesUIObj);
      if (NEntriesUI <> nil) and (NEntriesUI.PanelConfig <> nil) then
         NEntriesUI.NEntryReadOnlyChanged(NEntry);
   end;

   Log_StoreTick('TKntApp.ActiveNEntryReadOnlyChanged - END', 4, -1);

end;

procedure TKntApp.ActiveNEntryMain;
var
   NEntry: TNoteEntry;
   NEntriesUI: TKntNoteEntriesUI;
   i: integer;
begin
   NEntry:= ActiveNEntry;

   Log_StoreTick('TKntApp.ActiveNEntryMain - BEGIN', 4, +1);
   try
      ActiveNNode.Note.MainEntry:= NEntry;
      ActiveNNode.Note.SetModified;
      ActiveFolder.Modified:= True;
      UpdateEnabledActionsAndRTFState(ActiveEditor);

      ActiveFolder.NoteUI.RefreshTags;
      for i := 0 to ActiveFile.Folders.Count -1 do
         ActiveFile.Folders[i].NoteUI.RefreshHeaderOfEntries;

      if ActiveTreeUI.ShowUseOfTags then
         Form_Main.RefreshFilterOnTags;

   except
     on E : Exception do
       App.ErrorPopup(E, GetRS(sEntry07));
   end;
   Log_StoreTick('TKntApp.ActiveNEntryMain - BEGIN', 4, +1);
end;



procedure TKntApp.ClearFindFilterInAllFolders;
var
  i: integer;
begin
   for i := 0 to ActiveFile.Folders.Count -1 do
      ActiveFile.Folders[i].TreeUI.ClickOnTBFilterTree(nil, True);
end;



procedure TKntApp.EditorPropertiesModified (Editor: TKntRichEdit);
begin
    if (Editor = ActiveEditor) and (ActiveEditor.Focused or (ActiveFolder.FocusMemory= focRTF)) then
       Self.UpdateEnabledActionsAndRTFState(Editor);
end;

procedure TKntApp.FolderPropertiesModified (Folder: TKntFolder);
begin
    if (Folder = ActiveFolder) and (ActiveFolder.FocusMemory= focTree) then
       Form_Main.EnableActionsForTree(Folder.TreeUI, Folder.ReadOnly);
end;



procedure TKntApp.TreeFocused (Tree: TKntTreeUI);
var
  PrevFolder: TKntFolder;
begin
  Log_StoreTick('TKntApp.TreeFocused', 4);

  if Tree <> ActiveTreeUI then begin
     PrevFolder:= ActiveFolder;
     ActiveTreeUI:= Tree;
     ActiveFolder:= TKntFolder(Tree.Folder);
     ActiveNNode:= ActiveFolder.FocusedNNode;
     ActiveFile:= TKntFile(ActiveFolder.KntFile);
     ActiveEditor:= ActiveFolder.Editor;

     EnsureContentEditorUpdated (ActiveEditor);

     FolderSelected(ActiveFolder, PrevFolder);
     NNodeSelected(ActiveNNode);
  end
  else
     ActiveFolder.FocusMemory:= focTree;

  ShowCurrentZoom(ActiveFolder.ZoomGoal);

  if ActiveFolder.FocusMemory = focTree then begin
     Form_Main.EnableActionsForTree(Tree, ActiveFolder.ReadOnly);
     TKntNoteUI(ActiveFolder.NoteUI).TreeFocused;
     FrameResizePendingInNoteUI:= TKntNoteUI(ActiveFolder.NoteUI);
  end;

  if Form_Main.ShortcutAltDownMenuItem <> nil then
     Form_Main.ShortcutAltDownMenuItem.Enabled:= True;
end;


procedure TKntApp.FolderSelected(Folder: TKntFolder; PrevFolder: TKntFolder);
var
   ModifiedDataStream: TMemoryStream;

begin
   try
      if assigned(Folder) then begin

         Log_StoreTick('TKntApp.FolderSelected', 4);

         if assigned(PrevFolder) then begin
            Form_Main.CheckRestoreAppWindowWidth (true);

            if not _Executing_History_Jump then begin
               AddHistoryLocation (PrevFolder, true);                  // true: add to local history maintaining it's index, and without removing forward history
               _LastMoveWasHistory := false;
            end;
         end;

         Folder.ImagesMode := ImageMng.ImagesMode;

         Form_Main.TAM_ActiveName.Caption := Folder.Name;
         Form_Main.TB_Color.AutomaticColor := Folder.EditorChrome.Font.Color;
      end
      else begin
         Form_Main.TB_Color.AutomaticColor := clWindowText;
         Form_Main.TAM_ActiveName.Caption := GetRS(sApp04);
      end;

   finally
       Form_Main.UpdateFolderDisplay;
       if assigned(Folder) then
          Folder.Editor.CheckWordCount(true);
       if not _Executing_History_Jump then
          UpdateHistoryCommands;

       ShowInfoInStatusBar('');
   end;


   if assigned(FFolderSelected) then
      OnFolderSelected(Folder);
end;


procedure TKntApp.FolderDeleted (Folder: TKntFolder; TabIndex: integer);
begin
   if Folder = ActiveFolder then begin
      ActiveFolder:= nil;
      ActiveNNode:= nil;
      ActiveTreeUI:= nil;
      if ActiveEditor.NNodeObj <> nil then
         ActiveEditor:= nil;
   end;
   ActivateFolder (TabIndex-1);
end;


procedure TKntApp.FileClosed (aFile: TKntFile);
begin
   if aFile = ActiveFile then begin
      try
         ActiveFolder:= nil;
         ActiveNNode:= nil;
         ActiveFile:= nil;
         ActiveTreeUI:= nil;
         ActiveFileIsBusy:= false;

         if AppIsClosing then exit;

         if assigned(ActiveEditor) and (ActiveEditor.NNodeObj <> nil) then begin
            ActiveEditor:= nil;
            with Form_Main do
               if (Pages_Res.ActivePage = ResTab_RTF) and (ResTab_RTF.Visible) then
                  Res_RTF.SetFocus
               else
                  UpdateEnabledActionsAndRTFState(TKntRichEdit(nil));
         end;

         Form_Main.FindTagsIncl:= nil;
         Form_Main.FindTagsExcl:= nil;
         if Form_Main.Ntbk_ResFind.PageIndex = 0 then
            Form_Main.Btn_ResFlipClick(nil);              // Display the search options panel

         with Form_Main do begin
            actFileSave.Enabled:= false;
            actFileSave.Tag:= 0;
            actFileSave.Hint:= GetRS(sFile31);
         end;

      except
      end;
   end;
end;


procedure TKntApp.FileNew (aFile: TKntFile);
begin
   FActiveFileEditedByOtherUser:= False;
   ActiveFolder:= nil;
   ActiveNNode:= nil;
   ActiveFile:= aFile;
   ActiveTreeUI:= nil;
   if assigned(ActiveEditor) and (ActiveEditor.NNodeObj <> nil) then
      ActiveEditor:= nil;

   with Form_Main do begin
      actFileSave.Enabled:= true;
      actFileSave.Tag:= 0;
      actFileSave.Hint:= GetRS(sFile31);
   end;

end;


function TKntApp.FileOpening (aFile: TKntFile; const FN: string; var OpenReadOnly: boolean): boolean;
var
   info: string;
   ContinueReadOnly: boolean;
   Attrs : TFileAttributes;
begin
   Result:= True;

   if not OpenReadOnly then begin
      Attrs := TFile.GetAttributes(FN);
      if (TFileAttribute.faReadOnly in Attrs) then
         OpenReadOnly:= True

      else
      if not LockFile(FN, True, True, ContinueReadOnly) then begin
         Result:= ContinueReadOnly;
         OpenReadOnly:= True;
      end;
   end;

   ActiveFile:= aFile;
   ActiveFileIsBusy := true;
   AFileIsLoading:= True;
end;


function TKntApp.LockFile (const FN: string; ReportError: boolean; OfferContinueReadOnly: boolean; var ContinueReadOnly: boolean): boolean;
begin
   if not KeyOptions.LockOnOpening then begin
      Result:= True;
      FActiveFileEditedByOtherUser:= False;
      if FileIsLockedByOtherUser(FN) then begin
         FActiveFileEditedByOtherUser:= True;
         Result:= False;
         ReportLockedFile(FN, OfferContinueReadOnly, ContinueReadOnly);
      end;
      exit;
   end;

   Result:= False;
   try
     FLockStream := TFileStream.Create(FN, fmOpenReadWrite or fmShareDenyWrite);
     DeleteFile(FN + ext_LockFile);                          // Ensure that it is not an orphaned .lck file from a previous execution
     if not TFile.Exists(FN + ext_LockFile) then
        SaveLockInfo(FN);
     Result:= True;
     FActiveFileEditedByOtherUser:= False;

   except
     FLockStream := nil;

     if not TFile.Exists(FN + ext_LockFile) then begin      // File is not locked. Probably the file is in a protected folder
        FActiveFileEditedByOtherUser:= False;
        ContinueReadOnly:= True;                            // Continue in read-only mode and allow other possible exceptions to be triggered
     end
     else begin
        FActiveFileEditedByOtherUser:= True;
        if ReportError then
           ReportLockedFile(FN, OfferContinueReadOnly, ContinueReadOnly);
     end;
   end;

end;


procedure TKntApp.ReportLockedFile(const FN: string; OfferContinueReadOnly: boolean; var ContinueReadOnly: boolean;
                                   AdditionalMsg: string = '';
                                   OnlyIfFileExists: boolean = false);
var
  Strs: TStrings;
  Msg, Info: string;
  User, Computer, FromInstant: string;
begin
  if OnlyIfFileExists and (not TFile.Exists(FN) or not FileIsLockedByOtherUser(FN) ) then
     exit;

  Strs:= TStringList.Create;

  try
     try
        Info:= TryUTF8ToUnicodeString( ReadAllTextNoLockAsAnsiString(FN + ext_LockFile) );
        SplitString(Strs, Info, SEP, false);
        User:=  Strs[0];
        Computer:=  Strs[1];
        FromInstant:=  Strs[2];
     except
        User:= '?';
        Computer:= '?';
        FromInstant:= '?';
     end;

     if AdditionalMsg <> '' then
        AdditionalMsg:= #13#13 + AdditionalMsg;

     Msg:= Format(GetRS(sFileM85), [FN, User, Computer, FromInstant]);
     if OfferContinueReadOnly then begin
         ContinueReadOnly:= True;
         Msg:= Msg + GetRS(sFileM86) + AdditionalMsg;
         if ( App.PopupMessage( Msg, TMsgDlgType.mtWarning, [mbYes,mbNo] ) <> mrYes ) then
             ContinueReadOnly:= False;
     end
     else
        App.WarningPopup(Msg + AdditionalMsg);

  finally
     Strs.Free;
  end;

end;


procedure TKntApp.SaveLockInfo(FN: string);
var
   info: UTF8String;
   UserBuf: array[0..256] of Char;                          // maximum username size
   CompBuf: array[0..MAX_COMPUTERNAME_LENGTH] of Char;
   Size: DWORD;

begin
  if not KeyOptions.LockOnOpening then exit;

  try
    FN:= FN + ext_LockFile;

    DeleteFile(FN);

    FLckStream := TFileStream.Create(FN, fmCreate or fmShareDenyWrite);

    Size := Length(UserBuf);
    if not GetUserName(UserBuf, Size) then
       StrCopy(UserBuf, ' ? ');

    Size := Length(CompBuf);
    if not GetComputerName(CompBuf, Size) then
       StrCopy(CompBuf, ' ? ');

    info:= string(UserBuf) + '|' + string(CompBuf) + '|' + DateTimeToStr(Now);
    FLckStream.WriteBuffer(Pointer(Info)^, Length(Info));

  except
     On E: Exception do begin
        FLckStream:= nil;
        Log_StoreTick('Error trying to save lock info file: ' + E.Message);
     end;
  end;
end;


procedure TKntApp.ReleaseLockedFile (FN: string);
var
   AuxFN, Path: string;
   Released: boolean;
begin
   //if not KeyOptions.LockOnOpening then exit;        // It was possible to change the configuration while the file was open and locked

   Released:= False;
   if FLockStream <> nil then begin
      FLockStream.Free;
      FLockStream := nil;
      Released:= True;
   end;
   if FLckStream <> nil then begin
      FLckStream.Free;
      FLckStream := nil;
   end;
   DeleteFile(FN + ext_LockFile);

   if Released then begin
     // To force the detection of the file release, so that it can be detected by any client that has the file
     // open in read mode, waiting for it to be unlocked
      Path:= ExtractFilePath(FN);
      AuxFN:= Path + 'KNT_' + RandomFileName(Path, ext_Txt, 8);
      TFile.WriteAllText(AuxFN, FN + ' unlocked');
      DeleteFile(AuxFN);
   end;
end;


procedure TKntApp.UnlockFileTemporarily (FN: string);
begin
   FLockStream.Free;
   FLockStream := nil;
end;


function TKntApp.FileIsLockedByOtherUser (FN: string): boolean;
begin
   Result:= False;
   if Assigned(FLckStream) then
      exit;

   Result:= True;
   FN:= FN + ext_LockFile;
   DeleteFile(FN);

   if not TFile.Exists(FN) then
      Result:= False;
end;




procedure TKntApp.FileOpen (aFile: TKntFile; const FN: string);   // aFile can be nil (file open failed)
begin
   ActiveFile:= aFile;
   ActiveFileIsBusy := false;
   AFileIsLoading:= false;

   if aFile <> nil then begin

      with Form_Main do begin
         if KeyOptions.ResPanelShow and (Pages_Res.ActivePage = ResTab_Find) then begin
            // Make sure the labels are interpreted according to this file
            CheckTagsField(txtTagsIncl, FindTagsIncl);
            CheckTagsField(txtTagsExcl, FindTagsExcl);
         end;

         Form_Main.actFileSave.Tag:= 0;
         Form_Main.actFileSave.Hint:= GetRS(sFile31) + GetRS(sFile32);
      end;
   end
   else begin
      Form_Main.actFileSave.Hint:= GetRS(sFile31);
      ReleaseLockedFile(FN);
   end;

   Form_Main.actFileSave.Enabled:= aFile <> nil;
end;


procedure TKntApp.TagsUpdated;
begin
   if ActiveFile = nil then begin
      Form_Main.TVTags.RootNodeCount:= 0;
      Form_Main.TVTags.PopupMenu:= nil;
      exit;
   end
   else
      Form_Main.TVTags.PopupMenu:= Form_Main.Menu_Tags;

   if App.TagsState = tsVisible then begin
      Log_StoreTick('TKntApp.TagsUpdated - BEGIN', 4, +1);
      ActiveFile.SortNoteTags;
      Form_Main.TVTags.RootNodeCount:= ActiveFile.NoteTags.Count;
      Form_Main.CheckFilterTags;
      Log_StoreTick('TKntApp.TagsUpdated - END', 4, -1);
   end
   else
      App.TagsState := tsPendingUpdate;
end;


class procedure TKntApp.FileSetModified;
begin
    ActiveFile.Modified:= true;
end;

procedure TKntApp.SetEditorZoom( ZoomValue : integer; const ZoomString : string; Increment: integer= 0);
var
  Folder: TKntFolder;
  i: integer;
begin
  if not assigned(ActiveFile) and not assigned(ActiveEditor) then exit;
  if ( _LoadedRichEditVersion < 3 ) then exit; // cannot zoom

  if CtrlDown then begin
     if assigned(ActiveEditor) then
        if ActiveEditor.NNodeObj <> nil then begin
           ActiveFolder.NoteUI.SetEditorZoom (ZoomValue, ZoomString, Increment);
           ActiveFolder.ZoomGoal:= ActiveFolder.NoteUI.Editor.ZoomGoal;
           ActiveFolder.ResetZoomCurrent(ActiveFolder.ZoomGoal);
        end
        else
           ActiveEditor.SetZoom (ZoomValue, ZoomString, Increment);
  end
  else begin
     if assigned(ActiveFile) then
        for i := 0 to ActiveFile.Folders.Count -1 do begin
           ActiveFile.Folders[i].NoteUI.SetEditorZoom (ZoomValue, ZoomString, Increment);
           ActiveFile.Folders[i].ZoomGoal:= ActiveFile.Folders[i].NoteUI.Editor.ZoomGoal;
           ActiveFile.Folders[i].ResetZoomCurrent(ActiveFile.Folders[i].ZoomGoal);
        end;


     Form_Main.Res_RTF.SetZoom (ZoomValue, ZoomString, Increment);
  end;

  ActiveEditor.Refresh;
end;



procedure TKntApp.ShowCurrentZoom (Zoom: integer);
begin
  Form_Main.Combo_Zoom.Text := Format('%d%%', [Zoom] );
end;



procedure TKntApp.ShowInfoInStatusBar(const str: string);
begin
   Form_Main.StatusBar.Panels[PANEL_HINT].Text := str;
end;

procedure TKntApp.WarnFolderIsReadOnly(Folder: TKntFolder);
begin
   ShowInfoInStatusBar(Format(GetRS(sTree52), [Folder.Name]));
end;

procedure TKntApp.WarnEditorIsReadOnly;
begin
   ShowInfoInStatusBar(GetRS(sApp01));
end;

procedure TKntApp.WarnEntryIsReadOnly;
begin
   ShowInfoInStatusBar(GetRS(sEntry02));
end;

procedure TKntApp.WarnNoTextSelected;
begin
  ShowInfoInStatusBar(GetRS(sApp05));
end;


procedure TKntApp.InfoPopup(const aStr: string);
begin
  PopupMessage(aStr, TMsgDlgType.mtInformation, [mbOK]);
end;

procedure TKntApp.WarningPopup(const aStr: string);
begin
  PopupMessage(aStr, TMsgDlgType.mtWarning, [mbOK]);
end;

procedure TKntApp.ErrorPopup(const aStr: string; const E: Exception = nil);
var
  msg: string;
begin
  msg:= aStr;
  if (E <> nil) then
     msg:= msg + #13 + Format('[ Base Address: %p ]', [GetImageBaseAddress]);

  PopupMessage(msg, TMsgDlgType.mtError, [mbOK]);

 {$IFDEF KNT_DEBUG}
  if assigned(Log) and (E <> nil) then begin
     var LogActiveBAK: boolean:= Log.Active;
     Log.Active:= True;

     Log.LogException(E, aStr);

     Log.Active:= LogActiveBAK;
  end;
 {$ENDIF}

end;


procedure TKntApp.WarnFunctionNotImplemented(const aStr: string);
begin
  WarningPopup(GetRS(sApp03) + aStr);
{$IFDEF KNT_DEBUG}
  Log.Add( 'Not implemented call: ' + aStr );
{$ENDIF}
end;

procedure TKntApp.ErrorPopup(const E: Exception = nil; const Str: string = '');
var
  msg: string;
begin
  if Str = '' then
     msg:= GetRS(sApp07)
  else
     msg:= Str;

  if E <> nil then
     msg:= msg + #13 + E.Message + #13 + Format('[ Base Address: %p ]', [GetImageBaseAddress]);

  ErrorPopup(msg);

 {$IFDEF KNT_DEBUG}
  if assigned(Log) and (E <> nil) then begin
     var LogActiveBAK: boolean:= Log.Active;
     Log.Active:= True;

     Log.LogException(E, Str);

     Log.Active:= LogActiveBAK;
  end;
 {$ENDIF}

end;

procedure TKntApp.WarnCommandNotImplemented(const aStr: string);
begin
  WarningPopup(GetRS(sApp06) + aStr);
{$IFDEF KNT_DEBUG}
  Log.Add( 'Not implemented call: ' + aStr );
{$ENDIF}
end;



procedure TKntApp.ShowWordCountInfoInStatusBar(const str: string);
begin
   Form_Main.StatusBar.Panels[PANEL_CARETPOS].Text := str;
end;

function TKntApp.GetWordCountInfoInStatusBar: string;
begin
   Result:= Form_Main.StatusBar.Panels[PANEL_CARETPOS].Text;
end;


procedure TKntApp.ShowStatistics;
var
  s: string;
  numChars, numAlpChars, numWords, numNodes : integer;

begin
  if not assigned(ActiveEditor) and not assigned(ActiveFolder) then exit;

  s:= '';
  if assigned(ActiveEditor) then
     s:= ActiveEditor.GetStatistics (numChars, numAlpChars, numWords);

  if assigned(ActiveFolder) then begin
     numNodes := ActiveFolder.TV.TotalCount;
     s := s + Format( GetRS(sApp08),  [numNodes] );
  end;

  App.ShowInfoInStatusBar(Format(GetRS(sApp09), [numChars, numAlpChars, numWords] ));

  if ( App.DoMessageBox( s + GetRS(sApp10), mtInformation, [mbOK,mbCancel]) = mrOK ) then
      Clipboard.SetTextBuf( Pchar( s ));

end;


procedure TKntApp.ShowTipOfTheDay;
var
  TipDlg : TGFTipDlg;
  wasiconic : boolean;
begin
  if ( not fileexists( TIP_FN )) then begin
    PopupMessage( Format(GetRS(sApp11), [extractfilename( TIP_FN )] ), mtInformation, [mbOK] );
    // turn tips off, so that we don't get this error message
    // every time KeyNote starts. (e.g. if user deleted the .tip file)
    KeyOptions.TipOfTheDay := false;
    exit;
  end;
  wasiconic := ( IsIconic(Application.Handle) = TRUE );     // with MainFormOnTaskbar := True => Application.Handle -> Form_Main.Handle
  if wasiconic then
     Application_Restore;
  Application_BringToFront;

  TipDlg := TGFTipDlg.Create( Form_Main );
  try
    with TipDlg do begin
      ShowAtStartup := KeyOptions.TipOfTheDay;
      TipFile := TIP_FN;
      DlgCaption := Program_Name + GetRS(sApp12);
      PanelColor := _GF_CLWINDOW;
      TipFont.Size := 10;
      TipTitleFont.Size := 12;
      SelectedTip := KeyOptions.TipOfTheDayIdx;
      Execute;
      KeyOptions.TipOfTheDayIdx := SelectedTip;
      KeyOptions.TipOfTheDay := ShowAtStartup;
    end;
  finally
    TipDlg.Free;
  end;

  if wasiconic then
    Application_Minimize;

end; // ShowTipOfTheDay


function GetCaptionMessage: string;
begin
   if assigned(ActiveFile) then
      Result:= ExtractFilename(ActiveFile.FileName) + ' - ' + Program_Name
   else
      Result:= Program_Name;
end;

function TKntApp.DoMessageBox (const Str: string; DlgType: TMsgDlgType;
                               const Buttons: TMsgDlgButtons;
                               DefButton: TMsgDlgDefBtn = def1;
                               HelpCtx: Longint = 0; hWnd: HWND= 0): integer;
begin
   Result:= gf_miscvcl.DoMessageBox(Str, GetCaptionMessage, DlgType, Buttons,DefButton, HelpCtx, hWnd);
end;

function TKntApp.PopUpMessage( const Str: string; const mType: TMsgDlgType;
                               const Buttons: TMsgDlgButtons;
                               const DefButton: TMsgDlgDefBtn = def1;
                               const HelpCtx: integer= 0): word;
// Like MessageDlg, but brings application window to front before
// displaying the message, and minimizes application if it was
// minimized before the message was shown.
var
  WasIconic : boolean;
begin
  WasIconic := ( IsIconic(Application.Handle) = TRUE );    // with MainFormOnTaskbar := True => Application.Handle -> Self.Handle
  if WasIconic then
     Application_Restore;
  Application_BringToFront;

  result := gf_miscvcl.DoMessageBox( Str, GetCaptionMessage, mType, Buttons, DefButton, HelpCtx );

  if WasIconic then
     Application_Minimize;
end;


function GetCurrentTreeNode : PVirtualNode;
begin
  result := nil;
  if not assigned(ActiveTreeUI) then exit;
  result:= ActiveTreeUI.FocusedNode;
end;

function GetTreeUI(TV: TVTree): TKntTreeUI;
var
  i: Cardinal;
  Folder: TKntFolder;
begin
  Result:= nil;
  for i := 0 to ActiveFile.Folders.Count-1 do begin
     Folder := ActiveFile.Folders[i];
     if Folder.TV = TV then begin
        Result:= Folder.TreeUI;
        exit;
     end;
  end;
end;


Initialization
    App:= TKntApp.GetInstance;
end.