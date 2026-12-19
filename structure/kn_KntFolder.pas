unit kn_KntFolder;

(****** LICENSE INFORMATION **************************************************

 - This Source Code Form is subject to the terms of the Mozilla Public
 - License, v. 2.0. If a copy of the MPL was not distributed with this
 - file, You can obtain one at http://mozilla.org/MPL/2.0/.

------------------------------------------------------------------------------
 (c) 2000-2005 Marek Jedlinski <marek@tranglos.com> (Poland)
 (c) 2007-2024 Daniel Prado Velasco <dprado.keynote@gmail.com> (Spain) [^]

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
   System.DateUtils,
   System.Math,
   Vcl.Graphics,
   Vcl.FileCtrl,
   Vcl.Controls,
   Vcl.ComCtrls,
   Vcl.Forms,
   Vcl.Dialogs,
   Vcl.ExtCtrls,
   comctrls95,
   VirtualTrees,

   RxRichEd,

   gf_streams,
   gf_misc,
 {$IFDEF KNT_DEBUG}
   GFLog,
 {$ENDIF}
   kn_StyleObj,
   kn_Info,
   kn_Const,
   knt.ui.info,
   knt.ui.editor,
   knt.ui.tree,
   knt.model.note
   {$IFDEF WITH_IE}
   ,SHDocVw_TLB
   {$ENDIF}
   ;


type
  EKntFolderError = class( Exception );


type
  TBeforeEditorLoadedEvent = procedure(Note: TNote) of object;
  TAfterEditorLoadedEvent  = procedure(Note: TNote) of object;

type
  TKntFolder = class;
  TFolderList = TSimpleObjList<TKntFolder>;
  TKNTHistoryObj = TObject;            // To avoid circular references

  TNNodeUIConfiguration = class

    private
      FNNode: TNoteNode;
      FFolder: TKntFolder;
      FQueryLayout: boolean;

      FSizeRatios: TPanelSizeRatios;

      FMaximizedPanel: TNEntriesPanelBase;
      FFocusedPanel: TNEntriesPanelBase;

    protected
      function GetTop_Ratio: Single;
      function GetBottom_Ratio: Single;
      function GetTLTR_Ratio: Single;
      function GetBLBR_Ratio: Single;
      function GetTopAutoFromHidden_Ratio: Single;
      function GetBottomAutoFromHidden_Ratio: Single;
      procedure SetMaximizedPanel(value: TNEntriesPanelBase);

    protected
      constructor Create (NNode: TNoteNode; Folder: TKntFolder; QueryLayout: boolean);
      destructor Destroy; override;

    public
      PanelsConfig: array of TPanelConfiguration;


      class function CreateDefault (NNode : TNoteNode; Folder: TKntFolder; QueryLayout: boolean): TNNodeUIConfiguration;
      class function CreateFromString (NNodeGID: Cardinal; Folder: TKntFolder; Str: string): TNNodeUIConfiguration;
      class procedure GetDefaultPanelOrder (NNode : TNoteNode; Folder: TKntFolder; var DescendingOrder: boolean);
      function CreateDefaultPanelConfig (aPanel : TNEntriesPanel; aUse: TNEntriesPanelUse; NNode: TNoteNode): TPanelConfiguration;
      function GetSingleEntryPanelForEditing(var Pnl: TNEntriesMainPanel): boolean;
      function GetMainPanel: TNEntriesMainPanel;
      function GetWhereToShowEditorInfoBar: TNEntriesMainPanel;
      function GetUpperVisiblePanel (Pnl: TNEntriesMainPanel; var UpperPnl: TNEntriesMainPanel): boolean;
      function GetBelowVisiblePanel (Pnl: TNEntriesMainPanel; var BelowPnl: TNEntriesMainPanel): boolean;
      function AnyPanelInQL_ets: boolean;
      function DiffersFromFolderDef(Pnl: TNEntriesMainPanel; var ChangesInCustomiz: boolean; var ChangesInRatios: boolean): boolean;
      function ToString: string;

      property NNode: TNoteNode read FNNode;
      property QueryLayout: boolean read FQueryLayout;
      function GetCreatedPanelConfig(Panel: TNEntriesPanel): TPanelConfiguration;
      function PanelConfig(Panel: TNEntriesPanel): TPanelConfiguration;
      function GetEnabledPanels: TNEntriesPanelEnabledArray;

      property InternalSizeRatios: TPanelSizeRatios  read FSizeRatios write FSizeRatios;

      property Top_Ratio: Single read GetTop_Ratio write FSizeRatios.Top;
      property Bottom_Ratio: Single read GetBottom_Ratio write FSizeRatios.Bottom;
      property TLTR_Ratio: Single read GetTLTR_Ratio write FSizeRatios.TLTR;
      property BLBR_Ratio: Single read GetBLBR_Ratio write FSizeRatios.BLBR;
      property TopAutoFromHidden_Ratio: Single read GetTopAutoFromHidden_Ratio write FSizeRatios.TopAutoFromHidden;
      property BottomAutoFromHidden_Ratio: Single read GetBottomAutoFromHidden_Ratio write FSizeRatios.BottomAutoFromHidden;
      function PanelReducedToHidden(Panel: TNEntriesPanel): boolean;
      property MaximizedPanel: TNEntriesPanelBase read FMaximizedPanel write SetMaximizedPanel;
      property FocusedPanel: TNEntriesPanelBase read FFocusedPanel write FFocusedPanel;
  end;

  TNNodeUIConfigList = TSimpleObjList<TNNodeUIConfiguration>;   // TList<TNNodeUIConfiguration>;


  // [*] -> Folder properties saved to .knt

  TKntFolder = class( TPersistent )
  private
    FModified : boolean;

    FID : Cardinal;               // [*] unique folder ID
    FKntFile: TObject;
    fNNodes: TNoteNodeList;
    fNNodesUIConfig: TNNodeUIConfigList;

    FEditorChrome : TChrome;      // [*] user-defined fonts, colors etc.
    FName : TNoteNameStr;         // [*] user-defined name for the folder object
    FVisible : boolean;           // [*] UNUSED but may be useful later (with specialized folders)
    FReadOnly : boolean;          // [*]
    FDateCreated : TDateTime;     // [*]
    FImageIndex : integer;        // [*]
    FFocusMemory : TFocusMemory;  // [*] which control was last focused

    FDefaultPlainText : boolean;   // [*] if true, contents of new created notes (or new entries of existing notes) are saved as plain text
    FWordWrap : boolean;           // [*]
    FURLDetect : boolean;          // [*] highlight URLs
    FTabSize : byte;               // [*]
    FUseTabChar : boolean;         // [*]
    FRTL : boolean;                // [*]
    FZoomGoal: integer;

    FIsInsertMode : boolean;
    FInfo : Byte;                 // internal use only

    { I don't use something like TBytes because I don't want to depend on the number of nodes token being incorrect,
      and this makes it easier to dynamically add the different elements. Additionally, it will also be used when
      loading old files, where that token was not used and I could not preset the capacity }
    FLoadingLevels: TIntegerList;


    // VCL controls
    FTabSheet : TTab95Sheet;          // the tabsheet which holds this folder
    FTreeUI: TKntTreeUI;
    FNoteUI: INoteUI;
    FSplitter : TSplitter;
    FTV : TVTree;

    FHistory : TKNTHistoryObj;         // Folder (local) history
    FImagesMode: TImagesMode;
    fImagesReferenceCount: TImageIDs;

    FIconKind : TNodeIconKind;         // [*]
    FTreeChrome : TChrome;             // [*]
    FTreeHidden : boolean;             // [*]
    FEditorInfoPanelHidden: boolean;   // [*]
    FHideCheckedNodes: boolean;        // [*]
    FFiltered: boolean;                // [*]
    FPosDateCol: integer;              // [*]
    FPosFlaggedCol: integer;           // [*]

    FSavedSelectedIndex : integer;     // [*]
    FSavedTabIndex : integer;          // [*]

    FDefaultNoteName : string;         // [*]
    //FAutoNumberNotes : boolean;      // Information is currently saved at the NNodes level
    FCheckboxes : boolean;             // [*] All Checkboxes
    FVerticalLayout : boolean;         // [*]
    FTagSelectorDisabled: boolean;     // [*]

    // state that needs to be recalled
    FTreeWidth : integer;              // [*]
    FTreeMaxWidth: integer;            // [*]
    //-----------


    procedure SetName( AName : TNoteNameStr );
    procedure SetID( ID : Cardinal );
    procedure SetReadOnly( AReadOnly : boolean );
    procedure SetRTL( RTL : boolean );
    procedure SetDefaultPlainText( APlainText : boolean );
    function GetTabIndex: integer;
    procedure SetTabIndex( ATabIndex : integer );
    procedure SetModified( AModified : boolean );
    function  GetModified : boolean;
    procedure SetImageIndex( AImgIdx : integer );
    procedure SetEditorChrome( AChrome : TChrome );
    procedure SetTabSheet( ATabSheet : TTab95Sheet );
    procedure SetEditorInfoPanelHidden(value: boolean);

    procedure SetWordWrap( AWordWrap : boolean );
    procedure SetURLDetect( AURLDetect : boolean );
    procedure SetTabSize( ATabSize : byte );
    procedure SetNoteUI( ANoteUI : INoteUI );
    function GetEditor: TKntRichEdit;

    procedure SetImagesMode(ImagesMode: TImagesMode); overload;

    procedure SetTreeUI(tree: TKntTreeUI);
    procedure SetTreeChrome( AChrome : TChrome );

    procedure UpdateLoadingLevels;

  public
    NoteAdvOptions: TNoteAdvancedOptions;

    class function NewKntFolder(const DefaultFolder, CanFocus : boolean) : boolean;
    class procedure CreateNewKntFolder;
    class procedure DeleteKntFolder;
    class procedure RenameKntFolder;
    class procedure EditKntFolderProperties( const PropertiesAction : TPropertiesAction );

    property ID : Cardinal read FID write SetID;
    property Name : string read fName write SetName;
    property NNodes: TNoteNodeList read fNNodes;
    property NNodesUIConfig: TNNodeUIConfigList read fNNodesUIConfig;

    property EditorChrome : TChrome read FEditorChrome write SetEditorChrome;
    property ImageIndex : integer read FImageIndex write SetImageIndex;
    property Visible : boolean read FVisible write FVisible;
    property ReadOnly : boolean read FReadOnly write SetReadOnly;
    property Modified : boolean read GetModified write SetModified;
    property DateCreated : TDateTime read FDateCreated write FDateCreated;
    property Info : Byte read FInfo write FInfo;

    property History : TKNTHistoryObj read FHistory;

    property RTL : boolean read FRTL write SetRTL;
    property DefaultPlainText : boolean read FDefaultPlainText write SetDefaultPlainText;
    property WordWrap : boolean read FWordWrap write SetWordWrap;
    property URLDetect : boolean read FURLDetect write SetURLDetect;
    property TabSize : byte read FTabSize write SetTabSize;
    property UseTabChar : boolean read FUseTabChar write FUseTabChar;
    property TagSelectorDisabled : boolean read FTagSelectorDisabled write FTagSelectorDisabled;
    property IsInsertMode : boolean read FIsInsertMode write FIsInsertMode;
    property FocusMemory : TFocusMemory read FFocusMemory write FFocusMemory;
    property ZoomGoal: integer read FZoomGoal write FZoomGoal;

    property IconKind : TNodeIconKind read FIconKind write FIconKind;
    property TreeWidth : integer read FTreeWidth write FTreeWidth;
    property TreeMaxWidth : integer read FTreeMaxWidth write FTreeMaxWidth;
    property HideCheckedNodes: Boolean read FHideCheckedNodes write FHideCheckedNodes;
    property PosDateCol: integer read FPosDateCol write FPosDateCol;
    property PosFlaggedCol: integer read FPosFlaggedCol write FPosFlaggedCol;
    property Filtered: Boolean read FFiltered write FFiltered;
    property SavedSelectedIndex : integer read FSavedSelectedIndex write FSavedSelectedIndex;
    property Checkboxes : boolean read FCheckboxes write FCheckboxes;
    property TreeChrome : TChrome read FTreeChrome write SetTreeChrome;
    property DefaultNoteName : string read FDefaultNoteName write FDefaultNoteName;
    property VerticalLayout : boolean read FVerticalLayout write FVerticalLayout;
    property TreeHidden : boolean read FTreeHidden write FTreeHidden;
    property EditorInfoPanelHidden : boolean read FEditorInfoPanelHidden write SetEditorInfoPanelHidden;

    property Editor : TKntRichEdit read GetEditor;

    property TreeUI: TKntTreeUI read fTreeUI write SetTreeUI;
    property NoteUI: INoteUI read fNoteUI write SetNoteUI;
    property KntFile: TObject read FKntFile;
    property TabIndex : integer read GetTabIndex write SetTabIndex;
    property TabSheet : TTab95Sheet read FTabSheet write SetTabSheet;
    property Splitter : TSplitter read FSplitter write FSplitter;
    property TV : TVTree read FTV write FTV;

    constructor Create(KntFile: TObject);
    destructor Destroy; override;


    procedure LoadEditorFromNNode(NNode: TNoteNode; SavePreviousContent: boolean; PanelsToLoad: TPanelsToLoad = plAll);
    procedure ReloadEditorFromDataModel(SavePreviousContent: boolean= true);
    procedure SaveEditorToDataModel;
    procedure SetEditorProperties( const aProps : TFolderEditorProperties );
    procedure GetEditorProperties( var aProps : TFolderEditorProperties );
    procedure SetFocusOnNoteEditor;

  public
    procedure UpdateTree;
    procedure UpdateTabSheet;
    procedure SetTabProperties( const aProps : TFolderTabProperties; UpdateName: boolean= True );
    procedure GetTabProperties( var aProps : TFolderTabProperties );
    procedure SetTreeProperties( const aProps : TFolderTreeProperties );
    procedure GetTreeProperties( var aProps : TFolderTreeProperties );
    procedure SetFocusOnTree;

    function GetNNode(Node : PVirtualNode): TNoteNode;
    function GetNNodeByGID(const aGID : Cardinal): TNoteNode;
    function GetNNodeByID(const aID : Word): TNoteNode;
    function GetNNodeByNoteName(const aName : string): TNoteNode;
    function AddNNode(NNode: TNoteNode): integer;
    function AddNewNote(CopyFromNNode: TNoteNode = nil; InheritFromNode: PVirtualNode = nil): TNoteNode;
    function AddNewNNode(Note: TNote; CopyFromNNode: TNoteNode = nil): TNoteNode;
    function DeleteNNode(NNode: TNoteNode): integer;
    function RemoveNNode(NNode: TNoteNode): integer;
    procedure NoNodeInTree;
    procedure NodeSelected(const Node : PVirtualNode; const LastNodeSelected: PVirtualNode);
    function GetFocusedNNode : TNoteNode;
    property FocusedNNode : TNoteNode read GetFocusedNNode;

    function GetNNodeUIConfig(NNode : TNoteNode; QueryLayout: boolean): TNNodeUIConfiguration;
    function AddNNodeUIConfig(NNodeUIConfig: TNNodeUIConfiguration): integer;
    procedure ResetZoomCurrent(Zoom: integer);
    procedure DeleteNNodesUIConfig(QueryLayout: boolean);
    procedure ResetMEPanelsCustomiz;
    procedure ClearFilterInfo(NEntry: TNoteEntry);
    procedure GetNNodeUIConfigs(NNode : TNoteNode; var NNodeUIConfigQL: TNNodeUIConfiguration; var NNodeUIConfigEL: TNNodeUIConfiguration);
    function SaveNNodesUIConfigToString(NNode : TNoteNode): string;

    procedure NoteNameModified(NNode: TNoteNode);

    function GetImagesInstances: TImageIDs;
    property ImagesMode: TImagesMode read FImagesMode write SetImagesMode;
    property ImagesInstances: TImageIDs read GetImagesInstances;
    function CheckSavingImagesOnMode (ImagesMode: TImagesMode; Stream: TMemoryStream; ExitIfAllImagesInSameModeDest: boolean = true): TImageIDs;
    procedure ReconsiderImageDimensionGoalsOnEditor (Selection: boolean);
    procedure SetImagesMode(ImagesMode: TImagesMode; ForceMode: boolean); overload;


    procedure LoadFromFile( var tf : TTextFile; var FileExhausted : boolean; var NextBlock: TNextBlock; LoadOldSimpleNote: boolean= false);
    procedure LoadFromTreePadFile( const FN : string );
    function SaveToFile(var tf : TTextFile;
                        ExportingMode: boolean = false;
                        OnlyCurrentNodeAndSubtree: PVirtualNode= nil; OnlyNotHiddenNodes: boolean= false; OnlyCheckedNodes: boolean= false;
                        ExportEncryptedContent: boolean = false;
                        ExportFoundNodes: TNodeList = nil ): integer;

    procedure GetNotesToBeSaved(NoteList: TNoteList;
                                OnlyCurrentNodeAndSubtree: PVirtualNode= nil;
                                OnlyNotHiddenNodes: boolean= false;
                                OnlyCheckedNodes: boolean= false;
                                ExportEncryptedContent: boolean = false;
                                SaveFoundNotes: TNoteList = nil);

    property LoadingLevels: TIntegerList read FLoadingLevels;
  protected
    function PropertiesToFlagsString : TFlagsString;
    procedure FlagsStringToProperties( const FlagsStr : TFlagsString );
    procedure NoteFlagsStringToProperties(const FlagsStr : TFlagsString; NNode: TNoteNode);     // To process old .knt files


  public
    function CheckVirtualNote (Node: PVirtualNode): boolean;
    procedure VirtualNoteRefresh(const DoPrompt : boolean);
    procedure VirtualNoteUnlink;
    procedure VirtualNoteProc(VirtFN : string );


    function InitializeTextPlainVariables( nMax: integer; RTFAux: TAuxRichEdit ): boolean;
  end; // TKntFolder

  function InitializeTextPlain(NEntry: TNoteEntry; RTFAux: TAuxRichEdit): boolean;
  function PrepareTextPlain(NEntry: TNoteEntry; RTFAux: TAuxRichEdit; ClearRTFAux: boolean= False): string; overload;
  function PrepareTextPlain(NEntry: TNoteEntry; ClearRTFAux: boolean= False): string; overload;
  procedure LoadStreamInRTFAux(Stream: TMemoryStream; RTFAux: TAuxRichEdit); forward;


const SPLT_WIDTH = 2;
const RATIO_EQUIV_HIDDEN = 0.004;
const RATIO_EQUIV_HIDDEN_Check = 0.0041;           // RATIO_EQUIV_HIDDEN will not be saved exactly as 0.004
const HEIGHT_REDUCED_TO_HIDDEN = 4;



implementation
uses
   gf_strings,
   gf_miscvcl,
   gf_files,
   kn_global,
   kn_AlertMng,
   kn_LinksMng,
   kn_LocationObj,
   kn_Main,
   kn_Macro,
   kn_EditorUtils,
   kn_Defaults,
   kn_RTFUtils,
   kn_ImagesMng,
   kn_NoteFileMng,
   kn_KntFolder_New,
   kn_MacroMng,
   kn_ConfigMng,
   kn_VCLControlsMng,
   kn_FileMgr,
   kn_History,
   kn_KntFile,
   knt.App,
   knt.ui.note,
   knt.ui.TagMng,
   knt.RS
   ;



// =========================================================================================================
//     TKntFolder - Class methods
// =========================================================================================================

class function TKntFolder.NewKntFolder(const DefaultFolder, CanFocus : boolean) : boolean;
var
  myFolder: TKntFolder;
  Form_NewNote : TForm_NewKntFolder;
  FileWasBusy, TimerWasEnabled : boolean;
begin
  result := false;
  with Form_Main do begin
    if ( not HaveKntFolders( true, false )) then exit;
    myFolder := nil;
    FileWasBusy := ActiveFileIsBusy;
    ActiveFile.IsBusy := true;
    StatusBar.Panels[PANEL_HINT].Text := '';
    TimerWasEnabled := Timer.Enabled;
    Timer.Enabled := false;
  end;
  try
    try
      if DefaultFolder then begin
        myFolder := TKntFolder.Create (ActiveFile);
        myFolder.SetEditorProperties( DefaultEditorProperties );
        myFolder.SetTabProperties( DefaultTabProperties );
        myFolder.EditorChrome := DefaultEditorChrome;
        myFolder.SetTreeProperties( DefaultTreeProperties );
        myFolder.TreeChrome := DefaultTreeChrome;
        myFolder.NoteAdvOptions:= DefaultNoteAdvOptions;
      end
      else begin
        Form_NewNote := TForm_NewKntFolder.Create( Form_Main );
        try
          with Form_NewNote do begin
            ShowHint := KeyOptions.ShowTooltips;
            myEditorProperties := DefaultEditorProperties;
            myNoteAdvOptions:= DefaultNoteAdvOptions;
            myTabProperties := DefaultTabProperties;
            myChrome :=  DefaultEditorChrome;
            myTabNameHistory := KeyOptions.TabNameHistory;
            myNodeNameHistory := KeyOptions.NodeNameHistory;
            myHistoryCnt := FindOptions.HistoryMaxCnt;
            TAB_CHANGEABLE := true;
            myTreeProperties := DefaultTreeProperties;
            myTreeChrome := DefaultTreeChrome;
            myTreeOptions := KntTreeOptions;
          end;
          if ( Form_NewNote.ShowModal = mrOK ) then begin
            KeyOptions.TabNameHistory := Form_NewNote.myTabNameHistory;
            myFolder := TKntFolder.Create (ActiveFile);
            myFolder.SetEditorProperties( Form_NewNote.myEditorProperties );
            myFolder.NoteAdvOptions:= Form_NewNote.myNoteAdvOptions;
            myFolder.SetTabProperties( Form_NewNote.myTabProperties );
            myFolder.EditorChrome := Form_NewNote.myChrome;
            KeyOptions.NodeNameHistory := Form_NewNote.myNodeNameHistory;
            with myFolder do begin
              SetTreeProperties( Form_NewNote.myTreeProperties );
              TreeChrome := Form_NewNote.myTreeChrome;
            end;
            if ActiveFolder <> nil then
               myFolder.FEditorInfoPanelHidden:= ActiveFolder.FEditorInfoPanelHidden;
          end;
        finally
          Form_NewNote.Free;
        end;
      end;

      if assigned( myFolder ) then begin
        ActiveFile.AddFolder( myFolder );
        App.ShowInfoInStatusBar(GetRS(sFld21));
        try
          with Form_Main do begin
             CreateVCLControlsForFolder( myFolder );
             SetUpVCLControls( myFolder );
             AddToFileManager( ActiveFile.FileName, ActiveFile ); // update manager (number of notes has changed)
          end;

        finally
          ActiveFile.Modified := ( not DefaultFolder );
          TTab95Sheet(myFolder.TabSheet).TabVisible := true; // was created hidden
        end;

        myFolder.TreeUI.NewNode(tnTop, nil, '', true );

        App.ActivateFolder(myFolder);
        if CanFocus then
           myFolder.SetFocusOnNoteEditor;

      end;

    except
      on E : Exception do
      begin
        {$IFDEF KNT_DEBUG}
         Log.Add( 'Exception in NewKntFolder: ' + E.Message );
        {$ENDIF}
         App.ErrorPopup(E);
      end;
    end;

  finally
    Form_Main.Timer.Enabled := TimerWasEnabled;
    ActiveFile.IsBusy := FileWasBusy;
    ActiveFile.Modified := true;
    result := assigned( myFolder );
   {$IFDEF KNT_DEBUG}
    if assigned( myFolder ) then
      Log.Add( 'Added new folder: ' + myFolder.Name )
    else
      Log.Add( 'New folder NOT added.' );
   {$ENDIF}
  end;
end; // NewKntFolder


class procedure TKntFolder.DeleteKntFolder;
var
  TabIdx : integer;
  Folder: TKntFolder;
begin
  with Form_Main do begin
      if ( not HaveKntFolders( true, true )) then exit;
      Folder:= ActiveFolder;
      if ( not assigned( Folder )) then exit;
      if FolderIsReadOnly( Folder, true ) then exit;

      if KeyOptions.ConfirmTabDelete then begin
	       if (App.DoMessageBox( Format(GetRS(sFld22), [RemoveAccelChar( Folder.Name )]), mtWarning, [mbYes, mbNo], def2 ) <> mrYes ) then
            exit;
      end;

      try
        TabIdx := Folder.TabSheet.TabIndex;
        DestroyVCLControlsForFolder(Folder, true);
        ActiveFile.DeleteFolder(Folder);
        AddToFileManager( ActiveFile.FileName, ActiveFile ); // update manager (number of notes has changed)

      finally
          App.FolderDeleted(Folder, TabIdx);
          App.ShowInfoInStatusBar(GetRS(sFld24));
      end;
  end;
end; // DeleteKntFolder


class procedure TKntFolder.CreateNewKntFolder;
begin
  if assigned(ActiveFolder) then
     ActiveFolder.SaveEditorToDataModel;
  if TKntFolder.NewKntFolder( false, true ) then begin
    Application.ProcessMessages;
    if KeyOptions.RunAutoMacros then
       ExecuteMacro( _MACRO_AUTORUN_NEW_TREE, '' );
  end;
end; // CreateNewKntFolder


class procedure TKntFolder.RenameKntFolder;
var
  Form_NewNote : TForm_NewKntFolder;
begin
  with Form_Main do begin
      if ( not HaveKntFolders( true, true )) then exit;
      if ( not assigned( ActiveFolder )) then exit;
      if FolderIsReadOnly(ActiveFolder, true) then exit;

      Form_NewNote := TForm_NewKntFolder.Create( Form_Main );
      try
        with Form_NewNote do begin
          TAB_CHANGEABLE := false;
          ShowHint := KeyOptions.ShowTooltips;
          myTabProperties.Name := ActiveFolder.Name;
          myTabProperties.ImageIndex := ActiveFolder.ImageIndex;
          myTabNameHistory := KeyOptions.TabNameHistory;
          myHistoryCnt := FindOptions.HistoryMaxCnt;
          Button_Properties.Enabled := false;
          Button_Properties.Visible := false;
        end;
        if ( Form_NewNote.ShowModal = mrOK ) then begin
          KeyOptions.TabNameHistory := Form_NewNote.myTabNameHistory;
          ActiveFile.Modified := true;
          ActiveFolder.Name := Form_NewNote.myTabProperties.Name;
          ActiveFolder.ImageIndex := Form_NewNote.myTabProperties.ImageIndex;
          StatusBar.Panels[PANEL_HINT].Text := GetRS(sFld25);
        end;

      finally
        Form_NewNote.Free;
        ActiveFile.Modified := true;
      end;
  end;
end; // RenameKntFolder


class procedure TKntFolder.EditKntFolderProperties( const PropertiesAction : TPropertiesAction );
var
  Form_Defaults : TForm_Defaults;
  i : integer;
  TreeLayoutChanged : boolean;
  oldIconKind : TNodeIconKind;
  oldShowCheckboxes : boolean;
  oldHideChecked: boolean;      // [dpv]
  oldPlainText: boolean;
  EnsuredPlainText: boolean;
  myFile:   TKntFile;
  myFolder: TKntFolder;
  F: TKntFolder;
  NewPropertiesAction : TPropertiesAction;
  TreeUI: TKntTreeUI;
  ChangeInQL, ChangeInEL, Note_RefreshNeeded, Note_ResetMECustomizNeeded, Note_ReloadNeeded: boolean;
  ActiveNoteInQL: boolean;


  procedure CheckChangesInNoteAdvOptions;
  var
    pnl: TNEntriesMainPanel;

  begin
    ChangeInQL:= false;
    ChangeInEL:= false;
    Note_RefreshNeeded:= false;
    Note_ResetMECustomizNeeded:= false;
    Note_ReloadNeeded:= false;

    with Form_Defaults do begin

       for pnl := Low(pnl) to High(pnl) do begin
          if not myNoteAdvOptions.DefaultEnabledForQL[pnl] and (myFolder.NoteAdvOptions.DefaultUseForQL[pnl] = pnuHidePanel) then continue;

          if (myNoteAdvOptions.DefaultEnabledForQL[pnl] <> myFolder.NoteAdvOptions.DefaultEnabledForQL[pnl]) or
             (myNoteAdvOptions.DefaultUseForQL[pnl] <> myFolder.NoteAdvOptions.DefaultUseForQL[pnl]) or
             (myNoteAdvOptions.LinkedTagsForQL[pnl] <> myFolder.NoteAdvOptions.LinkedTagsForQL[pnl])      then begin
             ChangeInQL:= true;
             break;
          end;
       end;

       for pnl := Low(pnl) to High(pnl) do begin
          if not myNoteAdvOptions.DefaultEnabledForEL[pnl] and (myFolder.NoteAdvOptions.DefaultUseForEL[pnl] = pnuHidePanel) then continue;

          if (myNoteAdvOptions.DefaultEnabledForEL[pnl] <> myFolder.NoteAdvOptions.DefaultEnabledForEL[pnl]) or
             (myNoteAdvOptions.DefaultUseForEL[pnl] <> myFolder.NoteAdvOptions.DefaultUseForEL[pnl]) or
             (myNoteAdvOptions.LinkedTagsForEL[pnl] <> myFolder.NoteAdvOptions.LinkedTagsForEL[pnl])      then begin
             ChangeInEL:= true;
             break;
          end;
       end;

       if UpdatedMECustomization then
          Note_ResetMECustomizNeeded:= true;

       if MECustomizationRestoreDefaults or
          (myNoteAdvOptions.FirstLinesOfText_MaxLength <> myFolder.NoteAdvOptions.FirstLinesOfText_MaxLength) or
          (myNoteAdvOptions.FirstLinesOfText_MaxLines  <> myFolder.NoteAdvOptions.FirstLinesOfText_MaxLines)       then
          Note_RefreshNeeded:= true;

       if MECustomizationRestoreDefaults or
          (myNoteAdvOptions.EditorInfoBarPos        <> myFolder.NoteAdvOptions.EditorInfoBarPos) or
          (myNoteAdvOptions.EnableAdvEditionInSingleEntryNotes <> myFolder.NoteAdvOptions.EnableAdvEditionInSingleEntryNotes) or
          (myNoteAdvOptions.ShowNewestEntryAtStartup           <> myFolder.NoteAdvOptions.ShowNewestEntryAtStartup)  then
          Note_ReloadNeeded:= true;

    end;

  end;


begin
  myFile:= ActiveFile;
  myFolder:= ActiveFolder;

  with Form_Main do begin
      if (PropertiesAction = propThisFolder ) and (not assigned(myFolder)) then exit;

      TreeLayoutChanged := false;

      Form_Defaults := TForm_Defaults.Create( Form_Main );

      oldIconKind := niStandard;
      oldShowCheckboxes := false;

      try
       TagMng.OfferTagSelectorInModalForm(True, Form_Defaults);

        with Form_Defaults do begin
          ShowHint := KeyOptions.ShowTooltips;
          Action := PropertiesAction;
          DefaultsFN := DEF_FN;
          myTabNameHistory := KeyOptions.TabNameHistory;
          myNoteIsReadOnly := (( PropertiesAction = propThisFolder ) and FolderIsReadOnly( myFolder, false ));

          myNodeNameHistory := KeyOptions.NodeNameHistory;

          myCurrentFileName:= '';
          if assigned(myFile) and (myFile.FileName <> '') then
             myCurrentFileName := ExtractFilename( myFile.FileName );


          case PropertiesAction of
            propThisFolder : begin

              myEditorChrome := myFolder.EditorChrome;
              myFolder.GetTabProperties( myTabProperties );
              myFolder.GetEditorProperties( myEditorProperties );
              myNoteAdvOptions:= myFolder.NoteAdvOptions;

              myEditorProperties.DefaultZoom:= DefaultEditorProperties.DefaultZoom;    // Just for show it

              // [x] bug workaround: despite the fact that RichEdit has
              // protection against losing styles in RecreateWnd, changing
              // wordwrap HERE still causes all font styles to be lost.
              // I have no time for investigating this anymore, so the
              // wordwrap option is disabled here. It's not needed here
              // anyway, since you can just press Ctrl+W in the editor,
              // which is more convenient and does NOT cause the
              // font style loss.
              {  *1
                 Disabling and hiding the combo did not solve the problem: pressing Ok from the properties
                 of a folder after the state of WordWrap have been changed (in the active node or simply for
                 selecting nodes with different WodWrap state) always caused formatting to be lost. Since version 1.6.5...

              CB_WordWrap.Enabled := false;
              CB_WordWrap.Visible := false;
              }
              CB_WordWrap.Checked:= myEditorProperties.WordWrap;    // *1


              with myFolder do begin

                myInheritBGColor:= KntTreeOptions.InheritNodeBG;
                if KntTreeOptions.InheritNodeBG  and assigned(FocusedNNode) then
                   myEditorChrome.BGColor := GetColor(FocusedNNode.EditorBGColor, EditorChrome.BGColor);

                myTreeChrome := TreeChrome;
                GetTreeProperties( myTreeProperties );
                StartWithEditorTab := ( not TreeUI.Focused );

                oldIconKind := myTreeProperties.IconKind;
                oldShowCheckboxes := myTreeProperties.CheckBoxes;
                oldHideChecked := myTreeProperties.HideChecked;       // [dpv]
              end;
              oldPlainText := ActiveFolder.DefaultPlainText;
            end;

            propDefaults : begin
              StartWithEditorTab := true;

              myEditorChrome := DefaultEditorChrome;
              myTabProperties := DefaultTabProperties;
              myEditorProperties := DefaultEditorProperties;

              // this picks the BG color of the current node,
              // rather than DEFAULT BG color for whole folder
              if myCurrentFileName <> '' then
                 mySaveFileDefaults := ( DEF_FN <> OrigDEF_FN );

              myTreeChrome := DefaultTreeChrome;
              myTreeProperties := DefaultTreeProperties;
              myNoteAdvOptions:= DefaultNoteAdvOptions;
            end;

          end;
        end;

        if ( Form_Defaults.ShowModal = mrOK ) then begin

          ActiveNoteInQL:= not ActiveFile.GetNoteIsOnEditingLayout(ActiveNNode.Note);
          with Form_Defaults do begin
            NewPropertiesAction:= Action;        // User can now select the check 'Save as Defaults'

            KeyOptions.TabNameHistory := myTabNameHistory;
            KeyOptions.NodeNameHistory := myNodeNameHistory;


            if (PropertiesAction = propThisFolder) and not myNoteIsReadOnly  then begin
              CheckChangesInNoteAdvOptions;
              if not (ChangeInQL or ChangeInEL) then
                 myFolder.Editor.BeginUpdate;

              try
                TreeUI:= myFolder.TreeUI;
                myFolder.Modified:= True;

                myFolder.SetTabProperties( myTabProperties, not (NewPropertiesAction = propDefaults));
                myFolder.SetEditorProperties( myEditorProperties );
                myFolder.EditorChrome := myEditorChrome;
                myFolder.NoteAdvOptions:= myNoteAdvOptions;

                // reflect changes in controls
                UpdateEditor (myFolder.Editor, myFolder, true);
                myFolder.UpdateTabSheet;
                Form_Main.TB_Color.AutomaticColor := myEditorChrome.Font.Color;      // 'Default' color in Color picker control


                with myFolder do begin
                  // this will apply the selected BG color to current NODE
                  // besides setting the new default BG color for whole NOTE.
                  if KntTreeOptions.InheritNodeBG  and assigned(FocusedNNode) then begin
                    FocusedNNode.EditorBGColor := myFolder.EditorChrome.BGColor;
                    myFolder.Editor.Color := myFolder.EditorChrome.BGColor;
                  end;

                  TreeLayoutChanged := ( VerticalLayout <> myTreeProperties.VerticalLayout );
                  SetTreeProperties( myTreeProperties );
                  TreeChrome := myTreeChrome;
                end;

                // update changes to tree control
                if ( oldIconKind <> myTreeProperties.IconKind ) then
                   TreeUI.ShowOrHideIcons;
                if ( oldShowCheckboxes <> myTreeProperties.CheckBoxes ) then
                   TreeUI.ShowOrHideCheckBoxes;

                if ( oldHideChecked <> myTreeProperties.HideChecked ) then    // [dpv]
                   if myTreeProperties.HideChecked then
                      TreeUI.HideChildNodesUponCheckState (nil, True)
                   else
                      TreeUI.ShowNonFilteredNodes(nil);

                TreeUI.UpdateTreeChrome;
                TreeUI.UpdateTreeColumns;

                if ChangeInQL or ChangeInEL or Note_ResetMECustomizNeeded or Note_ReloadNeeded then
                   myFolder.NoteUI.SaveToDataModel;

                if Note_ResetMECustomizNeeded then begin
                   myFolder.ResetMEPanelsCustomiz;
                   if Note_ReloadNeeded then
                      myFolder.NoteUI.ClearFilterInfoInAllEntries;
                end;

                if ChangeInQL or ChangeInEL then begin
                   if ChangeInQL then
                      myFolder.DeleteNNodesUIConfig(true);
                   if ChangeInEL then
                      myFolder.DeleteNNodesUIConfig(false);

                   if (ChangeInQL and ActiveNoteInQL) or (ChangeInEL and not ActiveNoteInQL) then
                      myFolder.NoteUI.LoadFromNNode(ActiveNNode, false, neLastLayout);
                end
                else
                if Note_ReloadNeeded then
                   myFolder.NoteUI.LoadFromNNode(ActiveNNode, false, neLastLayout)
                else
                if Note_RefreshNeeded then
                   myFolder.NoteUI.RefreshHeaderOfEntries(nil)
                else
                   SetBGColorInEditor(myFolder.Editor, ActiveNNode, myFolder, myFolder.Editor.MultiEntry);

                ActiveFolder.EditorInfoPanelHidden := ActiveFolder.EditorInfoPanelHidden;   // Reconsider the height of the reduced Bx panels, if any

              finally
                if not (ChangeInQL or ChangeInEL) then
                   myFolder.Editor.EndUpdate;
              end;
            end;

            if ApplyTreeChromeToAllFolders and HaveKntFolders( false, true ) then begin
                for i := 0 to myFile.FolderCount -1 do begin
                   F:= myFile.Folders[i];
                   if ((PropertiesAction = propThisFolder) and (F = myFolder)) or (F.ReadOnly) then
                       continue;
                   F.Modified:= True;
                   F.TreeChrome := myTreeChrome;
                   F.TreeUI.UpdateTreeChrome;
                   F.TreeUI.UpdateTreeColumns;
                end;
            end;


            if (PropertiesAction = propDefaults) or (NewPropertiesAction = propDefaults) then begin

                // must update all richedits and trees with the modified EditorOptions and TreeOptions:
                if HaveKntFolders( false, true ) then begin
                    for i := 0 to myFile.FolderCount -1 do begin
                       F:= myFile.Folders[i];
                       F.Editor.WordSelection := EditorOptions.WordSelect;
                       F.Editor.UndoLimit := EditorOptions.UndoLimit;
                       F.TreeUI.UpdateTreeOptions;
                    end;
                end;

                DefaultEditorChrome := myEditorChrome;
                DefaultEditorProperties := myEditorProperties;
                DefaultNoteAdvOptions:= myNoteAdvOptions;
                DefaultTabProperties := myTabProperties;
                DEFAULT_NEW_FOLDER_NAME := DefaultTabProperties.Name;

                DefaultTreeChrome := myTreeChrome;
                DefaultTreeProperties := myTreeProperties;

                if mySaveFileDefaults then
                   DEF_FN := myFile.FileName + ext_DEFAULTS

                else begin
                  // if mySaveFileDefaults was true before, and is now false, delete the file-specific .def file
                  if DEF_FN <> OrigDEF_FN then
                     deletefile( DEF_FN );
                  DEF_FN := OrigDEF_FN;
                end;

                SaveDefaults;
            end;
          end;

          if myFolder <> nil then
             myFolder.NoteUI.RestoreZoomGoal;

        end;

      finally
        TagMng.OfferTagSelectorInModalForm(false, nil);
        if myFolder <> nil then
           myFolder.Editor.UpdateCursorPos;
        UpdateFolderDisplay;
        Form_Defaults.Free;
      end;

      if TreeLayoutChanged then begin
        screen.Cursor := crHourGlass;
        Pages.OnChange := nil;
        try
          myFolder.TreeWidth := 0;
          myFolder.SaveEditorToDataModel;
          myFolder.Editor.Clear;
          myFolder.UpdateLoadingLevels;
          DestroyVCLControlsForFolder( myFolder, false );
          CreateVCLControlsForFolder( myFolder );
          myFolder.LoadEditorFromNNode(myFolder.FocusedNNode, False);
          SetUpVCLControls( myFolder );
          FocusActiveKntFolder;
        finally
          screen.Cursor := crDefault;
          Pages.OnChange := PagesChange;
        end;

      end;

  end;

end; // EditKntFolderProperties




//=======================================================================
//  TKntFolder
//=======================================================================

// Create / Destroy  =========================================

{$REGION Create / Destroy }

constructor TKntFolder.Create (KntFile: TObject);
begin
  inherited Create;

  FKntFile:= KntFile;

  FTabSheet := nil;
  FSavedTabIndex := 0;
  FName := DEFAULT_NEW_FOLDER_NAME;
  FID := 0;
  FVisible := true;
  FReadOnly := false;
  FDefaultPlainText := false;
  FInfo := 0;
  FImageIndex := -1;
  FDateCreated := now;
  FModified := false;
  InitializeChrome( FEditorChrome );

  FWordWrap := false;
  FURLDetect := true;
  FTabSize := DEF_TAB_SIZE;
  FUseTabChar := false;
  FIsInsertMode := true;
  FZoomGoal:= DefaultEditorProperties.DefaultZoom;

  FHistory := TKNTHistory.Create;


  FSplitter := nil;
  FTV := nil;
  FTreeWidth := 0; // flag, so that default width will be used
  FTreeMaxWidth:= 0;
  FIconKind := niStandard;
  FCheckboxes := false;
  FTreeHidden := false;
  FHideCheckedNodes:= false;
  FPosDateCol:= -1;
  FPosFlaggedCol:= -1;
  FFocusMemory := focTree; // initially focus tree
  FSavedSelectedIndex := -1;
  //FAutoNumberNotes := false;
  FVerticalLayout := false;
  InitializeChrome( FTreeChrome );
  NoteAdvOptions.Initialize();
  FDefaultNoteName := DEFAULT_NEW_NOTE_NAME;
  fNNodes := TNoteNodeList.Create;
  fNNodesUIConfig := TNNodeUIConfigList.Create;
  FLoadingLevels:= TIntegerList.Create;
  FEditorInfoPanelHidden:= false;

 {$IF Defined(DEBUG) AND Defined(KNT_DEBUG)}
 {
  // Example ***
  var Tags1, Tags2: TNoteTagArray;
  SetLength(Tags1, 1);
  if TKntFile(FKntFile).NoteTags.Count = 0 then
     TKntFile(FKntFile).AddNTag('ToDO', 'TEST');
  Tags1[0]:= TKntFile(FKntFile).NoteTags[0];
  NoteAdvOptions.DefaultUseForQL[pnTL]:= pnuShowTagLinkedEntries;
  NoteAdvOptions.LinkedTagsForQL[pnTL]:= Tags1;
  NoteAdvOptions.DefaultUseForQL[pnBL] := pnuShowSelectedEntry;
  NoteAdvOptions.DefaultUseForQL[pnCenter] := pnuShowAllEntries;

  NoteAdvOptions.DefaultUseForEL[pnTL] := pnuShowTagLinkedEntries;
  NoteAdvOptions.DefaultUseForEL[pnCenter] := pnuShowSelectedEntry;
  NoteAdvOptions.DefaultUseForEL[pnBL] := pnuShowAllEntries;
  NoteAdvOptions.LinkedTagsForEL[pnTL]:= Tags1;

  SetLength(Tags2, 1);
  if TKntFile(FKntFile).NoteTags.Count <= 1 then
     TKntFile(FKntFile).AddNTag('BUG', 'TEST');
  Tags2[0]:= TKntFile(FKntFile).NoteTags[1];
  NoteAdvOptions.DefaultUseForEL[pnTR] := pnuShowTagLinkedEntries;
  NoteAdvOptions.LinkedTagsForEL[pnTR]:= Tags2;
}
{$ENDIF}

end; // CREATE


destructor TKntFolder.Destroy;
var
  i: integer;
  NNode: TNoteNode;
  ClosingFile: boolean;

begin
  AlarmMng.RemoveAlarmsOfFolder(Self, false);

  try
    ClosingFile:= TKntFile(KntFile).IsBusy;
    FHistory.Free;
    if fNNodes <> nil then begin

       for i := 0 to fNNodes.Count-1 do begin
          NNode:= fNNodes[i];
          if NNode = nil then continue;

          if not ClosingFile then begin         // Closing the file -> IsBusy=True -> TKntTreeUI.Destroy -> TV.OnFreeNode:= nil
             NNode.Note.RemoveNNode(NNode);
             if NNode.Note.NumNNodes = 0 then
                TKntFile(KntFile).DeleteNote(NNode.Note);
          end;

          NNode.Free;
       end;

       fNNodes.Free;
    end;

    if fNNodesUIConfig <> nil then begin
       for i := 0 to fNNodesUIConfig.Count-1 do
           fNNodesUIConfig[i].Free;
       fNNodesUIConfig.Free;
    end;


  except
  end;

  inherited Destroy;
end;

{$ENDREGION }


// Folder properties  =========================================

{$REGION Folder properties }

procedure TKntFolder.UpdateTabSheet;
begin
  with FTabSheet do begin
    Caption := FName;
    ImageIndex := FImageIndex;
  end;
end;

procedure TKntFolder.SetTabProperties( const aProps : TFolderTabProperties; UpdateName: boolean= True);
begin
  if UpdateName then
     FName := aProps.Name;
  FImageIndex := aProps.ImageIndex;
  RTL := aProps.RTL;
  Modified := true;
end;


procedure TKntFolder.GetTabProperties( var aProps : TFolderTabProperties );
begin
  aProps.ImageIndex := FImageIndex;
  aProps.Name := FName;
  aProps.RTL := FRTL;
end;


procedure TKntFolder.SetTabSheet( ATabSheet : TTab95Sheet );
begin
  if ( ATabSheet <> FTabSheet ) then
    FTabSheet := ATabSheet;
end;


function TKntFolder.GetEditor: TKntRichEdit;
begin
   Result:= NoteUI.Editor;
end;

procedure TKntFolder.SetNoteUI( ANoteUI : INoteUI );
begin
   fNoteUI:= ANoteUI;
   if fNoteUI <> nil then
      fNoteUI.SetInfoPanelHidden(FEditorInfoPanelHidden);
end;

procedure TKntFolder.SetTreeUI(tree: TKntTreeUI);
begin
   fTreeUI:= tree;
   fTV:= fTreeUI.TV;
   fTV.NodeDataSize := SizeOf(TNoteNode);
end;


procedure TKntFolder.SetName( AName : TNoteNameStr );
begin
  AName := trim( AName );
  if (( FName = AName ) or ( AName = '' )) then exit;
  FName := copy( AName, 1, TABNOTE_NAME_LENGTH );
  Modified := true;
  if _ALLOW_VCL_UPDATES and assigned( FTabSheet ) then FTabSheet.Caption := FName;
end;


procedure TKntFolder.SetID( ID : Cardinal );
begin
  if ( FID = 0 ) then
    FID := ID;
  // otherwise, never allow the ID to be changed
end;


procedure TKntFolder.SetReadOnly( AReadOnly : boolean );
begin
  if ( AReadOnly <> FReadOnly ) then
  begin
    FReadOnly := AReadOnly;
    Modified := true;

    if _ALLOW_VCL_UPDATES then begin
        if TreeUI <> nil then TreeUI.ReadOnly:= AReadOnly;
        if assigned( NoteUI ) then NoteUI.SetReadOnly(FReadOnly);
    end;

    App.FolderPropertiesModified(Self);
    if NoteUI <> nil then
       App.EditorPropertiesModified(NoteUI.Editor);
  end;
end;


procedure TKntFolder.SetRTL( RTL : boolean );
var
  BiDiMode: TBiDiMode;
begin
  if ( RTL <> FRTL ) then begin
    FRTL := RTL;
    Modified := true;

    TreeUI.ApplyBiDiMode;
    App.FolderPropertiesModified(Self);

    if NoteUI <> nil then begin
       BiDiMode:= bdLeftToRight;
       if RTL then
          BiDiMode:= bdRightToLeftNoAlign;
       NoteUI.Editor.BiDiMode:= BiDiMode;
       App.EditorPropertiesModified(NoteUI.Editor);
    end;
  end;
end;


procedure TKntFolder.SetDefaultPlainText( APlainText : boolean );
begin
  if ( APlainText <> FDefaultPlainText ) then begin
    FDefaultPlainText := APlainText;
    Modified := true;

    App.FolderPropertiesModified(Self);
    if NoteUI <> nil then
       App.EditorPropertiesModified(NoteUI.Editor);
  end;
end;


function TKntFolder.GetModified : boolean;
begin
  result := FModified;
end;


procedure TKntFolder.SetModified( AModified : boolean );
begin
  if FModified = AModified then exit;

  FModified := AModified;
  if AModified then
     TKntFile(KntFile).Modified:= True;
end;


function TKntFolder.GetTabIndex: integer;
begin
   Result:= -1;
   if assigned( FTabSheet ) then
     Result:= FTabSheet.TabIndex;
end;


procedure TKntFolder.SetTabIndex( ATabIndex : integer );
begin
  if ( TabIndex = ATabIndex ) then exit;
  if _ALLOW_VCL_UPDATES and assigned( FTabSheet ) then
    FTabSheet.PageIndex := ATabIndex;
end;


procedure TKntFolder.SetImageIndex( AImgIdx : integer );
begin
  if ( FImageIndex = AImgIdx ) then exit;
  FImageIndex := AImgIdx;
  if _ALLOW_VCL_UPDATES and assigned( FTabSheet ) then
    FTabSheet.ImageIndex := FImageIndex;
end;


procedure TKntFolder.SetWordWrap( AWordWrap : boolean );
begin
  if ( FWordWrap = AWordWrap ) then exit;
  FWordWrap := AWordWrap;
  Modified := true;
  if _ALLOW_VCL_UPDATES and assigned( NoteUI ) then
    NoteUI.Editor.WordWrap := FWordWrap;
end;


procedure TKntFolder.SetURLDetect( AURLDetect : boolean );
begin
  if ( FURLDetect = AURLDetect ) then exit;
  FURLDetect := AURLDetect;
  Modified := true;
  if _ALLOW_VCL_UPDATES and assigned( NoteUI ) then
    NoteUI.Editor.AutoURLDetect := FURLDetect;
end;


procedure TKntFolder.SetTabSize( ATabSize : byte );
begin
  if ( FTabSize = ATabSize ) then exit;
  FTabSize := ATabSize;
  Modified := true;
  if _ALLOW_VCL_UPDATES and assigned( NoteUI ) then
    NoteUI.Editor.TabSize := FTabSize;
end;

procedure TKntFolder.SetEditorInfoPanelHidden(value: boolean);
begin
   FEditorInfoPanelHidden:= value;
   NoteUI.SetInfoPanelHidden(value);
   Form_Main.MMViewEditorInfoPanel.Checked:= not FEditorInfoPanelHidden;
end;


procedure TKntFolder.UpdateLoadingLevels;
var
   Node: PVirtualNode;
   Level: integer;
begin
   LoadingLevels.Capacity:= NNodes.Count;

   Node := TV.GetFirst;
   while assigned(Node) do begin
      Level:= TV.GetNodeLevel(Node);
      LoadingLevels.Add(Level);
      Node := TV.GetNext(Node);
   end;
end;


{$ENDREGION}



// NNodes: Get by ID, GID, Add, Remove, NodeSelected, ...  =========================================

{$REGION NNodes: Get by ID, GID, Add, Remove, NodeSelected, ...}

function TKntFolder.GetNNode(Node : PVirtualNode): TNoteNode;
begin
  Result:= TreeUI.GetNNode(Node);
end;

function TKntFolder.GetNNodeByID(const aID : Word): TNoteNode;
var
   i: integer;
begin
  for i:= 0 to NNodes.Count-1 do begin
     Result:= NNodes[i];
     if Result.ID = aID then exit;
  end;
  Result:= nil;
end;

function TKntFolder.GetNNodeByGID(const aGID : Cardinal): TNoteNode;
var
   i: integer;
begin
  for i:= 0 to NNodes.Count-1 do begin
     Result:= NNodes[i];
     if Result.GID = aGID then exit;
  end;
  Result:= nil;
end;

function TKntFolder.GetNNodeByNoteName(const aName : string): TNoteNode;
var
   i: integer;
begin
  for i:= 0 to NNodes.Count-1 do begin
     Result:= NNodes[i];
     if Result.NoteName = aName then exit;
  end;
  Result:= nil;
end;


function TKntFolder.GetFocusedNNode : TNoteNode;
begin
  Result:= TreeUI.GetFocusedNNode;
end;



function TKntFolder.AddNNode(NNode: TNoteNode): integer;
begin
   Result:= fNNodes.Add(NNode);
end;

function TKntFolder.RemoveNNode(NNode: TNoteNode): integer;
begin
   Result:= fNNodes.Remove(NNode);
end;



function TKntFolder.AddNewNote(CopyFromNNode: TNoteNode = nil; InheritFromNode: PVirtualNode = nil): TNoteNode;
var
   NNode, InheritFromNNode: TNoteNode;
begin
   NNode:= TKntFile(KntFile).AddNewNote(Self, CopyFromNNode);

   if (CopyFromNNode = nil) and (KntTreeOptions.InheritNodeProperties) and (InheritFromNode <> nil) then begin
      InheritFromNNode := TreeUI.GetNNode(InheritFromNode);

      NNode.Bold :=          InheritFromNNode.Bold;
      NNode.ImageIndex :=    InheritFromNNode.ImageIndex;
      NNode.EditorBGColor := InheritFromNNode.EditorBGColor;
      NNode.NodeColor :=     InheritFromNNode.NodeColor;
      NNode.NodeBGColor :=   InheritFromNNode.NodeBGColor;
      NNode.EditorBGColor := InheritFromNNode.EditorBGColor;
   end;

   if (CopyFromNNode = nil) then
       NNode.Note.Entries[0].IsPlainTXT := Self.DefaultPlainText;     // New created note, with a single entry at first

   Result:= NNode;
end;


function TKntFolder.AddNewNNode(Note: TNote; CopyFromNNode: TNoteNode = nil): TNoteNode;
begin
  Result:= TKntFile(KntFile).AddNewNNode(Note, Self, CopyFromNNode);
end;

function TKntFolder.DeleteNNode(NNode: TNoteNode): integer;
begin
   assert(NNode<>nil);

   Result:= fNNodes.Remove(NNode);
   NNode.Note.RemoveNNode(NNode);
   AlarmMng.RemoveAlarmsOfNNode(NNode, False);
   NoteUI.NNodeDeleted;

   if NNode.Note.NumNNodes = 0 then
      TKntFile(KntFile).DeleteNote(NNode.Note);

   NNode.Free;
   Modified := true;
end;



procedure TKntFolder.NoNodeInTree;
begin
   NoteUI.LoadFromNNode(nil, true, neQueryLayout);
end;


procedure TKntFolder.NodeSelected(const Node: PVirtualNode; const LastNodeSelected: PVirtualNode);
var
  NNode : TNoteNode;
  LocBeforeSelChanged: TLocation;
  LastNNodeFocused: TNoteNode;

begin
   if (not assigned(Node)) then exit;

   NNode:= TreeUI.GetNNode(Node);

   {$IFDEF KNT_DEBUG}
    Log_StoreTick('TKntFolder.NodeSelected (' + NNode.NoteName + ') - BEGIN', 3, +1);
   {$ENDIF}

   // *1 
   // We need to make sure the node belongs to the tree, as it could have moved to another tree.
   // We can check this with 'and TreeUI.TV.NodeBelongsToTree(LastNodeSelected)'
   // This won't be necessary because we're already ensuring, from TKntTreeUI.MoveSubtrees, 
   // that SourceFolder.TreeUI.fLastNodeSelected := nil in that case

   LastNNodeFocused:= nil;
   if (LastNodeSelected <> nil) then    // *1
      LastNNodeFocused:= TreeUI.GetNNode(LastNodeSelected);

   if (not _Executing_History_Jump) and (not _Executing_JumpToKNTLocation_ToOtherNote) then begin
       if LastNNodeFocused <> nil then begin
          // Add to history the location of previous node, before new selection. Editor (and so caret position) has not been changed yet (It is done in this method)
          LocBeforeSelChanged:= nil;
          GetKntLocation (ActiveFolder, LocBeforeSelChanged, false, LastNNodeFocused);
          AddHistoryLocation(Self, false, LocBeforeSelChanged);
       end;
      _LastMoveWasHistory := false;
      UpdateHistoryCommands;
   end;

  LoadEditorFromNNode(NNode, true);

  Log_StoreTick('TKntFolder.NodeSelected - END', 3, -1);

end; // NodeSelected


procedure TKntFolder.NoteNameModified(NNode: TNoteNode);
begin
   if NNode.TVNode <> nil then                         // Name may not have been assigned yet and is being modified
      TV.InvalidateNode(NNode.TVNode);

   if assigned(NoteUI) and (NoteUI.NNode=NNode) then
      NoteUI.ReloadNoteName;
end;


{$ENDREGION}


// NNodes UI Config  =========================================

{$REGION NNodes UI Config }

function TKntFolder.GetNNodeUIConfig(NNode : TNoteNode; QueryLayout: boolean): TNNodeUIConfiguration;
var
  i: integer;
begin
  for i:= 0 to NNodesUIConfig.Count-1 do begin
     Result:= NNodesUIConfig[i];
     if (Result.NNode = NNode) and (Result.FQueryLayout = QueryLayout) then exit;
  end;
  Result:= nil;
end;

function TKntFolder.AddNNodeUIConfig(NNodeUIConfig: TNNodeUIConfiguration): integer;
begin
  Result:= NNodesUIConfig.Add(NNodeUIConfig);
end;


procedure TKntFolder.ResetZoomCurrent(Zoom: integer);
var
  i, j: integer;
begin
  for i:= 0 to NNodesUIConfig.Count-1 do begin
     for j:= 0 to High(NNodesUIConfig[i].PanelsConfig) do
        NNodesUIConfig[i].PanelsConfig[j].ZoomCurrent:= Zoom;
  end;
end;


procedure TKntFolder.DeleteNNodesUIConfig(QueryLayout: boolean);
var
  i: integer;
  Config: TNNodeUIConfiguration;
begin
  for i:= NNodesUIConfig.Count-1 downto 0 do begin
     Config:= NNodesUIConfig[i];
     if (Config.FQueryLayout = QueryLayout) then begin
         NNodesUIConfig.Remove(Config);
         Config.Free;
     end;
  end;
end;

procedure TKntFolder.ResetMEPanelsCustomiz;
var
  i, j: integer;
  pnl: TNEntriesMainPanel;
begin
  for i:= 0 to NNodesUIConfig.Count-1 do begin
     if NNodesUIConfig[i].FQueryLayout then
        NNodesUIConfig[i].InternalSizeRatios:= NoteAdvOptions.SizeRatiosQL
     else
        NNodesUIConfig[i].InternalSizeRatios:= NoteAdvOptions.SizeRatiosEL;

     for j:= 0 to High(NNodesUIConfig[i].PanelsConfig) do begin
        NNodesUIConfig[i].PanelsConfig[j].ClearCustomizeInfo(nil);

        pnl:= NNodesUIConfig[i].PanelsConfig[j].Panel;
        if NNodesUIConfig[i].FQueryLayout then
           NNodesUIConfig[i].PanelsConfig[j].MECustomiz:=  NoteAdvOptions.DefaultMECustomizForQL[pnl]
        else
           NNodesUIConfig[i].PanelsConfig[j].MECustomiz:=  NoteAdvOptions.DefaultMECustomizForEL[pnl];

        if (NNodesUIConfig[i].PanelsConfig[j].SelectedNNode <> nil) and (NNodesUIConfig[i].PanelsConfig[j].SelectedNNode.Note.NumEntries = 1) then
           NNodesUIConfig[i].PanelsConfig[j].MECustomiz.Filter.Enabled:= false;
     end;
  end;

end;


procedure TKntFolder.ClearFilterInfo (NEntry: TNoteEntry);
var
  i, j: integer;
begin
  for i:= 0 to NNodesUIConfig.Count-1 do begin
     for j:= 0 to High(NNodesUIConfig[i].PanelsConfig) do begin
        NNodesUIConfig[i].PanelsConfig[j].ClearCustomizeInfo(NEntry);
     end;
  end;

end;


procedure TKntFolder.GetNNodeUIConfigs(NNode : TNoteNode; var NNodeUIConfigQL: TNNodeUIConfiguration; var NNodeUIConfigEL: TNNodeUIConfiguration);
var
  i: integer;
begin
  NNodeUIConfigQL:= nil;
  NNodeUIConfigEL:= nil;
  for i:= 0 to NNodesUIConfig.Count-1 do begin
     if (NNodesUIConfig[i].NNode = NNode) then begin
        if NNodesUIConfig[i].FQueryLayout then
           NNodeUIConfigQL:= NNodesUIConfig[i]
        else
           NNodeUIConfigEL:= NNodesUIConfig[i];

        if (NNodeUIConfigQL <> nil) and (NNodeUIConfigEL <> nil) then exit;
     end;
  end;
end;


function TKntFolder.SaveNNodesUIConfigToString(NNode : TNoteNode): string;
var
  NNodeUIConfigQL, NNodeUIConfigEL: TNNodeUIConfiguration;

begin
  Result:= '';

  {  Only those TNNodeUIConfiguration objects are saved that contain changes —-relative to the configuration stored in the folder (for a given panel and layout)--
     in the MECustomiz property of any PanelConfig (among the panels currently in use), or in the size ratios of any of the panels.

     For each TNNodeUIConfiguration object, only the field indicating the layout, the size ratio fields, and the MECustomiz properties for each
     PanelConfig are saved. The maximized state of the current panel is not preserved. }

  GetNNodeUIConfigs(NNode, NNodeUIConfigQL, NNodeUIConfigEL);
  if (NNodeUIConfigQL = nil) and (NNodeUIConfigEL = nil) then exit;

  if (NNodeUIConfigQL <> nil) then
     Result:= NNodeUIConfigQL.ToString;

  if (NNodeUIConfigEL <> nil) then begin
     if Result <> '' then
        Result:= Result + #13#10;

     Result:= Result + NNodeUIConfigEL.ToString;
  end;

end;




{$ENDREGION}


// Virtual Notes  =========================================

{$REGION Virtual Notes }

function TKntFolder.CheckVirtualNote (Node: PVirtualNode): boolean;
var
   Note: TNote;
begin
  Result:= false;
  if (Node = nil ) then exit;
  Note:= TreeUI.GetNNode(Node).Note;
  if (ActiveFile.EncryptedContentMustBeHidden and Note.IsEncrypted) then begin
     App.WarningPopup(GetRS(sEdt52));
     exit;
  end;
  Result:= Note.IsVirtual;
  if not Result then
     App.ErrorPopup(Format(GetRS(sFld47), [Note.Name]));
end;


procedure TKntFolder.VirtualNoteRefresh (const DoPrompt : boolean);
var
  Node: PVirtualNode;
  Note : TNote;

begin
  Node:= TV.FocusedNode;
  if not CheckVirtualNote (Node) then exit;

  Note:= TreeUI.GetNNode(Node).Note;

  if Note.Modified then begin
    if ( App.DoMessageBox(Format(GetRS(sFld42) + GetRS(sFld40), [Note.Name, ExtractFilename( Note.VirtualFN )] ),
                           mtWarning, [mbOK,mbCancel] ) <> mrOK ) then
    exit;
  end
  else
  if DoPrompt then begin
    if (App.DoMessageBox( Format(GetRS(sFld43) + GetRS(sFld40), [Note.Name, ExtractFilename( Note.VirtualFN )] ),
                          mtConfirmation, [mbOK,mbCancel] ) <> mrOK ) then
    exit;
  end;

  try
    try
      Note.LoadVirtualFile;
      Note.Modified:= false;
    except
      on E : Exception do begin
        App.ErrorPopup(E, GetRS(sFld44));
        exit;
      end;
    end;

    try
      NoteUI.ReloadFromDataModel;          // Changes in editor will be ignored
      App.EditorSaved(NoteUI.Editor);      // To ensure synchronization on open linked nodes (if any)
      App.ShowInfoInStatusBar(GetRS(sFld45));
    except
      App.ShowInfoInStatusBar(GetRS(sFld46));
    end;

  finally
    Modified := true;
  end;

end;


procedure TKntFolder.VirtualNoteUnlink;
var
  Node: PVirtualNode;
  Note, NewNote : TNote;
  NNode, NewNNode: TNoteNode;

begin
  Node:= TV.FocusedNode;
  if not CheckVirtualNote (Node) then exit;

  NNode:= TreeUI.GetNNode(Node);
  Note:= NNode.Note;

  if (App.DoMessageBox( Format(GetRS(sFld41), [Note.Name, Note.VirtualFN]),
       mtConfirmation, [mbOK, mbCancel] ) = mrOK ) then begin

     Note.VirtualFN := '';
     Modified := true;

     NoteUI.ConfigureEditor;
     App.FolderPropertiesModified(Self);
     App.EditorPropertiesModified(NoteUI.Editor);
  end;

end;


procedure TKntFolder.VirtualNoteProc(VirtFN : string );
var
  Node : PVirtualNode;
  Note : TNote;
  NNode: TNoteNode;
  oldDlgFilter : string;
  ext : string;
  IsVNError, IsFlushingData, IsChangingFile : boolean;

begin
  Node:= TV.FocusedNode;
  if (Node = nil) then exit;
  if Form_Main.FolderIsReadOnly( Self, true ) then exit;

  NNode:= TreeUI.GetNNode(Node);
  Note:= NNode.Note;
  if (ActiveFile.EncryptedContentMustBeHidden and Note.IsEncrypted) then begin
    App.WarningPopup(GetRS(sEdt52));
    exit;
  end;


  IsFlushingData := false;
  IsChangingFile := false;
  IsVNError := false;

  if (Note.IsVirtual) then begin
    // Already a virtual node. Ask if user wants to change the file with which the node is linked.
    // Do not prompt if there was an error loading the node (in that case, assume the user DOES want to relink the node)

    if Note.HasVNodeError then begin
      IsChangingFile := true;
      IsVNError := true;
    end
    else begin
      if (App.DoMessageBox(Format(GetRS(sFld31), [Note.Name, Note.VirtualFN]), mtConfirmation, [mbOK, mbCancel] ) = mrOK) then
         IsChangingFile := true;
    end;

    if ( not IsChangingFile ) then exit;

  end
  else begin
    // not a virtual node. If it has text, we have to have an additional prompt
    if ( Editor.Lines.Count > 0 ) then begin
      if (App.DoMessageBox(Format(GetRS(sFld32), [Note.Name]), mtConfirmation, [mbOK,mbCancel] ) <> mrOK) then
         exit;
      IsFlushingData := true; // needs a SaveDlg, not an OpenDlg
    end;

  end;

  with Form_Main do begin
      if (( ActiveFile.FileFormat = nffEncrypted ) and ( not App.Virtual_UnEncrypt_Warning_Done )) then begin
        if ( App.DoMessageBox(GetRS(sFld33), mtWarning, [mbYes,mbNo]) <> mrYes ) then exit;
        App.Virtual_UnEncrypt_Warning_Done := true;
      end;

      if ( VirtFN = '' ) then begin

        if IsFlushingData then begin
           // use SaveDlg
           oldDlgFilter := SaveDlg.Filter;
           SaveDlg.Filter := FILTER_RTFFILES + '|' + FILTER_TEXTFILES + '|' + FILTER_HTMLFILES + '|' + GetRS(FILTER_ALLFILES);
           SaveDlg.Title := GetRS(sFld34);
           SaveDlg.Filename := Note.Name;

           try
             if ( not SaveDlg.Execute ) then exit;
           finally
             SaveDlg.Filter := oldDlgFilter;
           end;
           VirtFN := SaveDlg.FileName;
           if (ExtractFileExt(VirtFN) = '') then
              VirtFN := VirtFN + ext_RTF;
        end
        else begin
           // use OpenDlg
           oldDlgFilter := OpenDlg.Filter;
           OpenDlg.Filter := FILTER_RTFFILES + '|' + FILTER_TEXTFILES + '|' + FILTER_HTMLFILES + '|' + GetRS(FILTER_ALLFILES);
           OpenDlg.Title := GetRS(sFld34);
           if IsVNError then
             OpenDlg.Filename := copy( Note.VirtualFN, 2, length( Note.VirtualFN ))
           else
             OpenDlg.Filename := Note.VirtualFN;

           try
             if ( not OpenDlg.Execute ) then exit;
           finally
             OpenDlg.Filter := oldDlgFilter;
           end;
           VirtFN := OpenDlg.FileName;

        end; // if IsFlushingData
      end; // if ( VirtFN = '' );


      VirtFN := normalFN( VirtFN );

      if directoryexists( VirtFN ) then begin
        // not a file, but a directory - cannot import
        // (user could have drag-dropped a directory, so we must check)
        exit;
      end;

      ext := ExtractFileExt( VirtFN );
      if not ( ExtIsRTF(ext) or ExtIsText(ext) or ExtIsHTML(ext)) then begin
         App.ErrorPopup( GetRS(sFld35));
         exit;
      end;

      // It is not reccommended to link files on virtual media (floppies,
      // CD-ROMs, ZIP drives, etc. So we check.
      if IsDriveRemovable(VirtFN) then begin
        case KntTreeOptions.RemovableMediaVNodes of
          _REMOVABLE_MEDIA_VNODES_DENY : begin
            App.ErrorPopup( Format(GetRS(sFld36),[Extractfiledrive( VirtFN )] ));
            exit;
          end;
          _REMOVABLE_MEDIA_VNODES_WARN : begin
            if ( App.DoMessageBox( Format(GetRS(sFld37),
              [Extractfiledrive( VirtFN )] ), mtWarning, [mbOK,mbCancel]) <> mrOK ) then
                exit;
          end;
          { _REMOVABLE_MEDIA_VNODES_ALLOW or any other value: allow }
        end;
      end;


      // any given file can be linked to a virtual node only once per KNT file. So we must check if the selected file already
      // exists as a virtual node in the currently open KNT file.
      // Yes, it is possible to create one or more nodes linked to that virtual node
      if ActiveFile.GetVirtualNoteByFileName( Note, VirtFN ) <> nil then begin
        App.ErrorPopup(GetRS(sFld38));
        exit;
      end;



      Editor.BeginUpdate;
      try
        try

          if IsChangingFile then begin
            // Node must save its existing data first:
            if not IsVNError then begin
              NoteUI.SaveToDataModel;
              Note.SaveVirtualFile;
            end;
            // now clear the editor
            Editor.Clear;
            Editor.ClearUndo;
          end;

          Note.VirtualFN := VirtFN;

          if IsFlushingData then begin
            NoteUI.SaveToDataModel;
            Note.SaveVirtualFile;
          end
          else begin
            Note.LoadVirtualFile;
            App.EditorSaved(NoteUI.Editor);  // To ensure synchronization on open linked nodes (if any)
            NoteUI.ReloadFromDataModel;
          end;
          Note.Modified:= false;     // To warn if user edit this editor from this moment

          if ( KntTreeOptions.AutoNameVNodes and ( not IsFlushingData )) then begin
            Note.Name := ExtractFilename( Note.VirtualFN );
            (* [x] ImportFileNamesWithExt ignored for virtual nodes, because it is useful to have extension visible
            if KeyOptions.ImportFileNamesWithExt then
              myNote.Name := ExtractFilename( myNote.VirtualFN )
            else
              myNote.Name := ExtractFilenameNoExt( myNote.VirtualFN );
            *)
          end;

        except
          on E : Exception do begin
            Note.VirtualFN := '';
            App.ErrorPopup(E, GetRS(sFld39));
          end;
        end;

      finally
        Modified := true;
        Editor.Modified := false;
        Editor.EndUpdate;

        TreeUI.TV.InvalidateNode(Node);

        NoteUI.ConfigureEditor;
        App.FolderPropertiesModified(Self);
        App.EditorPropertiesModified(Editor);
      end;
  end;
end;

{$ENDREGION}



// Tree. Chrome and Properties  =========================================

{$REGION Tree Chrome and Properties }

procedure TKntFolder.SetTreeChrome( AChrome : TChrome );
begin
  FTreeChrome := AChrome;
  Modified := true;
end;


procedure TKntFolder.SetTreeProperties( const aProps : TFolderTreeProperties );
begin
  FCheckboxes := aProps.CheckBoxes;
  FIconKind := aProps.IconKind;
  FDefaultNoteName := aProps.DefaultName;
  if FVerticalLayout <> aProps.VerticalLayout then
     FTreeMaxWidth:= -Abs(FTreeMaxWidth);
  FVerticalLayout := aProps.VerticalLayout;
  FHideCheckedNodes := aProps.HideChecked;
  FPosDateCol := aProps.PosDateCol;
  FPosFlaggedCol := aProps.PosFlaggedCol;
end;


procedure TKntFolder.GetTreeProperties( var aProps : TFolderTreeProperties );
begin
  aProps.CheckBoxes := FCheckboxes;
  aProps.IconKind := FIconKind;
  aProps.DefaultName := FDefaultNoteName;
  aProps.VerticalLayout := FVerticalLayout;
  aProps.HideChecked:= FHideCheckedNodes;
  aProps.PosDateCol := FPosDateCol;
  aProps.PosFlaggedCol := FPosFlaggedCol;
end;


procedure TKntFolder.UpdateTree;
begin
    FTV.Color := FTreeChrome.BGColor;
    with FTreeChrome.Font do begin
      fTV.Font.Name := Name;
      fTV.Font.Size := Size;
      fTV.Font.Style := Style;
      fTV.Font.Charset := Charset;
      fTV.Font.Color := Color;
    end;
end;


procedure TKntFolder.SetFocusOnTree;
begin
  try
     TV.SetFocus;
  except
  end;
end;


{$ENDREGION}


// Editor <-> DataStream. Configure, Chrome, Properties, UpdateEditor, ..  ==========================

{$REGION Editor <-> DataStream. Configure, Chrome, Properties, UpdateEditor, .. }

// TODO: We will have to manage the possible multiple entries of a note.
// FOR THE MOMENT we will work with what we will assume is the only entry

procedure TKntFolder.LoadEditorFromNNode(NNode: TNoteNode; SavePreviousContent: boolean; PanelsToLoad: TPanelsToLoad = plAll);
var
  Node: PVirtualNode;
  HintStatusBar: string;
  EnableInsertImg: boolean;

begin
  // PanelsToLoad: See comment *2 in KntFileOpen (kn_NoteFileMng)

  if NNode = nil then exit;

  Log_StoreTick('TKntNoteFolder.LoadEditorFromNNode - BEGIN', 3, +1);

  with Form_Main do begin
      try
        NoteUI.LoadFromNNode(NNode, SavePreviousContent, neLastLayout, false,nil, PanelsToLoad);

        if assigned(NNode) then begin
             Node:= NNode.TVNode;
             if not NNode.IsVirtual then begin
                if (not EditorOptions.TrackStyle) then begin
                  if KntTreeOptions.ShowFullPath then
                    HintStatusBar := TreeUI.GetNodePath(Node, KntTreeOptions.NodeDelimiter, KntTreeOptions.PathTopToBottom)
                  else
                    HintStatusBar := NNode.NodeName(TreeUI);
                end;
             end
             else begin
               if (not EditorOptions.TrackStyle) and not (ActiveFile.EncryptedContentMustBeHidden and NNode.Note.IsEncrypted) then
                 HintStatusBar := GetRS(sFld01) + NNode.Note.VirtualFN;
             end;
             TVCheckNode.Checked := Node.CheckState.IsChecked;
             TVBoldNode.Checked :=  NNode.Bold;
             TVChildrenCheckbox.Checked:= NNode.ChildrenCheckbox;

             EnableInsertImg:= not NoteUI.Editor.ReadOnly and NoteUI.Editor.SupportsImages;
             MMInsertPicture.Enabled:= EnableInsertImg;
             MMInsertObject.Enabled:= EnableInsertImg;
             MMInsertLine.Enabled:= EnableInsertImg;
             MMInsertTable.Enabled:= EnableInsertImg;

             UpdateAlarmStatus;
             UpdateShowImagesState;
        end
        else
            HintStatusBar:= '';

        App.ShowInfoInStatusBar(HintStatusBar);
        Log_StoreTick('TKntNoteFolder.LoadEditorFromNNode - END', 3, -1);

      except
        On E : Exception do begin
          App.ErrorPopup(E);
          exit;
        end;
      end;
  end;

end;


procedure TKntFolder.ReloadEditorFromDataModel(SavePreviousContent: boolean= true);
begin
   if SavePreviousContent then
      NoteUI.SaveToDataModel;
   NoteUI.ReloadFromDataModel;
end;


procedure TKntFolder.SaveEditorToDataModel;
begin
  NoteUI.SaveToDataModel;
end;



procedure TKntFolder.SetFocusOnNoteEditor;
begin
  try
     NoteUI.SetFocusOnEditor;
  except
  end;
end;


procedure TKntFolder.SetEditorChrome( AChrome : TChrome );
begin
  FEditorChrome := AChrome;
  Modified := true;
end; // SetEditorChrome


procedure TKntFolder.SetEditorProperties( const aProps : TFolderEditorProperties );
begin
  FDefaultPlainText := aProps.PlainText;
  FTabSize := aProps.TabSize;
  FURLDetect := aProps.URLDetect;
  FUseTabChar := aProps.UseTabChar;
  FWordWrap := aProps.WordWrap;
  FTagSelectorDisabled := aProps.TagSelectorDisabled;
  Modified := true;
end; // SetEditorProperties


procedure TKntFolder.GetEditorProperties( var aProps : TFolderEditorProperties );
begin
  aProps.PlainText := FDefaultPlainText;
  aProps.TabSize := FTabSize;
  aProps.URLDetect := FURLDetect;
  aProps.UseTabChar := FUseTabChar;
  aProps.WordWrap := FWordWrap;
  aProps.TagSelectorDisabled := FTagSelectorDisabled;
end; // GetEditorProperties



{$ENDREGION}



// TextPlain  =========================================

{$REGION TextPlain }

procedure InitializeTextPlain_Compare(NEntry: TNoteEntry; RTFAux: TAuxRichEdit); forward;
procedure InitializeTextPlain_Compare_RTF(NEntry: TNoteEntry; RTFAux: TAuxRichEdit);  forward;

function InitializeTextPlain(NEntry: TNoteEntry; RTFAux: TAuxRichEdit): boolean;
var
  AStr: AnsiString;
  Str: String;
//Ok: Integer;

begin
    Result:= False;  // Initialization was required?
//  Ok:= 1;

    if NEntry.TextPlain = '' then begin
       if NEntry.IsPlainTXT then begin
         AStr:= MemoryStreamToString(NEntry.Stream);
         Str:= TryUTF8ToUnicodeString(AStr);
         Str:= StringReplace(Str, #13#10, #13, [rfReplaceAll]);
         if (Length(Str) > 1) and (Str[1] = #$FEFF)  then      // UTF16_BE_BOM = AnsiString(#$FEFF)
            Delete(Str, 1, 1);
         NEntry.TextPlain:= Str;
       end
       else begin
          LoadStreamInRTFAux (NEntry.Stream, RTFAux);
          NEntry.TextPlain:= RTFAux.TextPlain;
{          if Ok= 2 then
             InitializeTextPlain_Compare_RTF(NEntry, RTFAux);
}
       end;

{
       if NEntry.IsPlainTXT then begin
          LoadStreamInRTFAux (NEntry.Stream, RTFAux);
          NEntry.TextPlain:= RTFAux.TextPlain;
          assert(not (NEntry.IsPlainTXT and (Str <> NEntry.TextPlain)));
          if Ok= 2 then
             InitializeTextPlain_Compare(NEntry, RTFAux);
       end;
}
       Result:= (NEntry.TextPlain <> '');  // If it haven't data, don't count it in TKntFolder.InitializeTextPlainVariables
    end;
end;

function TKntFolder.InitializeTextPlainVariables( nMax: integer; RTFAux: TAuxRichEdit): boolean;
var
  i, j, N: integer;
  NEntry: TNoteEntry;
  LastTick, Tick: integer;

begin
  Result:= false;          // Returns True if all nodes have TextPlain initialized

  N:= 0;
  LastTick:= GetTickCount;
  for i := 0 to NNodes.Count - 1 do  begin

     if (i mod 60) = 0 then begin
        if (MillisecondsIdle <= 450) then Exit;
        Tick:= GetTickCount;
        if Tick - LastTick > 1000 then begin
           Application.ProcessMessages;
           LastTick:= Tick;
        end;
     end;

     for j := 0 to High(NNodes[i].Note.Entries) do begin
        NEntry:= NNodes[i].Note.Entries[j];
        if InitializeTextPlain (NEntry, RTFAux) then
           inc (N);

        if N >= nMax then Exit;
     end;

  end;

  Result:= true;
end;

// myTreeNode must be active node in folder, so that the Editor is showing its content
function PrepareTextPlain(NEntry: TNoteEntry; RTFAux: TAuxRichEdit; ClearRTFAux: boolean= False): string;
begin
   if not CreatingNewEntry then
      App.SaveEditorModifiedWithNEntry(NEntry);

   InitializeTextPlain(NEntry, RTFAux);
   if ClearRTFAux and (RTFAux.TextLength > 0) then
      RTFAux.Clear;
   Result:= NEntry.TextPlain;
end;

function PrepareTextPlain(NEntry: TNoteEntry; ClearRTFAux: boolean= False): string;
var
   RTFAux: TAuxRichEdit;
begin
   RTFAux:= CreateAuxRichEdit;
   try
      Result:= PrepareTextPlain(NEntry, RTFAux, ClearRTFAux);
   finally
      RTFAux.Free;
   end;
end;


procedure InitializeTextPlain_Compare(NEntry: TNoteEntry; RTFAux: TAuxRichEdit);
var
    AStr: AnsiString;
    Tick: integer;
    Total1,Total2,Total3, Total4, Total5: Single;
    i, N: integer;
    LBuffer: TBytes;
    Str1,Str2,Str3,Str4,Str5: String;
    S: string;
    Ok: boolean;

  procedure Wait;
  var
     i, j: NativeInt;
  begin
     j:= 0;
     for i:= 0 to Cardinal.MaxValue div 2 do
        inc(j);
  end;

begin
     Ok:= True;
     N:= 300000;

     Form_Main.Timer.Enabled := false;

     // The first two strings used for comparison contained ANSI text, small in size. The first in UTF8
     // was small, and the second occupied 15481 bytes, with characters in multiple languages, along with Non-Emoji Symbol,
     // with symbols from:
     //   https://www.lennyfacecopypaste.com/text-symbols/square-rectangle.html
     //   https://www.prepressure.com/fonts/basics/emoji-list
     //    ...

     //1:   N:300.000 ->   0,21799 | 1,04700  | utf8:   0,20299 |     11,156
     //2:   N:300.000 -> 374,0697  | -        | utf8: 428,90    | 20.568,9
     //3:   N:300.000 ->   0,125   | 0,42199  | utf8:   0,15600 |      6,85900
     //4:   N:300.000 ->   0,32800 | 1,20299  | utf8:   0,23499 |     10,84399
     //5:   N:300.000 ->   0,20299 | 0,5      | utf8:   0,20299 |      6,43800

     // The most optimal option is the third one, using MemoryStreamToString, TryUTF8ToUnicodeString and StringReplace
     // Compared to it, getting it using RichText, with calls to LoadStreamInRTFAux and RTFAux.TextPlain
     // is many orders of magnitude slower. Almost 3000 times slower:

     //3:   N:300.000 ->      1   | -        | utf8:      1    |        1
     //2:   N:300.000 -> x 2992   | -        | utf8:  x 826    |   x 2998


     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
        AStr:= MemoryStreamToString(NEntry.Stream);
        Str1:= TryUTF8ToUnicodeString(AStr);
        Str1:= StringWithoutLineFeeds(Str1);
     end;
     Total1:= (GetTickCount - Tick)/1000;        // N:300.000 -> 0,21799 | 1,04700  | utf8: 0,20299  | 11,156

     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
       LoadStreamInRTFAux (NEntry.Stream, RTFAux);
       NEntry.TextPlain:= RTFAux.TextPlain;
     end;
     Total2:= (GetTickCount - Tick)/1000;       // N:10.000 -> 12,46899 | ..       | utf8: 14,296699
                                                // N: 1.000 ->   ..     | ..       | utf8: ..         | 68,56300
                                      // .. =>    N:300.000 -> 374,0697 | ..       | utf8: 428,90     | 20568,9
   try
     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
        AStr:= MemoryStreamToString(NEntry.Stream);
        Str3:= TryUTF8ToUnicodeString(AStr);
        Str3:= StringReplace(Str3,#13#10,#13,[rfReplaceAll]);
        if (Length(Str3)>1) and (Str3[1]=#$FEFF)  then      // UTF16_BE_BOM = AnsiString(#$FEFF)
           Delete(Str3,1,1);
     end;
     Total3:= (GetTickCount - Tick)/1000;        // N:300.000 -> 0,125      | 0,42199  | utf8: 0,15600 | 6,85900
   except
    On E: Exception do
       S:= E.Message;
   end;

   try
     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
        SetLength(LBuffer, NEntry.Stream.Size);
        NEntry.Stream.Position:= 0;
        NEntry.Stream.Read(LBuffer[0], NEntry.Stream.Size);
        Str4:= ConvertToUnicodeString(LBuffer);
        Str4:= StringWithoutLineFeeds(Str4);
     end;
     Total4:= (GetTickCount - Tick)/1000;        // N:300.000 -> 0,32800    | 1,20299  | utf8: 0,23499 | 10,84399
   except
    On E: Exception do
       S:= E.Message;
   end;

   try
     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
        SetLength(LBuffer, NEntry.Stream.Size);
        NEntry.Stream.Position:= 0;
        NEntry.Stream.Read(LBuffer[0], NEntry.Stream.Size);
        Str5:= ConvertToUnicodeString(LBuffer);
        Str5:= StringReplace(Str5,#13#10,#13,[rfReplaceAll]);
        if (Length(Str5)>1) and (Str5[1]=#$FEFF)  then      // UTF16_BE_BOM = AnsiString(#$FEFF)
           Delete(Str5,1,1);
     end;
     Total5:= (GetTickCount - Tick)/1000;         // N:300.000 -> 0,20299 | 0,5     | utf8: 0,20299 | 6,43800
   except
    On E: Exception do
       S:= E.Message;
   end;


   if not ((NEntry.TextPlain=Str1) and (str1=Str3) and (str1=Str4) and (str1=Str5)) then
      Ok:= False;

   Form_Main.Timer.Enabled := True;
end;


procedure InitializeTextPlain_Compare_RTF(NEntry: TNoteEntry; RTFAux: TAuxRichEdit);
var
    AStr: AnsiString;
    Tick: integer;
    Total1,Total2,Total3, Total4, Total5: Single;
    i, N: integer;
    Str1,Str2,Str3,Str4,Str5: String;
    S: string;
    Ok: boolean;

  procedure Wait;
  var
     i, j: NativeInt;
  begin
     j:= 0;
     for i:= 0 to Cardinal.MaxValue div 2 do
        inc(j);
  end;

begin
     Ok:= True;
     N:= 100;

     Form_Main.Timer.Enabled := false;
     {
      100 iterations
      The times obtained with LoadStreamInRTFAux are in all cases better than with PutRtfText
      As an optimization, I can see that the use of BeginUpdate and EndUpdate significantly improves the times obtained.
      Among other things, the times obtained with the use of BeginUpdate are more stable, probably without BeginUpdate
      many unnecessary messages are generated whose management by the system can give rise to these variations.

      As an example (Stream size in Bytes -> Times in seconds (several attempts measured)
      Size               Without BeginUpdate                              WITH BeginUpdate
      172                0,015                                            0,016
      1735               0,422 0,406  0,39    (-> x 1,78)                 0,25 0,234  0,2189
      5045               0,5                  (-> x 1,52)                 0,328
     19410               0,594                (-> x 1,584)                0,375
     65152               1,375  2,547         (-> x 1,375 - x 1,94)       1  1,312
     89922               1,562  2,891 2,844   (-> x 1,407 - x 2,20)       1,11  1,313  1,312
    149082               9,235 17,906 17,719  (-> x 1,79  - x 3,176)      5,156  5,637  5,61
     }


     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
        LoadStreamInRTFAux (NEntry.Stream, RTFAux);
        Str1:= RTFAux.TextPlain;
     end;
     Total1:= (GetTickCount - Tick)/1000;

     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     RTFAux.BeginUpdate;
     for i:= 1 to N do begin
        LoadStreamInRTFAux (NEntry.Stream, RTFAux);
        Str2:= RTFAux.TextPlain;
     end;
     RTFAux.EndUpdate;
     Total2:= (GetTickCount - Tick)/1000;


     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
        LoadStreamInRTFAux (NEntry.Stream, RTFAux);
        Str1:= RTFAux.TextPlain;
     end;
     Total3:= (GetTickCount - Tick)/1000;

     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     RTFAux.BeginUpdate;
     for i:= 1 to N do begin
        LoadStreamInRTFAux (NEntry.Stream, RTFAux);
        Str2:= RTFAux.TextPlain;
     end;
     RTFAux.EndUpdate;
     Total4:= (GetTickCount - Tick)/1000;


{
     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
       RTFAux.Clear;
       AStr:= MemoryStreamToString(NEntry.Stream);
       Str3:= TryUTF8ToUnicodeString(AStr);
       RTFAux.PutRtfText(Str3, True);
       Str3:= RTFAux.TextPlain;
     end;
     Total3:= (GetTickCount - Tick)/1000;

     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     for i:= 1 to N do begin
       RTFAux.Clear;
       AStr:= MemoryStreamToString(NEntry.Stream);
       RTFAux.PutRtfText(AStr, True);
       Str4:= RTFAux.TextPlain;
     end;
     Total4:= (GetTickCount - Tick)/1000;

     Sleep(1000);
     Wait;
     Tick:= GetTickCount;
     RTFAux.BeginUpdate;
     for i:= 1 to N do begin
       RTFAux.Clear;
       AStr:= MemoryStreamToString(NEntry.Stream);
       RTFAux.PutRtfText(AStr, True);
       Str5:= RTFAux.TextPlain;
     end;
     RTFAux.EndUpdate;
     Total5:= (GetTickCount - Tick)/1000;
}

  Form_Main.Timer.Enabled := true;

end;


{$ENDREGION }



// Images  =========================================

{$REGION Images }

function TKntFolder.CheckSavingImagesOnMode (ImagesMode: TImagesMode; Stream: TMemoryStream;
                                           ExitIfAllImagesInSameModeDest: boolean = true): TImageIDs;
var
  strRTF: AnsiString;
  ContainsImgIDsRemoved: boolean;
  ContainsImages: boolean;

begin
    Result:= nil;
    if Stream.Size = 0 then exit;

    strRTF:= ImageMng.ProcessImagesInRTF(Stream.Memory, Stream.Size, Self.Name, ImagesMode, '', 0, ContainsImgIDsRemoved, ContainsImages, ExitIfAllImagesInSameModeDest);
    if strRTF <> '' then begin                           // Changes in images must be reflected (=> ContainsImages=true)
       if ImageMng.StorageMode = smEmbRTF then           // If smEmbRTF -> we are calling from UpdateImagesStorageMode (when converting from a different mode to smEmbRTF)
          strRTF:= RemoveKNTHiddenCharactersInRTF(strRTF, hmOnlyImages);

       { *1 : I'm interested in adding a #0 at the end (in nodes/notes with RTF content), so that methods like ProcessImagesInRTF,
          which use the Pos() method directly on the Stream.Memory, always have an end...
          Note: When we execute FEditor.Lines.SaveToStream( FDataStream, Encoding); in the Stream it ends with a #0    }
       Stream.Size:= Length(StrRTF);
       Stream.Position := 0;
       StringToMemoryStream(StrRTF, Stream);
       if (StrRTF[Length(StrRTF)] <> #0) then                // *1
          Stream.WriteData(0);
    end;


    if ImageMng.StorageMode <> smEmbRTF then begin       // If = smEmbRTF =>  fChangingImagesStorage=True

       if ContainsImages then
          Result:= ImageMng.GetImagesIDInstancesFromRTF (Stream);
    end;
end;


function TKntFolder.GetImagesInstances: TImageIDs;
begin
   Result:= NoteUI.GetImagesInstances;
end;

procedure TKntFolder.ReconsiderImageDimensionGoalsOnEditor(Selection: boolean);
begin
   NoteUI.ReconsiderImageDimensionGoalsOnEditor(Selection, ImagesMode)
end;


procedure TKntFolder.SetImagesMode(ImagesMode: TImagesMode; ForceMode: boolean);
var
   RTFIn, RTFOut: AnsiString;
   currentNoteModified, currentFileModified: boolean;
   SS: integer;
   myTreeNode: PVirtualNode;
   RestoreRO: boolean;

begin
    if ForceMode or (FImagesMode <> ImagesMode) then begin
       NoteUI.SetImagesMode(ImagesMode);
       FImagesMode:= ImagesMode;
    end;
end;


procedure TKntFolder.SetImagesMode(ImagesMode: TImagesMode);
begin
   SetImagesMode(ImagesMode, false);
end;



{$ENDREGION}



// Load / Save  =========================================

{$REGION Load / Save }

function TKntFolder.SaveToFile(var tf : TTextFile;
                               ExportingMode: boolean = false;
                               OnlyCurrentNodeAndSubtree: PVirtualNode= nil; OnlyNotHiddenNodes: boolean= false; OnlyCheckedNodes: boolean= false;
                               ExportEncryptedContent: boolean = false;
                               ExportFoundNodes: TNodeList = nil ): integer;
var
  Node : PVirtualNode;
  nodessaved : integer;
  wasmismatch : boolean;
  LastSavedLevel: integer;
  NumNodesToSave: integer;

  procedure SaveNNode(Node: PVirtualNode);
  var
     NNode : TNoteNode;
     Level: integer;
     str: string;

  begin
     NNode:= TreeUI.GetNNode(Node);

     tf.WriteLine( _NF_NNode  );                                   // TNoteNode begins

     // _NoteGID (optionally) and _NodeGID, in this order, are the first fields to save
     if NNode.GID <> NNode.Note.GID then
        tf.WriteLine( _NoteGID + '=' + NNode.Note.GID.ToString );
     tf.WriteLine( _NodeGID + '=' + NNode.GID.ToString );

     if NNode.ID <> 0 then
        tf.WriteLine( _NodeID + '=' + NNode.ID.ToString );

     NNode.UpdateStates(TV);
     if NNode.States <> [] then
        tf.WriteLine(_NodeState + '=' + NNode.StatesToString(fReadOnly));

     Level:= TV.GetNodeLevel(Node);
     if Level <> LastSavedLevel then begin
        tf.WriteLine( _NodeLevel + '=' + Level.ToString );
        LastSavedLevel := Level;
     end;

     if NNode.EditorBGColor <> clNone then
        tf.WriteLine( _NodeEditorBGColor + '=' + ColorToString(NNode.EditorBGColor) );
     if NNode.ImageIndex <> 0 then
        tf.WriteLine( _NodeImageIndex + '=' + NNode.ImageIndex.ToString  );
     if NNode.NodeColor <> clNone then
        tf.WriteLine( _NodeColor + '=' + ColorToString(NNode.NodeColor) );
     if NNode.NodeBGColor  <> clNone then
        tf.WriteLine( _NodeBGColor + '=' + ColorToString(NNode.NodeBGColor) );
     if NNode.NodeFontFace <> '' then
        tf.WriteLine( _NodeFontFace + '=' + NNode.NodeFontFace );

      AlarmMng.SaveAlarms(tf, NNode, Self);

      str:= SaveNNodesUIConfigToString(NNode);
      if str <> '' then
         tf.WriteLine(str, true);


      inc(nodessaved);
  end;

  function SaveNNodes(DoSave: boolean): integer;
  begin
    Result:= 0;

    if not ExportingMode then begin
       Node := TV.GetFirst;
       while assigned(Node) do begin
           inc(Result);
           SaveNNode(Node);
           Node := TV.GetNext(Node);
       end;
    end
    else begin
        // obtain first node
        if OnlyCurrentNodeAndSubtree <> nil then
           Node := OnlyCurrentNodeAndSubtree
        else
           Node := TV.GetFirst;

        while assigned(Node) do begin
          if not ( (OnlyCheckedNodes   and (Node.CheckState <> csCheckedNormal)) or
                   (OnlyNotHiddenNodes and not TV.IsVisible[Node])                     )  then begin
              if ((ExportFoundNodes = nil) or (ExportFoundNodes.IndexOf(Node) >= 0)) and
                 (ExportEncryptedContent or not GetNNode(Node).Note.IsEncrypted )        then begin

                 inc(Result);
                 if DoSave then
                    SaveNNode(Node);
              end;
          end;

          // obtain next node, or bail out if NIL
          Node := TV.GetNext(Node);
          if OnlyCurrentNodeAndSubtree <> nil then begin
              if (OnlyCurrentNodeAndSubtree.NextSibling = Node) then
                 Node := nil;
          end;
        end;

    end

  end;

begin
  nodessaved := 0;

  // sanity check

  wasmismatch := TV.TotalCount <> fNNodes.Count;
  if wasmismatch then begin
	   if (App.DoMessageBox( Format(GetRS(sFld05), [FName,FTV.TotalCount, fNNodes.Count]), mtWarning, [mbYes, mbNo], def1 ) <> mrYes ) then
         raise EKntFolderError.Create(GetRS(sFld07));

  end;

  if ExportingMode then begin
     NumNodesToSave:= SaveNNodes(False);      // False: only count
     if NumNodesToSave = 0 then
        exit;
  end
  else
     NumNodesToSave:= fNNodes.Count;



  if assigned( TV.FocusedNode ) then
     FSavedSelectedIndex := TV.AbsoluteIndex(TV.FocusedNode)
  else
     FSavedSelectedIndex := -1;


  try
     tf.WriteLine( _NF_Folder ); // marks beginning of TKntFolder

     FSavedTabIndex := FTabSheet.PageIndex; // remember tab position

     tf.WriteLine( _FolderName + '=' + FName,  True);
     tf.WriteLine( _FolderID + '=' + FID.ToString  );
     tf.WriteLine( _ImageIndex + '=' + FImageIndex.ToString  );
     tf.WriteLine( _DateCreated + '=' + FormatDateTime( _SHORTDATEFMT + #32 + _LONGTIMEFMT, FDateCreated ) );
     tf.WriteLine( _TabIndex + '=' + FSavedTabIndex.ToString  );
     tf.WriteLine( _TabSize + '=' + inttostr( FTabSize )  );

     // Editor chrome
     tf.WriteLine( _CHBGColor + '=' + ColorToString( FEditorChrome.BGColor )  );
     tf.WriteLine( _CHFontCharset + '=' + inttostr( FEditorChrome.Font.Charset )  );
     tf.WriteLine( _CHFontColor + '=' + ColorToString( FEditorChrome.Font.Color )  );
     tf.WriteLine( _CHFontName + '=' + FEditorChrome.Font.Name  );
     tf.WriteLine( _CHFontSize + '=' + FEditorChrome.Font.Size.ToString  );
     tf.WriteLine( _CHLanguage + '=' + IntToStr(FEditorChrome.Language) );
     tf.WriteLine( _CHFontStyle + '=' + FontStyleToStr( FEditorChrome.Font.Style )  );
     tf.WriteLine( _Flags + '=' + PropertiesToFlagsString  );

     AlarmMng.SaveAlarms(tf, nil, Self);


    // basic tree properties
    tf.WriteLine( _SelectedNode + '=' + FSavedSelectedIndex.ToString );
    tf.WriteLine( _TreeWidth + '=' + FTreeWidth.ToString );
    tf.WriteLine( _TreeMaxWidth + '=' + Abs(FTreeMaxWidth).ToString );
    tf.WriteLine( _DefaultNoteName + '=' + FDefaultNoteName,  True);

    // tree chrome
    tf.WriteLine( _CHTRBGColor + '=' + ColorToString( FTreeChrome.BGColor ) );
    tf.WriteLine( _CHTRFontCharset + '=' + intToStr( FTreeChrome.Font.Charset ) );
    tf.WriteLine( _CHTRFontColor + '=' + ColorToString( FTreeChrome.Font.Color ) );
    tf.WriteLine( _CHTRFontName + '=' + FTreeChrome.Font.Name );
    tf.WriteLine( _CHTRFontSize + '=' + FTreeChrome.Font.Size.ToString );
    tf.WriteLine( _CHTRFontStyle + '=' + FontStyleToStr( FTreeChrome.Font.Style ) );

    tf.WriteLine(_FolderAdvOptions + '=' + NoteAdvOptions.ToString, True);


    tf.WriteLine(_NumNNodes + '=' + NumNodesToSave.ToString);

    LastSavedLevel:= -1;

    NumNodesToSave:= SaveNNodes(True);      // True: Do Save

    Modified := false;

  finally
    if (OnlyCurrentNodeAndSubtree = nil) and not OnlyCheckedNodes and not OnlyNotHiddenNodes
       and ( nodessaved <> FNNodes.Count ) then
        raise EKntFolderError.CreateFmt(GetRS(sFld09), [FNNodes.Count, nodessaved]);

    Result:= nodesSaved;
  end;

end; // SaveToFile


procedure TKntFolder.GetNotesToBeSaved(NoteList: TNoteList;
                                       OnlyCurrentNodeAndSubtree: PVirtualNode= nil;
                                       OnlyNotHiddenNodes: boolean= false;
                                       OnlyCheckedNodes: boolean= false;
                                       ExportEncryptedContent: boolean = false;
                                       SaveFoundNotes: TNoteList = nil);
var
  Node : PVirtualNode;
  Note: TNote;

begin

  // obtain first node
  if OnlyCurrentNodeAndSubtree <> nil then
     Node := OnlyCurrentNodeAndSubtree
  else
     Node := TV.GetFirst;

  while assigned(Node) do begin
    if not ( (OnlyCheckedNodes   and (Node.CheckState <> csCheckedNormal)) or
             (OnlyNotHiddenNodes and not TV.IsVisible[Node])
              )  then begin
        Note:= TreeUI.GetNNode(Node).Note;

        if ((SaveFoundNotes = nil) or (SaveFoundNotes.IndexOf(Note) >= 0)) and
            (ExportEncryptedContent or not Note.IsEncrypted) then
          if NoteList.IndexOf(Note) < 0 then
             NoteList.Add(Note);
    end;

    // obtain next node, or bail out if NIL
    Node := TV.GetNext(Node);
    if OnlyCurrentNodeAndSubtree <> nil then begin
        if (OnlyCurrentNodeAndSubtree.NextSibling = Node) then
           Node := nil;
    end;
  end;

end; // GetNotesToBeSaved




procedure TKntFolder.NoteFlagsStringToProperties(const FlagsStr : TFlagsString; NNode: TNoteNode);
var
  Checked, Bold: boolean;
begin
  if ( length( FlagsStr ) < FLAGS_STRING_LENGTH ) then exit;

  if FlagsStr[1] = BOOLEANSTR[true] then
     Include(NNode.States, nnsSaved_Checked);

  if FlagsStr[2] = BOOLEANSTR[true] then
     Include(NNode.States, nnsFlagged);

   NNode.Bold := FlagsStr[3] = BOOLEANSTR[true];

  case FlagsStr[10] of
    '1' : NNode.WordWrap:= TNodeWordWrap.wwYes;
    '2' : NNode.WordWrap:= TNodeWordWrap.wwNo;
  end;

  // backward-compatibility hassle:
  case FlagsStr[4] of
    '1'..'9' : begin
      if ( FlagsStr[5] = BOOLEANSTR[true] ) then // "bright font" flag
        NNode.NodeColor := _NODE_COLORS_LIGHT[strtoint( FlagsStr[4] )]
      else
        NNode.NodeColor := _NODE_COLORS_DARK[strtoint( FlagsStr[4] )];
    end;
  end;

  if FlagsStr[7] = BOOLEANSTR[true] then
     Include(NNode.States, nnsSaved_Expanded);

  NNode.ChildrenCheckbox:= FlagsStr[11] = BOOLEANSTR[true];
 //NNode.Filtered:= FlagsStr[12] = BOOLEANSTR[true];

end;


procedure TKntFolder.LoadFromFile( var tf : TTextFile; var FileExhausted : boolean; var NextBlock: TNextBlock; LoadOldSimpleNote: boolean= false);
var
  InRichText : boolean;
  InNoteNode : boolean;
  s, key : AnsiString;
  p, linecount : integer;

  Note: TNote;
  NNode: TNoteNode;
  NEntry: TNoteEntry;
  NNodeUIConfig: TNNodeUIConfiguration;
  GID: Cardinal;
  VirtualFN, RelativeVirtualFN: string;
  C: TColor;
  clWindowIsNotWhite: boolean;
  KntFile: TKntFile;
  Level, LastLoadedLevel: Byte;

  NumNNodes, iNNode: integer;

    procedure AddNewNNode;
    begin
       if (NNode = nil) or (Note = nil) then exit;

       Note.AddNNode(NNode, Self);
    end;

    procedure AddTextToNewNode;          // => KntFile.Version.Major < 3
    begin
      InRichText := false;

      if (VirtualFN <> '') or (RelativeVirtualFN <> '') then
         TKntFile(KntFile).LoadVirtualNote (Note, VirtualFN, RelativeVirtualFN)
      else
         TransferedNEntryText(NEntry);

      VirtualFN:= '';
      RelativeVirtualFN:= '';
    end;

   {
   In version 1.6.9, the creation and modification dates of nodes where saved in the NT= key:
   NT=20200113T115321.20241211T115236
   (Creation date.Last Modification date in format: YYYYMMDDtHHMMSS.YYYYMMDDtHHMMSS)
   Ref: https://github.com/dpradov/keynote-nf/discussions/767#discussioncomment-11531697
   }
   function OldCreationAndModificationDates(strCreationAndModifDates: string; var CreationDate: TDateTime; var ModificationDate: TDateTime): boolean;

      function GetDate(const strDT: string): TDateTime;
      var
        Year, Month, Day: Word;
        Hour, Min, Sec: Word;
      begin
        Year  := StrToInt(Copy(strDT, 1, 4));
        Month := StrToInt(Copy(strDT, 5, 2));
        Day   := StrToInt(Copy(strDT, 7, 2));
        Hour  := StrToInt(Copy(strDT, 10, 2));
        Min   := StrToInt(Copy(strDT, 12, 2));
        Sec   := StrToInt(Copy(strDT, 14, 2));
        Result:= EncodeDateTime(Year, Month, Day, Hour, Min, Sec, 0);
      end;

   begin
     Result:= false;
     if (strCreationAndModifDates.Length <> 31) or (strCreationAndModifDates[16] <> '.') then exit;

     try
        CreationDate:= GetDate(strCreationAndModifDates);
        Delete(strCreationAndModifDates, 1, 16);
        ModificationDate:= GetDate(strCreationAndModifDates);

        Result:= True;
     except
     end;
   end;

begin
  KntFile:= TKntFile(Self.KntFile);

  FileExhausted := false;
  InRichText := false;
  InNoteNode := false;

  NNode:= nil;
  Note:= nil;
  iNNode:= -1;

  clWindowIsNotWhite:= not (ColorToRGB(clWindow) = ColorToRGB(clWhite));

  while (not tf.eof()) do begin
     s:= tf.readln();

     if KntFile.Version.Major < '3' then begin
           if ( s = _NF_RTF ) then begin
             // RTF data begins
             InRichText := true;
             if LoadOldSimpleNote then begin
                InNoteNode := true;
                FTreeHidden:= true;
                FIconKind := niCustom;
                NNode:= TKntFile(KntFile).AddLoadedNote(Self);    // create a new blank node (=> TNote, TNoteEntry, TNoteNode)
                Note:= NNode.Note;
                NEntry:= Note.Entries[0];
                Note.Name:= FName;
                LoadingLevels.Add(0);
                inc(iNNode);
             end;
             continue;
           end;
           if ( s = _NF_TRN ) then begin
             // new NoteNode begins
             if ( InNoteNode ) then AddTextToNewNode; // we were here previously, i.e. there a node to be added
             InNoteNode := true;
             NNode:= TKntFile(KntFile).AddLoadedNote(Self);
             Note:= NNode.Note;
             NEntry:= Note.Entries[0];
             LoadingLevels.Add(0);
             inc(iNNode);
             continue;
           end;
           if ( s = _NF_TabFolder ) then begin
             NextBlock:= nbRTF;
             if assigned(NNode) then AddTextToNewNode;
             break; // New TabNote begins
           end;
           if ( s = _NF_TreeFolder ) then begin
             NextBlock:= nbTree;
             if assigned(NNode) then AddTextToNewNode;
             break; // New TreeNote begins
           end;
           if ( s = _NF_StoragesDEF ) then begin
             NextBlock:= nbImages;
             if assigned(NNode) then AddTextToNewNode;
             break; // Images definition begins
           end;
           if ( s = _NF_Bookmarks ) then begin
             NextBlock:= nbBookmarks;
             if assigned(NNode) then AddTextToNewNode;
             break; // Bookmarks begins
           end;
           if ( s = _NF_EOF ) then begin
             FileExhausted := true;
             if assigned(NNode) then AddTextToNewNode;
             break; // END OF FILE
           end;

           if InRichText then begin
             { can only be TRUE if the file uses the new "LI-less" format,
               because we got the _NF_EOH token, above. Old format doesn't
               have this token, so InRichText is never true }
             if FDefaultPlainText then
               delete( s, 1, 1 ); // strip _NF_PLAINTEXTLEADER
             if assigned(NEntry) then begin
                if s <> '' then
                   NEntry.Stream.WriteBuffer(s[1], Length(s));
                NEntry.Stream.WriteBuffer(_CRLF_BYTES, Length(_CRLF_BYTES));
             end;
             continue;
           end;


           p := pos( '=', s );
           if ( p <> 3 ) then continue; // not a valid key=value format
           key := copy( s, 1, 2 );
           delete( s, 1, 3 );


           if InNoteNode and (not LoadOldSimpleNote) then begin
              if ( key = _NoteName ) then
                Note.Name:= TryUTF8ToUnicodeString(s)
              else
              if ( key = _NoteGID ) then
                  Note.GID:= StrToUIntDef(s, 0)
              else
              if ( key = _NodeID ) then
                  NNode.ID := StrToUIntDef(s, 0)
              else
              if ( key = _NodeLevel ) then
                  LoadingLevels[iNNode]:= StrToIntDef(s, 0)
              else
              if ( key = _NodeFlags ) then
                  NoteFlagsStringToProperties(s, NNode)
              else
              if ( key = _NodeEditorBGColor ) then begin
                try
                  { The default value that has been saved in Note.FRTFBGColor has been clWindow (a value that has always been persisted,
                    when when setting the color, it has never been possible to set clWindow but rather clWhite, because it has been set via RGB) }
                  C:= StringToColor(s);
                  if (C <> EditorChrome.BGColor) and (clWindowIsNotWhite or not ((C = clWindow) and (EditorChrome.BGColor = clWhite))) then
                     NNode.EditorBGColor:= C;
                except
                end;
              end
              else
              if ( key = _VirtualNode ) then
                 Note.SetLoadingAsOldMirror(s)
              else
              if ( key = _RelativeVirtualFN ) then
                RelativeVirtualFN := TryUTF8ToUnicodeString(s)
              else
              if ( key = _VirtualFN ) then
                VirtualFN := TryUTF8ToUnicodeString(s)
              else
              if ( key = _NEntrySelStart ) then begin
                  if _SAVE_RESTORE_CARETPOS then
                     Note.SSImLink := StrToIntDef( s, 0 )
                  else
                     Note.SSImLink := 0;
              end
              else
              if ( key = _NodeImageIndex ) then
                  NNode.ImageIndex:= StrToIntDef( s, -1 )
              else
              if ( key = _NodeColor ) then begin
                try
                  C:= StringToColor(s);
                  if C <> TreeChrome.Font.Color then
                     NNode.NodeColor:= C;
                except
                end;
              end
              else
              if ( key = _NodeBGColor ) then begin
                try
                  C:= StringToColor(s);
                  if (C <> TreeChrome.BGColor) then
                     NNode.NodeBGColor:= C;
                except
                end;
              end
              else
              if ( key = _NodeFontFace ) then begin
                if s <> TreeChrome.Font.Name then
                   NNode.NodeFontFace:= s;
              end
              else
              if ( key = _NodeAlarm ) then
                  AlarmMng.ProcessAlarm(s, NNode, Self)
              else
              if ( key = _NodeDC_DM ) then begin
                  var DC,DM: TDateTime;
                  if OldCreationAndModificationDates( s, DC, DM) then begin
                     Note.Entries[0].Created:= DC;             // _NodeDC_DM: "NT" Used in Keynote v.1.6.9: creation and modification dates of nodes  (No multiple entries in that version)
                     Note.LastModified:= DM;
                  end;
              end;

              continue;
           end; // if InNoteNode ...

     end
     else begin
        // ---------------------   KntFile.Version.Major >= '3'

           if ( s = _NF_NNode ) then begin
             // new TNoteNode begins
             InNoteNode := true;
             NNode:= nil;
             Note:= nil;
             continue;
           end;

           if ( s = _NF_Folder ) then begin
             NextBlock:= nbTree;
             break; // New Folder begins
           end;
           if ( s = _NF_StoragesDEF ) then begin
             NextBlock:= nbImages;
             break; // Images definition begins
           end;
           if ( s = _NF_Bookmarks ) then begin
             NextBlock:= nbBookmarks;
             break; // Bookmarks begins
           end;
           if ( s = _NF_EOF ) then begin
             FileExhausted := true;
             break; // END OF FILE
           end;


           p := pos( '=', s );
           if ( p <> 3 ) then continue; // not a valid key=value format
           key := copy( s, 1, 2 );
           delete( s, 1, 3 );

           if Copy(s,1,2) = _NumNNodes then begin
              NumNNodes:= StrToIntDef(Copy(s,4), 0);
              fNNodes.Capacity:= NumNNodes;
              LoadingLevels.Capacity:= NumNNodes;
              continue;
           end;


           if InNoteNode  then begin
              if ( key = _NoteGID ) then begin
                  Note:= KntFile.GetNoteByGID(StrToUIntDef(s, 0));
              end
              else
              if ( key = _NodeGID ) then begin
                  GID:= StrToUIntDef(s, 0);
                  if Note = nil then
                     Note:= KntFile.GetNoteByGID(GID);

                  if Note <> nil then begin
                     NNode:= KntFile.AddLoadedNNode(Note, Self, GID);
                     LoadingLevels.Add(LastLoadedLevel);   // By default
                     inc(iNNode);
                  end;
              end
           end;

           if InNoteNode and (NNode <> nil) then begin
              if ( key = _NodeID ) then
                  NNode.ID := StrToUIntDef(s, 0)
              else
              if ( key = _NodeLevel ) then begin
                  Level:= StrToIntDef(s,0);
                  LoadingLevels[iNNode]:= Level;
                  LastLoadedLevel:= Level;
              end
              else
              if ( key = _NodeState ) then
                  NNode.StringToStates(s)
              else
              if ( key = _NodeEditorBGColor ) then begin
                try
                  C:= StringToColor(s);
                  if (C <> EditorChrome.BGColor) and (clWindowIsNotWhite or not ((C = clWindow) and (EditorChrome.BGColor = clWhite))) then
                     NNode.EditorBGColor:= C;
                except
                end;
              end
              else
              if ( key = _NodeImageIndex ) then
                  NNode.ImageIndex:= StrToIntDef( s, -1 )
              else
              if ( key = _NodeColor ) then begin
                try
                  C:= StringToColor(s);
                  if C <> TreeChrome.Font.Color then
                     NNode.NodeColor:= C;
                except
                end;
              end
              else
              if ( key = _NodeBGColor ) then begin
                try
                  C:= StringToColor(s);
                  if (C <> TreeChrome.BGColor) then
                     NNode.NodeBGColor:= C;
                except
                end;
              end
              else
              if ( key = _NodeFontFace ) then begin
                if s <> TreeChrome.Font.Name then
                   NNode.NodeFontFace:= s;
              end
              else
              if ( key = _NodeAlarm ) then
                  AlarmMng.ProcessAlarm(s, NNode, Self)
              else
              if ( key = _NodeUIConfig ) then begin
                 NNodeUIConfig:= TNNodeUIConfiguration.CreateFromString (NNode.GID, Self, TryUTF8ToUnicodeString(s));
                 if NNodeUIConfig <> nil then
                    AddNNodeUIConfig(NNodeUIConfig);
              end;

              continue;
           end; // if InNoteNode ...


     end;



     if ( key = _SelectedNode ) then
           FSavedSelectedIndex := StrToIntDef( s, -1 )
     else
     if ( key = _TreeWidth ) then
        FTreeWidth := StrToIntDef( s, 0)
     else
     if ( key = _TreeMaxWidth ) then
        FTreeMaxWidth := StrToIntDef( s, 0)
     else
     if ( key = _DefaultNoteName ) then begin
         if ( s <> '' ) then
            FDefaultNoteName := TryUTF8ToUnicodeString(s);
     end
     else
     if ( key = _CHTRBGColor ) then begin
         try
           FTreeChrome.BGColor := StringToColor( s );
         except
         end;
     end
     else
     if ( key = _CHTRFontCharset ) then
        FTreeChrome.Font.Charset := StrToIntDef( s, DEFAULT_CHARSET)
     else
     if ( key = _CHTRFontColor ) then
         FTreeChrome.Font.Color := StringToColor( s )
     else
     if ( key = _CHTRFontName ) then
         FTreeChrome.Font.Name := s
     else
     if ( key = _CHTRFontSize ) then
         FTreeChrome.Font.Size := StrToIntDef( s, 10)
     else
     if ( key = _CHTRFontStyle ) then
         FTreeChrome.Font.Style := StrToFontStyle( s )
     else
     if ( key = _CHBGColor ) then begin
         try
           FEditorChrome.BGColor := StringToColor( s );
         except
         end;
     end
     else
     if ( key = _CHFontCharset ) then
         FEditorChrome.Font.Charset := StrToIntDef( s, DEFAULT_CHARSET )
     else
     if ( key = _CHFontColor ) then
         FEditorChrome.Font.Color := StringToColor( s )
     else
     if ( key = _CHFontName ) then
         FEditorChrome.Font.Name := s
     else
     if ( key = _CHFontSize ) then
           FEditorChrome.Font.Size := StrtoIntDef( s, 10 )
     else
     if ( key = _CHFontStyle ) then
         FEditorChrome.Font.Style := StrToFontStyle( s )
     else
     if ( key = _CHLanguage ) then begin
         try
           FEditorChrome.Language := StrToInt( s );
         except
         end;
     end
     else
     if ( key = _DateCreated ) then
         FDateCreated := StrToDateTimeDef( s, Now, LongDateToFileSettings)
     else
     if ( key = _ImageIndex ) then
           FImageIndex := StrToIntDef( s, 0 )
     else
     if ( key = _LineCount ) then begin
        linecount := StrToIntDef( s, DEFAULT_CAPACITY );
     end
     else
     if ( key = _FolderName ) then
         FName := TryUTF8ToUnicodeString(s)
     else
     if ( key = _FolderAdvOptions ) then begin
         var ErrorsLoading: boolean;
         NoteAdvOptions.LoadFromString(TryUTF8ToUnicodeString(s), ErrorsLoading);
         if ErrorsLoading then
            App.WarningPopup(Format(GetRS(sFile29),[Self.Name]));
     end
     else
     if ( key = _FolderID ) then
         FID := StrToUIntDef( s, 0 )        // 0 -> owning file will generate new ID when note is added
     else
     if ( key = _Flags ) then
         FlagsStringToProperties( s )
     else
     if ( key = _TabIndex ) then
         FSavedTabIndex := StrToIntDef( s, 0 )
     else
     if ( key = _TabSize ) then
        FTabSize := StrToIntDef( s, DEF_TAB_SIZE )
     else
     if ( key = _NodeAlarm ) then
         AlarmMng.ProcessAlarm(s, nil, Self);

  end; { while not eof( tf ) }


  FModified := false;

end; // LoadFromFile


procedure TKntFolder.LoadFromTreePadFile( const FN : string );
var
  s, nodeName : string;
  tf : TTextFile;
  InNode : boolean;
  level : integer;
  myNote : TNote;
  NNode: TNoteNode;
  Note: TNote;
  NEntry: TNoteEntry;

    procedure AddNewNode;
    begin
      TransferedNEntryText(NEntry);
      Note:= nil;
    end;

begin
  InNode := false;

  if ( not fileexists( FN )) then exit;

  tf:= TTextFile.Create();
  tf.AssignFile(FN);

  try
    tf.Reset;
  except
    App.ErrorPopup( GetRS(sFld11) + FN);
    exit;
  end;


  try

    while ( not tf.Eof) do begin
       s:= tf.readln;

       case InNode of

         false : begin
            if ( s = _TREEPAD_NODE ) then begin
              InNode := true;
              try
                nodeName:= TryUTF8ToUnicodeString(tf.Readln);
                s:= tf.Readln; // node level
                level := StrToIntDef(s, 0);
                NNode:= TKntFile(KntFile).AddLoadedNote(Self);
                Note:= NNode.Note;
                NEntry:= Note.Entries[0];       // A TreePad file does not use multiple entries
                Note.Name:= nodeName;
                LoadingLevels.Add(level);

              except
                InNode := false;
              end;
              continue;
            end;
         end;

         true : begin
            if ( s = _TREEPAD_ENDNODE ) then begin
               InNode := false;
               AddNewNode;
               Continue;
            end;
            if assigned(NEntry) then begin
              if s <> '' then
                 NEntry.Stream.WriteBuffer(s[1], Length(s));
              NEntry.Stream.WriteBuffer(_CRLF_BYTES, Length(_CRLF_BYTES));
            end;
        end;

      end;

    end;

  finally
    TKntFile(KntFile).VerifyNoteGIDs;
    tf.CloseFile;
  end;

end; // LoadFromTreePadFile


procedure LoadStreamInRTFAux(Stream: TMemoryStream; RTFAux: TAuxRichEdit);
begin
    Stream.Position := 0;
    RTFAux.Clear;
    RTFAux.StreamMode := [];

    if NodeStreamIsRTF (Stream) then
       RTFAux.StreamFormat:= sfRichText
    else
       RTFAux.StreamFormat:= sfPlainText;
    try
       RTFAux.Lines.LoadFromStream( Stream );
    except
    end;
end;


function TKntFolder.PropertiesToFlagsString : TFlagsString;
begin
  result := DEFAULT_FLAGS_STRING;
  result[1] := BOOLEANSTR[FVisible];
  result[2] := BOOLEANSTR[FReadOnly];
  result[3] := BOOLEANSTR[FWordWrap];
  result[4] := BOOLEANSTR[FURLDetect];
  result[5] := BOOLEANSTR[FUseTabChar];
  result[6] := BOOLEANSTR[FDefaultPlainText];
  if not FReadonly then
     result[7] := BOOLEANSTR[FFiltered];

  result[8] := BOOLEANSTR[FRTL];
  result[9] := BOOLEANSTR[FTagSelectorDisabled];

  result[13] := AnsiChar(inttostr( ord( FIconKind ))[1]);
  //result[14] := BOOLEANSTR[FAutoNumberNotes];
  result[15] := BOOLEANSTR[FCheckboxes];
  result[16] := BOOLEANSTR[FVerticalLayout];

  // added in 1.5.9:
  result[17] := BOOLEANSTR[FTreeHidden];
  result[18] := BOOLEANSTR[(( not FTreeHidden ) and ( FFocusMemory = focTree ))];

  // added in 1.7.0:          // [dpv]
  result[19] := BOOLEANSTR[FHideCheckedNodes];


  if FPosDateCol > 0 then
     FPosDateCol:= TV.Header.Columns[1].Position+1;
  if FPosFlaggedCol > 0 then
     FPosFlaggedCol:= TV.Header.Columns[2].Position+1;
  result[20] := AnsiChar(IntToStr(FPosDateCol)[1]);
  result[21] := AnsiChar(IntToStr(FPosFlaggedCol)[1]);

  result[22] := BOOLEANSTR[FEditorInfoPanelHidden];
end;


procedure TKntFolder.FlagsStringToProperties( const FlagsStr : TFlagsString );
begin
  if ( length( FlagsStr ) < FLAGS_STRING_LENGTH ) then exit;
  FVisible    := FlagsStr[1] = BOOLEANSTR[true];
  FReadOnly   := FlagsStr[2] = BOOLEANSTR[true];
  FWordWrap   := FlagsStr[3] = BOOLEANSTR[true];
  FURLDetect  := FlagsStr[4] = BOOLEANSTR[true];
  FUseTabChar := FlagsStr[5] = BOOLEANSTR[true];
  FDefaultPlainText  := FlagsStr[6] = BOOLEANSTR[true];
  FFiltered   := FlagsStr[7] = BOOLEANSTR[true];
  FRTL        := FlagsStr[8] = BOOLEANSTR[true];
  FTagSelectorDisabled  := FlagsStr[9] = BOOLEANSTR[true];

  case FlagsStr[13] of
    '0' : FIconKind := niNone;
    '1' : FIconKind := niStandard;
    '2' : FIconKind := niCustom;
  end;
  //FAutoNumberNotes := FlagsStr[14] = BOOLEANSTR[true];
  FCheckboxes      := FlagsStr[15] = BOOLEANSTR[true];
  FVerticalLayout  := FlagsStr[16] = BOOLEANSTR[true];

  FTreeHidden := FlagsStr[17] = BOOLEANSTR[true];
  if (( not FTreeHidden ) and ( FlagsStr[18] = BOOLEANSTR[true] )) then
    FFocusMemory := focTree
  else
    FFocusMemory := focRTF;

  FHideCheckedNodes      := FlagsStr[19] = BOOLEANSTR[true];

  FPosDateCol:= Ord(FlagsStr[20])-Ord('0');
  FPosFlaggedCol:= Ord(FlagsStr[21])-Ord('0');

  FEditorInfoPanelHidden := FlagsStr[22] = BOOLEANSTR[true];
end;

{$ENDREGION }


// TNNodeUIConfiguration =========================================

{$REGION TNNodeUIConfiguration}

//=====  TNNodeUIConfiguration ================

constructor TNNodeUIConfiguration.Create (NNode: TNoteNode; Folder: TKntFolder; QueryLayout: boolean);
begin
  FNNode:= NNode;
  with FSizeRatios do begin
    Top:= 0;
    Bottom:= 0;
    TLTR:= 0;
    BLBR:= 0;
  end;
  FFolder:= Folder;
  FQueryLayout:= QueryLayout;
end;

destructor TNNodeUIConfiguration.Destroy;
var
   i: integer;
begin
   for i:= 0 to Length(PanelsConfig)-1 do
       PanelsConfig[i].Free;
end;

function TNNodeUIConfiguration.GetTopAutoFromHidden_Ratio: Single;
begin
   Result:= FSizeRatios.TopAutoFromHidden;
   if Result <= 0 then
      if FQueryLayout then
         Result:= FFolder.NoteAdvOptions.SizeRatiosQL.TopAutoFromHidden
      else
         Result:= FFolder.NoteAdvOptions.SizeRatiosEL.TopAutoFromHidden;
end;

function TNNodeUIConfiguration.GetBottomAutoFromHidden_Ratio: Single;
begin
   Result:= FSizeRatios.BottomAutoFromHidden;
   if Result <= 0 then
      if FQueryLayout then
         Result:= FFolder.NoteAdvOptions.SizeRatiosQL.BottomAutoFromHidden
      else
         Result:= FFolder.NoteAdvOptions.SizeRatiosEL.BottomAutoFromHidden;
end;


function TNNodeUIConfiguration.GetTop_Ratio: Single;
var
   NumInTL, NumInTR: integer;
begin
   if FMaximizedPanel = pnNone then begin
      Result:= FSizeRatios.Top;
      if Result = 0 then
         if FQueryLayout then
             Result:= FFolder.NoteAdvOptions.SizeRatiosQL.Top
         else
             Result:= FFolder.NoteAdvOptions.SizeRatiosEL.Top;

      if (FFolder.NoteAdvOptions.AutoExpandInPanels) then begin
         if (FFocusedPanel in [pnTL, pnTR]) then
            Result:= Max(Result, Max(0.5, GetTopAutoFromHidden_Ratio));
      end;

      if not FFolder.NoteAdvOptions.AutoExpandInPanels then begin
         if not (FFocusedPanel in [pnTL, pnTR]) then begin
            NumInTL:= FFolder.NoteUI.NumberOfVisibleEntries(pnTL);
            NumInTR:= FFolder.NoteUI.NumberOfVisibleEntries(pnTR);
            if (NumInTL = 0) and (NumInTR = 0) and (Result > 0.05) then // (FSizeRatios.Top > 0.05) then
               Result:= 0.05;
         end
         else
         if PanelReducedToHidden(pnTL) then
            Result:= GetTopAutoFromHidden_Ratio;
      end;

   end
   else
   if FMaximizedPanel in [pnTL, pnTR] then
      Result:= 1
   else
      Result:= 0;
end;

function TNNodeUIConfiguration.GetBottom_Ratio: Single;
var
   NumInBL, NumInBR: integer;
begin
   if FMaximizedPanel = pnNone then begin
      Result:= FSizeRatios.Bottom;
      if Result = 0 then
         if FQueryLayout then
             Result:= FFolder.NoteAdvOptions.SizeRatiosQL.Bottom
         else
             Result:= FFolder.NoteAdvOptions.SizeRatiosEL.Bottom;

      if (FFolder.NoteAdvOptions.AutoExpandInPanels) then begin
         if (FFocusedPanel in [pnBL, pnBR]) then
            Result:= Max(Result, Max(0.5, GetBottomAutoFromHidden_Ratio));
      end;

      if not FFolder.NoteAdvOptions.AutoExpandInPanels then begin
         if not (FFocusedPanel in [pnBL, pnBR]) then begin
            NumInBL:= FFolder.NoteUI.NumberOfVisibleEntries(pnBL);
            NumInBR:= FFolder.NoteUI.NumberOfVisibleEntries(pnBR);
            if (NumInBL = 0) and (NumInBR = 0) and (Result > 0.05) then // (FSizeRatios.Bottom > 0.05) then
               Result:= 0.05;
         end
         else
         if PanelReducedToHidden(pnBL) then
            Result:= GetBottomAutoFromHidden_Ratio;
      end;

   end
   else
   if FMaximizedPanel in [pnBL, pnBR] then
      Result:= 1
   else
      Result:= 0;
end;

function TNNodeUIConfiguration.GetTLTR_Ratio: Single;
var
   NumInTL, NumInTR: integer;
begin
   if FMaximizedPanel = pnNone then begin
      Result:= FSizeRatios.TLTR;
      if Result = 0 then
         if FQueryLayout then
             Result:= FFolder.NoteAdvOptions.SizeRatiosQL.TLTR
         else
             Result:= FFolder.NoteAdvOptions.SizeRatiosEL.TLTR;


      if (FFolder.NoteAdvOptions.AutoExpandInPanels) then begin
         if (FFocusedPanel = pnTL) then
            Result:= 0.9
         else
         if (FFocusedPanel = pnTR) then
            Result:= 0.1
      end;

      if not FFolder.NoteAdvOptions.AutoExpandInPanels or not (FFocusedPanel in [pnTL, pnTR]) then begin
         NumInTL:= FFolder.NoteUI.NumberOfVisibleEntries(pnTL);
         NumInTR:= FFolder.NoteUI.NumberOfVisibleEntries(pnTR);
         if ((NumInTL > 0) or (FFocusedPanel = pnTL)) and ((NumInTR = 0) and (FFocusedPanel <> pnTR)) then
            Result:= 0.95
         else
         if ((NumInTR > 0) or (FFocusedPanel = pnTR)) and ((NumInTL = 0) and (FFocusedPanel <> pnTL)) then
            Result:= 0.05
      end;

   end
   else
   if FMaximizedPanel in [pnTL] then
      Result:= 1
   else
      Result:= 0;
end;

function TNNodeUIConfiguration.GetBLBR_Ratio: Single;
var
   NumInBL, NumInBR: integer;
begin
   if FMaximizedPanel = pnNone then begin
      Result:= FSizeRatios.BLBR;
      if Result = 0 then
         if FQueryLayout then
             Result:= FFolder.NoteAdvOptions.SizeRatiosQL.BLBR
         else
             Result:= FFolder.NoteAdvOptions.SizeRatiosEL.BLBR;

      if (FFolder.NoteAdvOptions.AutoExpandInPanels) then begin
         if (FFocusedPanel = pnBL) then
            Result:= 0.9
         else
         if (FFocusedPanel = pnBR) then
            Result:= 0.05
      end;

      if not FFolder.NoteAdvOptions.AutoExpandInPanels or not (FFocusedPanel in [pnBL, pnBR]) then begin
         NumInBL:= FFolder.NoteUI.NumberOfVisibleEntries(pnBL);
         NumInBR:= FFolder.NoteUI.NumberOfVisibleEntries(pnBR);
         if ((NumInBL > 0) or (FFocusedPanel = pnBL)) and ((NumInBR = 0) and (FFocusedPanel <> pnBR)) then
            Result:= 0.95
         else
         if ((NumInBR > 0) or (FFocusedPanel = pnBR)) and ((NumInBL = 0) and (FFocusedPanel <> pnBL)) then
            Result:= 0.05
      end;

   end
   else
   if FMaximizedPanel in [pnBL] then
      Result:= 1
   else
      Result:= 0;
end;


function TNNodeUIConfiguration.PanelReducedToHidden(Panel: TNEntriesPanel): boolean;
begin

   case Panel of
      pnTL, pnTR: Result:= (FSizeRatios.Top > 0) and (FSizeRatios.Top <= RATIO_EQUIV_HIDDEN_Check);
      pnBL, pnBR: Result:= (FSizeRatios.Bottom > 0) and (FSizeRatios.Bottom <= (TKntNoteUI(FFolder.NoteUI).splB.MinSize + 5) / TKntNoteUI(FFolder.NoteUI).Height);
      else
         Result:= false;
   end;

end;


procedure TNNodeUIConfiguration.SetMaximizedPanel(value: TNEntriesPanelBase);
begin
   FMaximizedPanel:= Value;
end;


function TNNodeUIConfiguration.GetCreatedPanelConfig(Panel: TNEntriesPanel): TPanelConfiguration;
var
  i: integer;
begin
   for i := 0 to High(PanelsConfig) do begin
       if (PanelsConfig[i] <> nil) and (PanelsConfig[i].Panel = Panel) then
          exit(PanelsConfig[i]);
   end;
   Result:= nil;
end;


function TNNodeUIConfiguration.PanelConfig(Panel: TNEntriesPanel): TPanelConfiguration;
begin
   Result:= GetCreatedPanelConfig(Panel);
   if Result = nil then
      Result:= CreateDefaultPanelConfig(Panel, pnuShowAllEntries, FNNode);
end;


function TNNodeUIConfiguration.GetEnabledPanels: TNEntriesPanelEnabledArray;
var
  i: integer;
  pnl: TNEntriesMainPanel;
begin
   for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
      Result[Pnl]:= false;

   for i:= 0 to Length(PanelsConfig) -1 do
      Result[PanelsConfig[i].Panel]:= True;
end;


function TNNodeUIConfiguration.CreateDefaultPanelConfig (aPanel : TNEntriesPanel; aUse: TNEntriesPanelUse; NNode: TNoteNode): TPanelConfiguration;
var
   L: integer;
begin
    L:= Length(PanelsConfig);
    SetLength(PanelsConfig, L + 1);

    Result:= TPanelConfiguration.Create;
    PanelsConfig[L]:= Result;
    with Result do begin
       if FQueryLayout then
          StLayout:= spInQL
       else
          StLayout:= spInEL;
       Panel:= aPanel;
       ShowEditorInfoPanel:= False;
       Hidden:= false;
       Scope:= fsSelectedNode;
       Use:= aUse;
       CurrentMode:= Result.EntryModeForUse;
       SelectedNNode:= NNode;
       NNodes:= nil;
       if FQueryLayout then begin
          LinkedTags:= FFolder.NoteAdvOptions.LinkedTagsForQL[aPanel];
          Result.MECustomiz:=  FFolder.NoteAdvOptions.DefaultMECustomizForQL[aPanel];
       end
       else begin
          LinkedTags:= FFolder.NoteAdvOptions.LinkedTagsForEL[aPanel];
          Result.MECustomiz:=  FFolder.NoteAdvOptions.DefaultMECustomizForEL[aPanel];
       end;
       if (NNode <> nil) and (NNode.Note.NumEntries = 1) and (Result.IsFiltered) then
           Result.MECustomiz.Filter.Enabled:= False;


       if (NNode <> nil) and (NNode.Note.SelEntry <> nil) then begin
          SSImLink:= NNode.Note.SSImLink;
          SelLength:= NNode.Note.SelLength;
          SelNEntry:= NNode.Note.SelEntry;
          ScrollPosInEditor:= NNode.Note.ScrollPosInEditor;
       end
       else begin
          SSImLink:= 0;
          SelLength:= 0;
          SelNEntry:= nil;
          ScrollPosInEditor.X:= 0;
          ScrollPosInEditor.Y:= 0;
       end;

       ZoomCurrent:= FFolder.ZoomGoal;

    end;

end;


class function TNNodeUIConfiguration.CreateDefault (NNode : TNoteNode; Folder: TKntFolder; QueryLayout: boolean): TNNodeUIConfiguration;
var
   p: TNEntriesPanel;
   EntryID: Word;
   PnlUse: TNEntriesPanelUse;
   DefEnabled: boolean;
begin
    Result:= TNNodeUIConfiguration.Create(NNode, Folder, QueryLayout);
    if (NNode = nil) or
       (not Folder.NoteAdvOptions.EnableAdvEditionInSingleEntryNotes and (NNode.Note.NumEntries = 1)) then begin

       Result.CreateDefaultPanelConfig (pnCenter, pnuShowSelectedEntry, NNode);
       exit;
    end;

    for p := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do begin
       if QueryLayout then begin
          PnlUse:= Folder.NoteAdvOptions.DefaultUseForQL[p];
          DefEnabled:= Folder.NoteAdvOptions.DefaultEnabledForQL[p];
       end
       else begin
          PnlUse:= Folder.NoteAdvOptions.DefaultUseForEL[p];
          DefEnabled:= Folder.NoteAdvOptions.DefaultEnabledForEL[p];
       end;

       if (PnlUse = pnuHidePanel) or not DefEnabled then continue;

       Result.CreateDefaultPanelConfig (p, PnlUse, NNode);
    end;

end;


class procedure TNNodeUIConfiguration.GetDefaultPanelOrder (NNode : TNoteNode; Folder: TKntFolder; var DescendingOrder: boolean);
begin
   DescendingOrder:= True;     // ToDO **
end;


function TNNodeUIConfiguration.GetSingleEntryPanelForEditing(var Pnl: TNEntriesMainPanel): boolean;
var
  i: integer;
  PanelConfig: TPanelConfiguration;
begin
   Result:= true;
   for i := 0 to High(PanelsConfig) do begin
       PanelConfig:= PanelsConfig[i];
       if PanelConfig.Use = pnuShowSelectedEntry then begin
          Pnl:= PanelConfig.Panel;
          exit;
       end;
   end;

   Result:= false;
end;

function TNNodeUIConfiguration.GetMainPanel: TNEntriesMainPanel;
var
  i: integer;
  PanelConfig: TPanelConfiguration;
begin
   Result:= pnCenter;
   for i := 0 to High(PanelsConfig) do begin
       PanelConfig:= PanelsConfig[i];
       if PanelConfig.Use = pnuShowAllEntries then
          exit (PanelConfig.Panel);
   end;
end;


function TNNodeUIConfiguration.AnyPanelInQL_ets: boolean;
var
  i: integer;
begin
   Result:= False;
   for i := 0 to High(PanelsConfig) do
       if PanelsConfig[i].StLayout = spInQL_ets then exit(true);
end;


function TNNodeUIConfiguration.GetWhereToShowEditorInfoBar: TNEntriesMainPanel;
var
  i: integer;
  BLv,BRv,TLv,TRv: boolean;
  BLt,BRt,TLt,TRt: boolean;
  CanUseVincTags: boolean;
  PanelConfig: TPanelConfiguration;
begin
   if MaximizedPanel <> pnNone then
      exit( MaximizedPanel );

   if not FFolder.NoteUI.MultipleVisibleEditors then
      exit( pnCenter );

   if FFolder.NoteAdvOptions.EditorInfoBarPos = ibpAllEntries then
      exit( GetMainPanel );


   TLv:= False; TRv:= False;  BLv:= False;  BRv:= False;
   TLt:= False; TRt:= False;  BLt:= False;  BRt:= False;

   for i := 0 to High(PanelsConfig) do begin
       PanelConfig:= PanelsConfig[i];
       case PanelConfig.Panel of
          pnTL: begin
             TLv:= not PanelConfig.Hidden;
             TLt:= (PanelConfig.LinkedTags<>nil);
          end;
          pnTR: begin
             TRv:= not PanelConfig.Hidden;
             TRt:= (PanelConfig.LinkedTags<>nil);
          end;
          pnBL: begin
             BLv:= not PanelConfig.Hidden;
             BLt:= (PanelConfig.LinkedTags<>nil);
          end;
          pnBR: begin
             BRv:= not PanelConfig.Hidden;
             BRt:= (PanelConfig.LinkedTags<>nil);
          end;
       end;
   end;


   CanUseVincTags:= (FFolder.NoteAdvOptions.EditorInfoBarPos = ibpMostExtreme);

   if KeyOptions.EditorInfoPanelTop then begin
      if TLv and not TRv and (CanUseVincTags or not TLt) then
         exit(pnTL);
      if TRv and not TLv and (CanUseVincTags or not TRt) then
         exit(pnTR);
   end
   else begin
      if BLv and not BRv and (CanUseVincTags or not BLt) then
         exit(pnBL);
      if TRv and not TLv and (CanUseVincTags or not BRt) then
         exit(pnBR);
   end;

   exit(pnCenter);
end;


function TNNodeUIConfiguration.GetUpperVisiblePanel (Pnl: TNEntriesMainPanel; var UpperPnl: TNEntriesMainPanel): boolean;
var
  PanelConfig: TPanelConfiguration;
begin
   Result:= False;

   if Pnl in [pnTL, pnTR] then
      exit
   else
   if Pnl = pnCenter then begin
      UpperPnl:= pnTL;
      PanelConfig:= GetCreatedPanelConfig(UpperPnl);
      if (PanelConfig = nil) or PanelConfig.Hidden then begin
         UpperPnl:= pnTR;
         PanelConfig:= GetCreatedPanelConfig(UpperPnl);
         if (PanelConfig = nil) or PanelConfig.Hidden then exit;
      end;
      Result:= True;
   end
   else
   if Pnl in [pnBL, pnBR] then begin
      UpperPnl:= pnCenter;
      PanelConfig:= GetCreatedPanelConfig(UpperPnl);
      if (PanelConfig <> nil) and not PanelConfig.Hidden then
         Result:= True;
   end
end;


function TNNodeUIConfiguration.GetBelowVisiblePanel (Pnl: TNEntriesMainPanel; var BelowPnl: TNEntriesMainPanel): boolean;
var
  PanelConfig: TPanelConfiguration;
begin
   Result:= False;

   if Pnl in [pnBL, pnBR] then
      exit
   else
   if Pnl = pnCenter then begin
      BelowPnl:= pnBL;
      PanelConfig:= GetCreatedPanelConfig(BelowPnl);
      if (PanelConfig = nil) or PanelConfig.Hidden then begin
         BelowPnl:= pnBR;
         PanelConfig:= GetCreatedPanelConfig(BelowPnl);
         if (PanelConfig = nil) or PanelConfig.Hidden then exit;
      end;
      Result:= True;
   end
   else
   if Pnl in [pnTL, pnTR] then begin
      BelowPnl:= pnCenter;
      PanelConfig:= GetCreatedPanelConfig(BelowPnl);
      if (PanelConfig <> nil) and not PanelConfig.Hidden then
         Result:= True;
   end;

end;


function TNNodeUIConfiguration.DiffersFromFolderDef(Pnl: TNEntriesMainPanel; var ChangesInCustomiz: boolean; var ChangesInRatios: boolean): boolean;
var
   PanelConfig: TPanelConfiguration;
   IgnoreFilterEnabled: boolean;
begin
   PanelConfig:= GetCreatedPanelConfig(Pnl);
   IgnoreFilterEnabled:= FNNode.Note.NumEntries = 1;

   if FQueryLayout then begin
      ChangesInCustomiz:= not PanelConfig.MECustomiz.Equal(FFolder.NoteAdvOptions.DefaultMECustomizForQL[pnl], IgnoreFilterEnabled);
      ChangesInRatios:= not InternalSizeRatios.Equal(FFolder.NoteAdvOptions.SizeRatiosQL);
   end
   else begin
      ChangesInCustomiz:= not PanelConfig.MECustomiz.Equal(FFolder.NoteAdvOptions.DefaultMECustomizForEL[pnl], IgnoreFilterEnabled);
      ChangesInRatios:= not InternalSizeRatios.Equal(FFolder.NoteAdvOptions.SizeRatiosEL);
   end;

   Result:= ChangesInCustomiz or ChangesInRatios;
end;


function TNNodeUIConfiguration.ToString: string;
var
  i: integer;
  MECustomiz: TMEPanelCustomization;
  PanelCustomizReference: ^TMEPanelCustomization;
  pnl: TNEntriesMainPanel;
  ChangesInCustomiz, ChangesInRatios, DoSave: boolean;
  DefEnabled, PanelInNode: boolean;
  RatiosStr, PanelStr, PanelCustStr: string;
  SEP: string;

begin
  {  For each TNNodeUIConfiguration object, only the field indicating the layout, the size ratio fields, and the MECustomiz properties for each
     PanelConfig that doesn't match the configuration in the folder for that panel and layout (or that panel is not enabled by default in
     the folder), are saved.
     The maximized state of the current panel is not preserved.
     A line will be included for each layout (if needed).


     Ex:
     UI=0|0.1354|0.15|0.5|0.5|0.15|0.15|1|2:0:0:0:1:1:1:1:*|5|2:1:0:1:1:0:1:0:1;0;0;0;0;0;1;0;"";;|4|=
        QL                             TL                   C                                      BR

     Ex:
     UI=0||1|2:0:0:0:1:1:1:1:*|5|2:1:0:1:1:0:1:0:1;0;0;0;0;0;1;0;"";;
        QL TL                  C


       NNodeUIConfig:   UI=Layout|SizeRatios|PanelCustomize1|....|PanelCustomizeN  or
                        UI=Layout|SizeRatios|

              Layout:
                    0  (QueryLayout)
                    1  (EditingLayout)

          SizeRatios:
                 '' (Empty, if it matches the configuration in the folder (for that panel and layout))  or

                  Top|Bottom|TLTR|BLBR|TopAutoFromHidden|BottomAutoFromHidden

     PanelCustomizeM:
                 Panel|=               (if match the configuration in the folder but that panel is not enabled by default in the folder)  or
                 Panel|X               (if the panel is enabled by default in the folder but it is not used in the node)  or
                 Panel|PanelCustomize

                 Panel: TL,TR,BL,BR,Center --> 1,2,3,4,5

       PanelCustomize:
             Content:ShowDateInHeader:ShowTimeInHeader:ShowTagsInHeader:ShowLineInHeader:CompactHeader:DescendingOrder:FoldedTextMode:Filter

             Filter:
                  '=' if it matches the configuration in the folder (for that panel and layout)  or
                  '*' if it matches the configuration in the folder (for that panel and layout),BUT with different Enabled state  or

                   Enabled;TagsModeOR;TagsText;MatchCase;WholeWordsOnly;ConsiderHidden;ShowExcerpts;SearchMode;TextFilter;FindTagsIncl;FindTagsExcl
                   FindTagsIncl: Tag1,Tag2,... TagsN&...&Tag1',Tag2',... TagsN&...'    (ex: 3,2&1&1,10 )
                   FindTagsExcl:   ,,
    }

     Result:= '';
     DoSave:= false;
     SEP:= '';

     // Start by registering the panels that are enabled by default in the folder but are not currently being used on the node
     PanelCustStr := 'X';

     for pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do begin
         if FQueryLayout then
            DefEnabled:= FFolder.NoteAdvOptions.DefaultEnabledForQL[pnl]
         else
            DefEnabled:= FFolder.NoteAdvOptions.DefaultEnabledForEL[pnl];

         if DefEnabled then begin
            PanelInNode:= false;
            for i:= 0 to Length(PanelsConfig)-1 do begin
                if PanelsConfig[i].Panel = pnl then begin
                   PanelInNode:= true;
                   break;
                end;
            end;
            if not PanelInNode then begin
               DoSave:= true;
               Result:= Result + SEP + Ord(pnl).ToString + '|' + PanelCustStr;
               SEP:= '|';
            end;
         end;
     end;

     for i:= 0 to Length(PanelsConfig)-1 do begin
         MECustomiz:= PanelsConfig[i].MECustomiz;
         pnl:= PanelsConfig[i].Panel;
         PanelCustStr:= '';

         if DiffersFromFolderDef(pnl, ChangesInCustomiz, ChangesInRatios) then begin
            DoSave:= true;
            if ChangesInCustomiz then begin
               if FQueryLayout then
                  PanelCustStr:= MECustomiz.ToString(FFolder.NoteAdvOptions.DefaultMECustomizForQL[pnl])
               else
                  PanelCustStr:= MECustomiz.ToString(FFolder.NoteAdvOptions.DefaultMECustomizForEL[pnl]);
            end;
         end;

         if (PanelCustStr = '') and
            ( (FQueryLayout and not FFolder.NoteAdvOptions.DefaultEnabledForQL[pnl]) or
              (not FQueryLayout and not FFolder.NoteAdvOptions.DefaultEnabledForEL[pnl]) ) then begin

              PanelCustStr := '=';
              DoSave:= true;
         end;

         if PanelCustStr <> '' then begin
            Result:= Result + SEP + Ord(pnl).ToString + '|' + PanelCustStr;
            SEP:= '|';
         end;
     end;

     if DoSave then begin
        RatiosStr:= '';
        if ChangesInRatios then
           RatiosStr:= InternalSizeRatios.ToString;
        Result:= _NodeUIConfig + '=' + BOOLEANSTR[not FQueryLayout] + '|' + RatiosStr + '|' + Result;
     end
     else
        Result:= '';

end;


class function TNNodeUIConfiguration.CreateFromString (NNodeGID: Cardinal; Folder: TKntFolder; Str: string): TNNodeUIConfiguration;
var
   NNode: TNoteNode;
   QueryLayout: boolean;
   Strs: TStrings;

   RatiosStr, PanelCustStr: string;
   i, iFirstPanelCustomiz: integer;
   Pnl: TNEntriesMainPanel;
   PnlUse: TNEntriesPanelUse;
   Config: TFormatSettings;
   PanelConfig: TPanelConfiguration;
   j, NumDeleted, N: integer;

begin
   Result:= nil;

   if Str = '' then exit;

   NNode:= Folder.GetNNodeByGID(NNodeGID);
   if NNode = nil then exit;


   {
     Ex:
        0|0.1354|0.15|0.5|0.5|0.15|0.15|1|2:0:0:0:1:1:1:1:*|5|2:1:0:1:1:0:1:0:1;0;0;0;0;0;1;0;"";;|4|=
        QL                             TL                   C                                     BR

       Layout|SizeRatios|PanelCustomize1|....|PanelCustomizeN
       Layout|SizeRatios|
   }


   NumDeleted:= 0;
   Strs:= TStringList.Create;
   try
     try
       SplitString(Strs, Str, '|', false);
       QueryLayout:= (Strs[0]=BOOLEANSTR[false]);
       Result:= TNNodeUIConfiguration.CreateDefault(NNode, Folder, QueryLayout);

       Config := TFormatSettings.Create('en-US');                             // -> 0.1234

       with Result do begin
          iFirstPanelCustomiz:= 2;
          if Strs[1] <> '' then begin
             FSizeRatios.Top:=                  StrToFloatDef( Strs[1], 0, Config);
             FSizeRatios.Bottom:=               StrToFloatDef( Strs[2], 0, Config);
             FSizeRatios.TLTR:=                 StrToFloatDef( Strs[3], 0, Config);
             FSizeRatios.BLBR:=                 StrToFloatDef( Strs[4], 0, Config);
             FSizeRatios.TopAutoFromHidden:=    StrToFloatDef( Strs[5], 0, Config);
             FSizeRatios.BottomAutoFromHidden:= StrToFloatDef( Strs[6], 0, Config);
             iFirstPanelCustomiz:= 7;
          end;

       end;

       i:= iFirstPanelCustomiz;
       repeat
           if Strs[i] = '' then break;

           Pnl:= TNEntriesMainPanel(Ord(StrToInt(Strs[i])));
           PanelConfig:= Result.GetCreatedPanelConfig(Pnl);

           PanelCustStr:= Strs[i+1];

           if PanelCustStr = 'X' then begin
             for j:= 0 to Length(Result.PanelsConfig) -1 do
                 if (Result.PanelsConfig[j] <> nil) and (Result.PanelsConfig[j].Panel = Pnl) then begin
                    Result.PanelsConfig[j]:= nil;
                    FreeAndNil(PanelConfig);
                    inc(NumDeleted);
                    break;
                 end;
           end
           else
           if PanelCustStr = '=' then begin
              if QueryLayout then
                 PnlUse:= Folder.NoteAdvOptions.DefaultUseForQL[Pnl]
              else
                 PnlUse:= Folder.NoteAdvOptions.DefaultUseForEL[Pnl];
              Result.CreateDefaultPanelConfig(Pnl, PnlUse, NNode);
           end
           else
              PanelConfig.MECustomiz.LoadFromString(PanelCustStr);

           inc(i,2);
       until i >= Strs.Count;


       if NumDeleted > 0 then begin
          N:= Length(Result.PanelsConfig) - NumDeleted;
          j:= -1;
          for i:= 0 to N -1 do begin
             repeat
                 inc(j);
                 if (Result.PanelsConfig[j] <> nil) then begin
                     Result.PanelsConfig[i]:= Result.PanelsConfig[j];
                     break;
                 end;
             until j = Length(Result.PanelsConfig)-1;
          end;
          SetLength(Result.PanelsConfig, N);
       end;


     except
       On E: Exception do
          Result:= nil;
     end;

   finally
      Strs.Free;
   end;

end;



{$ENDREGION}



Initialization

end.
