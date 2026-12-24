unit knt.ui.note;

(****** LICENSE INFORMATION **************************************************

 - This Source Code Form is subject to the terms of the Mozilla Public
 - License, v. 2.0. If a copy of the MPL was not distributed with this
 - file, You can obtain one at http://mozilla.org/MPL/2.0/.

------------------------------------------------------------------------------
 (c) 2007-2025 Daniel Prado Velasco <dprado.keynote@gmail.com> (Spain) [^]
 (c) 2000-2005 Marek Jedlinski <marek@tranglos.com> (Poland)

 [^]: Changes since v. 1.7.0. Fore more information, please see 'README.md'
     and 'doc/README_SourceCode.txt' in https://github.com/dpradov/keynote-nf

 *****************************************************************************)


interface

uses
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Variants, System.Classes, System.Math,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.ExtCtrls, Vcl.StdCtrls,

  gf_misc,
  gf_miscvcl,
  kn_info,
  kn_Const,
  kn_Global,
  kn_KntFolder,
  kn_LocationObj,
  knt.model.note,
  knt.ui.info,
  knt.ui.editor,
  knt.ui.noteEntries,
  knt.App
  ;


type
  TKntNoteEntriesUIArray = Array of TKntNoteEntriesUI;

type
  TKntNoteUI = class(TFrame, INoteUI)
    pnlAuxC: TPanel;
    pnlLeft: TPanel;
    splL: TSplitter;
    pnlAuxC2: TPanel;
    pnlTop: TPanel;
    splT: TSplitter;
    pnlAuxC3: TPanel;
    pnlCenter: TPanel;
    splB: TSplitter;
    pnlBottom: TPanel;
    pnlTL: TPanel;
    splTC: TSplitter;
    pnlTR: TPanel;
    pnlBL: TPanel;
    splBC: TSplitter;
    pnlBR: TPanel;
    procedure splTCMoved(Sender: TObject);
    procedure splBCMoved(Sender: TObject);
    procedure FrameResize(Sender: TObject);
    procedure splBMoved(Sender: TObject);
    procedure splTMoved(Sender: TObject);
    procedure splTCanResize(Sender: TObject; var NewSize: Integer; var Accept: Boolean);
    procedure splLMoved(Sender: TObject);

  private class var
    FColorTxts: TColor;

  private
    FNote: TNote;
    FNNode: TNoteNode;
    FKntFolder: TKntFolder;
    FNNodeDeleted: boolean;

    FNEntriesUI: array[TNEntriesPanel] of TKntNoteEntriesUI;
    FNNodeUIConfig: TNNodeUIConfiguration;
    FNNodeUIConfig_QL, FNNodeUIConfig_EL: TNNodeUIConfiguration;     // To allow query information from another layout (if 'opened')
    FNewNNodeUIConfig: boolean;
    FSelectedNEntriesUI: TKntNoteEntriesUI;
    FQueryLayout: boolean;
    FMultipleVisibleEditors: boolean;
    FHideFocusFlag: boolean;

    FUpdatingOnResize: boolean;
    IncResize: integer;
    FChangingLayout: boolean;
    FsplBMinSize_QL, FsplBMinSize_EL: integer;
    //FReturnToQLFromAllEntriesInSingleMode: boolean;          // See comment (*1) in IntroInEditorOfEntriesUI

    TimerInfoPanel: TTimer;

   {$IF Defined(DEBUG) AND Defined(KNT_DEBUG)}
    FDBGEntriesUI: TKntNoteEntriesUIArray;
   {$ENDIF}

{  // DEBUG
    FEditorL  : TKntRichEdit;
    FEditorTL : TKntRichEdit;
    FEditorTR : TKntRichEdit;
    FEditorBL : TKntRichEdit;
    FEditorBR : TKntRichEdit;
}

    function GetEditor: TKntRichEdit;
    function GetNNode: TNoteNode;
    function GetFolder: TObject;
    function GetSelectedNEntry: TNoteEntry;
    function GetBasicNEntriesLayout: boolean;

  public
    constructor Create(AOwner: TComponent; KntFolder: TKntFolder);
    destructor Destroy; override;
    //procedure TestCreatePanel;

    property Editor : TKntRichEdit read GetEditor;

  public
    property Folder: TKntFolder read FKntFolder;
    property Note: TNote read FNote;
    property NNode: TNoteNode read GetNNode;
    property SelectedNEntry: TNoteEntry read GetSelectedNEntry;
    procedure LoadFromNNode (NNode: TNoteNode; SavePreviousContent: boolean;
                             LayoutToUse: TBasicNEntriesLayout;
                             OfferEditorForNewEntry: boolean = False;
                             TagsToAddToNewEntry: TNoteTagArray = nil;
                             PanelsToLoad: TPanelsToLoad = plAll);
    procedure ReloadFromDataModel;
    procedure ReloadMetadataFromDataModel(ReloadTags: boolean = true);
    procedure SaveToDataModel;
    procedure ReloadNoteName;
    procedure ConfigureEditor;
    procedure SetAsDefaultLayoutInFolder(var NoteAdvOptions: TNoteAdvancedOptions);
    procedure ResetPanelSizes (QL: boolean);

  protected
    procedure SetInfoPanelHidden(value: boolean);

  protected
    function GetNEntriesUI (Panel: TNEntriesPanel): TKntNoteEntriesUI; overload;
    function GetNEntriesUI (Editor: TKntRichEdit): TKntNoteEntriesUI; overload;
    procedure NewEntryRequested(ReqFromEditor: TKntRichEdit);
    procedure SelectNextEntry;
    procedure SelectPreviousEntry;
    procedure CreateNewEntry(ReqFromNEntriesUI: TKntNoteEntriesUI); overload;
    procedure EditInInMultiEntries(ReqFromNEntriesUI: TKntNoteEntriesUI; NEntry: TNoteEntry; NewEntry: boolean;
                                   TagsToAddToNewEntry: TNoteTagArray = nil;
                                   SS: integer=-1; SL: integer=-1);
    procedure IntroInEditorOfEntriesUI(RequestedFromEditor: TKntRichEdit; CtrlDown: boolean);
    procedure SwitchToLayout(ToEditingLayout: boolean; NEntriesUI: TKntNoteEntriesUI);
    procedure EditorChangedInEmptyPanel(Editor: TKntRichEdit);
    procedure UpdateFMultipleVisibleEditors;
    procedure TimerInfoTimer(Sender: TObject);
    function GetHideFocusFlag: boolean;
    procedure SetHideFocusFlag(value: boolean);

 public
    procedure NEntriesUIEditorEnter(Sender: TObject);
    function GetSelectedNEntriesUI (Editor: TKntRichEdit): TObject;
    property SelectedNEntriesUI: TKntNoteEntriesUI read FSelectedNEntriesUI;
    function GetNEntriesUITargetForJump(LocationObj: TObject): TObject;
    procedure GetPanelConfigOrderForFindSearch(NNode: TNoteNode; NEntry: TNoteEntry; TagsIncl: TNoteTagArray; var DescendingOrder: boolean);
    function GetPanelConfigForFindSelection(NNodeUIConfig: TNNodeUIConfiguration; NEntry: TNoteEntry; TagsIncl: TNoteTagArray = nil): TPanelConfiguration;
    function GetNEntriesUITargetForFindSelection(NEntry: TNoteEntry; TagsIncl: TNoteTagArray = nil): TObject;
    function MultipleVisibleEditors: boolean;
    function NumberOfVisibleEntries(Panel: TNEntriesPanel): integer;
    function NavigatePanels(NavDirection: TNavDirection): boolean;
    procedure ToggleMaximizeSelectedPanel;
    procedure KeepInfoPanelTemporarilyVisible;
    property HideFocusFlag: boolean read GetHideFocusFlag write SetHideFocusFlag;
    procedure SetBGColorInEditors(Color: TColor);
    procedure SetEditorZoom( ZoomValue : integer; const ZoomString : string; Increment: integer= 0);
    procedure RestoreZoomGoal;
    procedure RefreshHeaderOfEntries(OnlyNEntry: TNoteEntry = nil);
    procedure ApplyChangeInPanelCustomiz(MECustomiz: TMEPanelCustomization; ForceApplyFilter: boolean; IgnorePanel: TNEntriesPanel);
    procedure ReconsiderVisibilityOfHiddenPanels;
    procedure ReconsiderVisibilityOfEntries;
    procedure ReconsiderFilteredStatusOnEncryptedEntries;
    procedure ShowHiddenEntries;
    procedure HideHiddenRevealed;
    procedure ModifiedMetadataOfEntry(NEntry: TNoteEntry);
    //property ReturnToQLFromAllEntriesInSingleMode: boolean read FReturnToQLFromAllEntriesInSingleMode write FReturnToQLFromAllEntriesInSingleMode;
    procedure ClearFilterInfoInAllEntries;
    procedure SwitchLayout(RequestedFromEditor: TKntRichEdit);
    procedure EditEntry(RequestedFromEditor: TKntRichEdit);
    function IsQueryLayout: boolean;
    function EntryIsContainedInTagLinkedPanels(NEntry: TNoteEntry): boolean;


   {$IF Defined(DEBUG) AND Defined(KNT_DEBUG)}
    function GetDBG_NEntriesUI(): TKntNoteEntriesUIArray;
   {$ENDIF}

  protected
    procedure FixPossibleProblemWith0HeigthPanels;
    procedure CancelMaximizedPanel;
  public
    procedure Refresh;
    procedure ShowLeftPanel(value: boolean);
    procedure ShowTopPanels(value: boolean);
    procedure ShowBottomPanels(value: boolean);
    procedure ShowPanelsTop(TL, TR: boolean);
    procedure ShowPanelsBottom(BL, BR: boolean);
    procedure ToggleMaximizeMainPanel (Panel: TNEntriesMainPanel);
    procedure RestoreSplits;
    function GetPanel (Panel: TNEntriesPanel): TPanel;
    procedure ShowEntriesUIPanel(Panel: TNEntriesMainPanel; Show: boolean);
    procedure PanelEmpty(Panel: TNEntriesMainPanel; WithoutVisibleEntries: boolean);
    procedure ReviewInfoBarVisibility;
    property ChangingLayout: boolean read FChangingLayout;
    procedure RefreshPanelsLayout;
    function GetNNodeUIConfig: TNNodeUIConfiguration;
    procedure CheckChangeInEnabledPanels(EnabledPanelsForLayout: TNEntriesPanelEnabledArray);
    procedure TreeFocused;
    procedure SetMargins;
    //procedure TestPanels;

  protected
    function GetReadOnly: boolean;
    procedure SetReadOnly( AReadOnly : boolean );

  protected
    function GetImagesInstances: TImageIDs;
    property ImagesInstances: TImageIDs read GetImagesInstances;
    procedure ResetImagesReferenceCount;
    procedure ReloadImagesOnEditor;
    procedure ReconsiderImageDimensionGoalsOnEditor (Selection: boolean; ImagesMode: TImagesMode);
    procedure SetImagesMode(ImagesMode: TImagesMode);

  public
    procedure SetOnEnter(AEvent: TNotifyEvent);
    procedure SetOnMouseUpOnNote(AEvent: TNotifyEvent);
    procedure SetOnMouseMoveOnNote(AEvent: TNotifyEvent);
    procedure SetFocusOnEditor;
    procedure NNodeDeleted;
    function GetNNodeDeleted: boolean;

  public
    procedure RefreshTags;
    procedure EditTags;
  end;



implementation

{$R *.dfm}

uses
  kn_ImagesUtils,
  kn_VCLControlsMng,
  kn_LinksMng,
  kn_EditorUtils,
  knt.RS;



// Create  / Destroy =========================================

{$REGION Create / Destroy}

constructor TKntNoteUI.Create(AOwner: TComponent; KntFolder: TKntFolder);
var
  p: TNEntriesPanel;
begin
   inherited Create(AOwner);

   splL.Width:=  SPLT_WIDTH;
   splTC.Width:= SPLT_WIDTH;
   splBC.Width:= SPLT_WIDTH;
   splT.Height:= SPLT_WIDTH;
   splB.Height:= SPLT_WIDTH;

   FKntFolder:= KntFolder;
   FNNode:= nil;
   FNote:= nil;
   FMultipleVisibleEditors:= false;
   FHideFocusFlag:= false;
   FQueryLayout:= true;
   FChangingLayout:= false;
   FNNodeUIConfig:= nil;
   FNNodeUIConfig_QL:= nil;
   FNNodeUIConfig_EL:= nil;
   FsplBMinSize_QL:= 29;
   FsplBMinSize_EL:= 29;

   for p := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
      FNEntriesUI[p]:= nil;

   FNEntriesUI[pnCenter]:= TKntNoteEntriesUI.Create( PnlCenter, Self );
   FNEntriesUI[pnCenter].Parent:= PnlCenter;
   FSelectedNEntriesUI:= FNEntriesUI[pnCenter];

   //TestCreatePanel;

   FUpdatingOnResize:= false;
   TimerInfoPanel:= TTimer.Create(Self);
   TimerInfoPanel.Enabled := false;
   TimerInfoPanel.Interval := 1300;  // 1,3 seconds
   TimerInfoPanel.OnTimer:= TimerInfoTimer;

   OnResize:= FrameResize;
end;


destructor TKntNoteUI.Destroy;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if FNEntriesUI[p] <> nil then
         FreeAndNil(FNEntriesUI[p]);

   TimerInfoPanel.Free;

   inherited;
end;

{
procedure TKntNoteUI.TestCreatePanel;
begin
   FTLTR_Ratio:= 0.5;
   FBLBR_Ratio:= 0.5;
   FTopOther_Ratio:= pnlTop.Height / Self.Height;
   FBottomOther_Ratio:= pnlBottom.Height / Self.Height;

   FEditorL := TKntRichEdit.Create( pnlLeft );
   FEditorL.Parent := pnlLeft;
   FEditorL.Align := alClient;
   FEditorTL := TKntRichEdit.Create( pnlTL );
   FEditorTL.Parent := pnlTL;
   FEditorTL.Align := alClient;
   FEditorTR := TKntRichEdit.Create( pnlTR );
   FEditorTR.Parent := pnlTR;
   FEditorTR.Align := alClient;
   FEditorBL := TKntRichEdit.Create( pnlBL );
   FEditorBL.Parent := pnlBL;
   FEditorBL.Align := alClient;
   FEditorBR := TKntRichEdit.Create( pnlBR );
   FEditorBR.Parent := pnlBR;
   FEditorBR.Align := alClient;
end;
}

{$ENDREGION}


// Controls. Events

{$REGION Controls. Properties and Events }

function TKntNoteUI.GetEditor: TKntRichEdit;
begin
  Result:= FSelectedNEntriesUI.Editor;
end;


function TKntNoteUI.GetReadOnly: boolean;
begin
   Result:= FNEntriesUI[pnCenter].ReadOnly;
end;

procedure TKntNoteUI.SetReadOnly( AReadOnly : boolean );
begin
   FNEntriesUI[pnCenter].ReadOnly:= AReadOnly;
end;


procedure TKntNoteUI.SetOnEnter(AEvent: TNotifyEvent);
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].SetOnEnter(AEvent);
end;

procedure TKntNoteUI.SetOnMouseUpOnNote(AEvent: TNotifyEvent);
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].SetOnMouseUpOnNote(AEvent);
end;

procedure TKntNoteUI.SetOnMouseMoveOnNote(AEvent: TNotifyEvent);
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].SetOnMouseMoveOnNote(AEvent);
end;


procedure TKntNoteUI.SetInfoPanelHidden(value: boolean);
var
  p: TNEntriesPanel;
  DisplayingInfoPanelAtBottom: boolean;
  IncH: integer;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) then
         FNEntriesUI[p].InfoPanelHidden:= value;

   if not value then
      TimerInfoPanel.Enabled:= True;

   DisplayingInfoPanelAtBottom:= ((FNEntriesUI[pnBL] <> nil) and FNEntriesUI[pnBL].OnUse and (FNEntriesUI[pnBL].PanelConfig.ShowEditorInfoPanel)) or
                                 ((FNEntriesUI[pnBR] <> nil) and FNEntriesUI[pnBR].OnUse and (FNEntriesUI[pnBR].PanelConfig.ShowEditorInfoPanel));

   if value or (MultipleVisibleEditors and not DisplayingInfoPanelAtBottom) then
      splB.MinSize:= HEIGHT_REDUCED_TO_HIDDEN
   else begin
      splB.MinSize:= 29;
      if (pnlBottom.Height > 0) and (pnlBottom.Height < 29) then begin
         incH:= 29 - pnlBottom.Height;
         pnlCenter.Height:= pnlCenter.Height - IncH;
         FNNodeUIConfig.Bottom_Ratio:= pnlBottom.Height / Self.Height;
      end;
   end;

   if FQueryLayout then
      FsplBMinSize_QL:= splB.MinSize
   else
      FsplBMinSize_EL:= splB.MinSize;
end;


procedure TKntNoteUI.SetFocusOnEditor;
begin
   FSelectedNEntriesUI.SetFocusOnEditor;
end;


{$ENDREGION}

// Panels =========================================

{$REGION Panels }

procedure TKntNoteUI.ShowLeftPanel(value: boolean);
begin
   splL.Visible:= value;

   if pnlLeft.Visible = value then
      exit;

   pnlLeft.Visible:= value;
   pnlBL.Width:= Round(pnlBottom.Width * FNNodeUIConfig.BLBR_Ratio);
   pnlTL.Width:= Round(pnlTop.Width * FNNodeUIConfig.TLTR_Ratio);
   if value then
      splL.Left:= pnlLeft.Width;
end;

procedure TKntNoteUI.ShowTopPanels(value: boolean);
var
   IncResize: integer;
begin
   if pnlTop.Visible = value then
      exit;

   pnlTop.Visible:= value;
   splT.Visible:= value;
   IncResize:= pnlTop.Height;
   if value then begin
      pnlTop.Height:= Round(Self.Height * FNNodeUIConfig.Top_Ratio);
      splT.Top := pnlTop.Height + SPLT_WIDTH;
      IncResize:= - IncResize;
   end
   else begin
      pnlTL.Visible:= False;
      pnlTR.Visible:= False;
   end;

   if pnlBottom.visible then
      pnlCenter.Height:= pnlCenter.Height + IncResize;
end;


procedure TKntNoteUI.splBCMoved(Sender: TObject);
begin
   FNNodeUIConfig.BLBR_Ratio:= pnlBL.Width / pnlBottom.Width;
end;

procedure TKntNoteUI.splBMoved(Sender: TObject);
begin
  if CtrlDown then begin
     FNNodeUIConfig.BottomAutoFromHidden_Ratio:= Max(0.15, pnlBottom.Height / Self.Height);
     FrameResizePendingInNoteUI:= Self;
  end
  else
     FNNodeUIConfig.Bottom_Ratio:= pnlBottom.Height / Self.Height;

end;

procedure TKntNoteUI.splLMoved(Sender: TObject);
begin
   pnlBL.Width:= Round(pnlBottom.Width * FNNodeUIConfig.BLBR_Ratio);
   pnlTL.Width:= Round(pnlTop.Width * FNNodeUIConfig.TLTR_Ratio);
end;

procedure TKntNoteUI.splTCMoved(Sender: TObject);
begin
   FNNodeUIConfig.TLTR_Ratio:= pnlTL.Width / pnlTop.Width;
end;

procedure TKntNoteUI.splTCanResize(Sender: TObject; var NewSize: Integer; var Accept: Boolean);
begin
  IncResize:= (NewSize - pnlTop.Height);
  if not FUpdatingOnResize and pnlBottom.Visible then begin
    FNEntriesUI[pnCenter].Editor.BeginUpdate;
    if FNEntriesUI[pnBL] <> nil then
       FNEntriesUI[pnBL].Editor.BeginUpdate;
    if FNEntriesUI[pnBR] <> nil then
       FNEntriesUI[pnBR].Editor.BeginUpdate;
    FUpdatingOnResize:= True;
  end;
end;

procedure TKntNoteUI.splTMoved(Sender: TObject);
begin

  if pnlTop.Height <= HEIGHT_REDUCED_TO_HIDDEN then begin
     FNNodeUIConfig.Top_Ratio:= RATIO_EQUIV_HIDDEN;
     pnlTop.Height:=  HEIGHT_REDUCED_TO_HIDDEN;
     splT.Top:=       HEIGHT_REDUCED_TO_HIDDEN;
  end
  else
  if CtrlDown then begin
     FNNodeUIConfig.TopAutoFromHidden_Ratio:= Max(0.15, pnlTop.Height / Self.Height);
     FrameResizePendingInNoteUI:= Self;
  end
  else
     FNNodeUIConfig.Top_Ratio:= pnlTop.Height / Self.Height;

  if pnlBottom.Visible and FUpdatingOnResize then begin
     pnlCenter.Height:= pnlCenter.Height - IncResize;
     FNEntriesUI[pnCenter].Editor.EndUpdate;
     if FNEntriesUI[pnBL] <> nil then
        FNEntriesUI[pnBL].Editor.EndUpdate;
     if FNEntriesUI[pnBR] <> nil then
        FNEntriesUI[pnBR].Editor.EndUpdate;

     FUpdatingOnResize:= False;
  end;

end;



procedure TKntNoteUI.ShowBottomPanels(value: boolean);
begin
   if pnlBottom.Visible = value then
      exit;

   pnlBottom.Visible:= value;
   if value then begin
      pnlCenter.Align:= alTop;
      pnlCenter.Height:= pnlAuxC3.Height - Round(Self.Height * FNNodeUIConfig.Bottom_Ratio) - SPLT_WIDTH;
      splB.Top := pnlBottom.Top - SPLT_WIDTH;
   end
   else begin
      pnlBL.Visible:= False;
      pnlBR.Visible:= False;
      pnlCenter.Align:= alClient;
   end;

   splB.Visible:= value;
end;

procedure TKntNoteUI.ShowPanelsTop(TL, TR: boolean);
begin
   if not (TL or TR) then
      ShowTopPanels(false)

   else begin
      ShowTopPanels(true);
      if (pnlTL.Visible = TL) and (pnlTR.Visible = TR) then
          exit;

      pnlTL.Visible:= TL;
      pnlTR.Visible:= TR;
      if TL and TR then begin
         pnlTL.Align:= alLeft;
         pnlTR.Align:= alClient;
         pnlTL.Width:= Round(pnlTop.Width * FNNodeUIConfig.TLTR_Ratio);
         splTC.Visible:= True;
         splTC.Left:= pnlTL.Width;
      end
      else begin
        splTC.Visible:= False;
        if not TL then
           pnlTR.Align:= alClient;
        if not TR then
           pnlTL.Align:= alClient;
      end;
   end;
end;

procedure TKntNoteUI.ShowPanelsBottom(BL, BR: boolean);
begin
   if not (BL or BR) then
      ShowBottomPanels(false)

   else begin
      ShowBottomPanels(true);
      if (pnlBL.Visible = BL) and (pnlBR.Visible = BR) then
          exit;

      pnlBL.Visible:= BL;
      pnlBR.Visible:= BR;
      if BL and BR then begin
         pnlBL.Align:= alLeft;
         pnlBR.Align:= alClient;
         pnlBL.Width:= Round(pnlBottom.Width * FNNodeUIConfig.BLBR_Ratio);
         splBC.Visible:= True;
         splBC.Left:= pnlBL.Width;
      end
      else begin
        splBC.Visible:= False;
        if not BL then
           pnlBR.Align:= alClient;
        if not BR then
           pnlBL.Align:= alClient;
      end;
   end;
end;


procedure TKntNoteUI.FrameResize(Sender: TObject);
var
   H: integer;
begin
   if FNNodeUIConfig = nil then exit;

   if pnlBL.Visible and pnlBR.Visible then
      pnlBL.Width:= Round(pnlBottom.Width * FNNodeUIConfig.BLBR_Ratio);
   if pnlTL.Visible and pnlTR.Visible then
      pnlTL.Width:= Round(pnlTop.Width * FNNodeUIConfig.TLTR_Ratio);
   if pnlTop.Visible then begin
      H:= Round(Self.Height * FNNodeUIConfig.Top_Ratio);
      if (H < 4) and (FNNodeUIConfig.MaximizedPanel = pnNone) then
         H:= 4;
      pnlTop.Height:= H;
   end;
   if pnlBottom.Visible then begin
      H:= pnlAuxC3.Height - Round(Self.Height * FNNodeUIConfig.Bottom_Ratio);
      if FNNodeUIConfig.MaximizedPanel = pnNone then
         dec(H, SPLT_WIDTH);
      pnlCenter.Height:= H;
   end;
end;


function TKntNoteUI.GetPanel (Panel: TNEntriesPanel): TPanel;
begin
   case Panel of
     pnCenter: Result:= pnlCenter;
     pnTL: Result:= pnlTL;
     pnTR: Result:= pnlTR;
     pnBL: Result:= pnlBL;
     pnBR: Result:= pnlBR;
   end;
end;

procedure TKntNoteUI.RestoreSplits;
var
  TL, TR: boolean;
  BL, BR: boolean;
  pnl: TNEntriesPanel;
begin
   if pnlTop.Visible then begin
       splT.Visible:= True;
       splT.Top := pnlTop.Height + SPLT_WIDTH;
       TL:= pnlTL.Visible;
       TR:= pnlTR.Visible;
       if TL and TR then begin
          splTC.Visible:= True;
          splTC.Left:= pnlTL.Width;
       end
       else
         splTC.Visible:= False;
   end;

   if pnlBottom.Visible then begin
       splB.Top := pnlBottom.Top - SPLT_WIDTH;
       splB.Visible:= true;
       BL:= pnlBL.Visible;
       BR:= pnlBR.Visible;
       if BL and BR then begin
          splBC.Visible:= True;
          splBC.Left:= pnlBL.Width;
       end
       else
         splBC.Visible:= False;
   end;

   FixPossibleProblemWith0HeigthPanels;
end;


{
 If, while a panel is maximized (which forces splits using ratios —e.g., FNNodeUIConfig.BLBR_Ratio— which can be 0),
 we move to another node and then restore it, some editors don't seem to register the change. Even though the height of the panel
 containing them is greater than 0, they continue to display a height of 0. I've verified that assigning them focus reactivates
 them and restores the correct height. We should also check the .Top properties of the information bar controls, as they might be
 displaying negative values for those properties for a similar reason.
 None of this occurs if we use maximize/restore without leaving the node.
}
procedure TKntNoteUI.FixPossibleProblemWith0HeigthPanels;
var
  Pnl: TNEntriesPanel;
  Panel: TPanel;
  Fixed, TreeWasFocused, EdgePanel: boolean;
  NEntriesUI, FocusedNEntriesUI: TKntNoteEntriesUI;
  DoCheck: boolean;
begin
   TreeWasFocused:= ActiveTreeUI.Focused;
   FocusedNEntriesUI:= FSelectedNEntriesUI;

   Fixed:= false;
   for Pnl := Low(TNEntriesPanel) to High(TNEntriesPanel) do begin
       NEntriesUI:= FNEntriesUI[Pnl];
       Panel:= GetPanel(Pnl);

       DoCheck:= false;
       if KeyOptions.EditorInfoPanelTop then
          EdgePanel:= Pnl in [pnTL, pnTR]
       else
          EdgePanel:= Pnl in [pnBL, pnBR];
       DoCheck:= (NEntriesUI <> nil)  and NEntriesUI.OnUse and ( (EdgePanel and (Panel.Height > NEntriesUI.pnlEntries.Height))
                                                                   or (not EdgePanel and (Panel.Height > HEIGHT_REDUCED_TO_HIDDEN)) );

       if DoCheck then begin
           if (NEntriesUI.txtTags.Top < 0) or (NEntriesUI.txtName.Top < 0) or (NEntriesUI.pnlButtons.Top < 0) then
              NEntriesUI.SetTopInControlsOfInfoPanel;
           NEntriesUI.pnlEntries.Width:= Panel.Width;
           if NEntriesUI.Editor.Height = 0 then begin
              NEntriesUI.SetFocusOnEditor;
              Fixed:= true;
           end;
       end;
   end;

   if Fixed then begin
      FSelectedNEntriesUI:= FocusedNEntriesUI;
      FSelectedNEntriesUI.SetFocusOnEditor;
      if TreeWasFocused then begin
         IGNORE_TVFocusChanged:= True;

         ActiveFolder.SetFocusOnTree;

         IGNORE_TVFocusChanged:= False;
      end;
   end;
end;


procedure TKntNoteUI.ToggleMaximizeMainPanel (Panel: TNEntriesMainPanel);
var
  pnl: TPanel;
begin
 if not MultipleVisibleEditors then exit;

 LockControl(pnlAuxC, True);
 try

   FHideFocusFlag:= false;
   pnl:= GetPanel(panel);
   if not (pnl.Visible and (FNEntriesUI[Panel] <> nil)) then exit;

   if FNNodeUIConfig.MaximizedPanel = pnNone then begin
      FNNodeUIConfig.MaximizedPanel:= Panel;
      if not ActiveFolder.EditorInfoPanelHidden then
         FSelectedNEntriesUI.PanelConfig.ShowEditorInfoPanel:= True;
   end
   else begin
      FNNodeUIConfig.MaximizedPanel:= pnNone;
      FSelectedNEntriesUI.PanelConfig.ShowEditorInfoPanel:= (FNNodeUIConfig.GetWhereToShowEditorInfoBar = Panel);
   end;

   FSelectedNEntriesUI.PanelConfig.Maximized:= (FNNodeUIConfig.MaximizedPanel <> pnNone);
   FSelectedNEntriesUI.ReconsiderColorInfoPanel;

   splT.Visible:= False;
   splB.Visible:= False;
   splBC.Visible:= False;
   splTC.Visible:= False;


   FrameResize(nil);
   if FNNodeUIConfig.MaximizedPanel = pnNone then
       RestoreSplits;

   FSelectedNEntriesUI.ReconsiderEditorInfoBarVisibility;

 finally
    LockControl(pnlAuxC, False);
    FrameResize(nil);
 end;
end;


procedure TKntNoteUI.CancelMaximizedPanel;
begin
   splT.Visible:= False;
   splB.Visible:= False;
   splBC.Visible:= False;
   splTC.Visible:= False;
   FrameResize(nil);
   RestoreSplits;
end;

procedure TKntNoteUI.ShowEntriesUIPanel(Panel: TNEntriesMainPanel; Show: boolean);
var
  NEntriesUI: TKntNoteEntriesUI;
  TL, TR: boolean;
  BL, BR: boolean;
  Pnl: TPanel;

begin
   if Panel = pnCenter then exit;

   NEntriesUI:= GetNEntriesUI(Panel);
   Pnl:= GetPanel(Panel);

   NEntriesUI.PanelHidden:= not Show;
   UpdateFMultipleVisibleEditors;

   if Panel in [pnTL, pnTR] then begin
      TL:= pnlTL.Visible;
      TR:= pnlTR.Visible;
      if Pnl = pnlTL then
         TL:= Show
      else
         TR:= Show;
      ShowPanelsTop(TL, TR);
   end
   else
   if Panel in [pnBL, pnBR] then begin
      BL:= pnlBL.Visible;
      BR:= pnlBR.Visible;
      if Pnl = pnlBL then
         BL:= Show
      else
         BR:= Show;
      ShowPanelsBottom(BL, BR);
   end;

   ReviewInfoBarVisibility;
end;


procedure TKntNoteUI.PanelEmpty(Panel: TNEntriesMainPanel; WithoutVisibleEntries: boolean);
var
  NEntriesUI: TKntNoteEntriesUI;
begin
   NEntriesUI:= GetNEntriesUI(Panel);
   if NEntriesUI = nil then exit;

   if FQueryLayout and WithoutVisibleEntries and (NEntriesUI.PanelConfig.Panel <> pnCenter) and
      not NEntriesUI.PanelConfig.MECustomiz.Filter.Enabled then
         ShowEntriesUIPanel(NEntriesUI.PanelConfig.Panel, False)
   else begin
      NEntriesUI.Editor.OnEditorChanged := EditorChangedInEmptyPanel;
      DisableChangedInEmptyPanelAt:= now;
   end;
end;


procedure TKntNoteUI.ReviewInfoBarVisibility;
var
  pnl, PnlWithEditorInfoPanel: TNEntriesMainPanel;

begin
   if not FChangingLayout and FQueryLayout then begin
      UpdateFMultipleVisibleEditors;
      PnlWithEditorInfoPanel:= FNNodeUIConfig.GetWhereToShowEditorInfoBar;

      if FNEntriesUI[PnlWithEditorInfoPanel].PanelConfig.ShowEditorInfoPanel then exit;

      for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
          if (FNEntriesUI[Pnl] <> nil) and FNEntriesUI[Pnl].OnUse and (FNEntriesUI[Pnl].PanelConfig <> nil) then begin
             FNEntriesUI[Pnl].PanelConfig.ShowEditorInfoPanel:= (Pnl = PnlWithEditorInfoPanel);
             if not FNEntriesUI[Pnl].PanelConfig.Hidden then
                FNEntriesUI[Pnl].ReconsiderEditorInfoBarVisibility
             else
                FNEntriesUI[Pnl].HideTemporarilyEditorInfoBar;
          end;
   end;
end;

function TKntNoteUI.GetNNodeUIConfig: TNNodeUIConfiguration;
begin
  Result:= FNNodeUIConfig;
end;

procedure TKntNoteUI.RefreshPanelsLayout;
begin
   LockControl(pnlAuxC, True);
   try
     FrameResize(nil);
     FSelectedNEntriesUI.ReconsiderEditorInfoBarVisibility;

   finally
     LockControl(pnlAuxC, false);
   end;

end;


function TKntNoteUI.EntryIsContainedInTagLinkedPanels(NEntry: TNoteEntry): boolean;
var
  i: integer;
begin
   Result:= false;
   if NEntry.Tags = nil then exit;

   for i:= 0 to Length(FNNodeUIConfig.PanelsConfig) -1 do begin
      if (FNNodeUIConfig.PanelsConfig[i].Use <> pnuShowTagLinkedEntries) or FNNodeUIConfig.PanelsConfig[i].Hidden then continue;
      if NEntry.HasTags(FNNodeUIConfig.PanelsConfig[i].LinkedTags) then
         exit(true);
   end;
end;


procedure TKntNoteUI.CheckChangeInEnabledPanels(EnabledPanelsForLayout: TNEntriesPanelEnabledArray);
var
  pnl: TNEntriesMainPanel;
  CurrentEnabledPanelsForLayout: TNEntriesPanelEnabledArray;
  PnlUse: TNEntriesPanelUse;
  PanelConfig: TPanelConfiguration;
  NumDeleted, N: integer;
  i, j: integer;
  Changes: boolean;
begin
   CurrentEnabledPanelsForLayout:= FNNodeUIConfig.GetEnabledPanels;
   Changes:= false;

   for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
       if (CurrentEnabledPanelsForLayout[pnl] <> EnabledPanelsForLayout[pnl]) then begin
          Changes:= true;
          break;
       end;

   if not Changes then exit;

   SaveToDataModel;

   NumDeleted:= 0;
   for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
       if (CurrentEnabledPanelsForLayout[pnl] <> EnabledPanelsForLayout[pnl]) and not EnabledPanelsForLayout[pnl] then begin
          PanelConfig:= FNNodeUIConfig.GetCreatedPanelConfig(pnl);
          if PanelConfig <> nil then begin
             for i:= 0 to Length(FNNodeUIConfig.PanelsConfig) -1 do
                 if (FNNodeUIConfig.PanelsConfig[i] <> nil) and (FNNodeUIConfig.PanelsConfig[i].Panel = pnl) then begin
                    GetNEntriesUI(Pnl).SetAsUnused;
                    FNNodeUIConfig.PanelsConfig[i]:= nil;
                    FreeAndNil(PanelConfig);
                    inc(NumDeleted);
                    break;
                 end;
          end;
       end;

    if NumDeleted > 0 then begin
       N:= Length(FNNodeUIConfig.PanelsConfig) - NumDeleted;
       j:= -1;
       for i:= 0 to N -1 do begin
          repeat
              inc(j);
              if (FNNodeUIConfig.PanelsConfig[j] <> nil) then begin
                  FNNodeUIConfig.PanelsConfig[i]:= FNNodeUIConfig.PanelsConfig[j];
                  break;
              end;
          until j = Length(FNNodeUIConfig.PanelsConfig)-1;
       end;
       SetLength(FNNodeUIConfig.PanelsConfig, N);
    end;


   for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
       if (CurrentEnabledPanelsForLayout[pnl] <> EnabledPanelsForLayout[pnl]) and EnabledPanelsForLayout[pnl]then begin
          PanelConfig:= FNNodeUIConfig.GetCreatedPanelConfig(pnl);

          if FNNodeUIConfig.QueryLayout then
             PnlUse:= Folder.NoteAdvOptions.DefaultUseForQL[pnl]
          else
             PnlUse:= Folder.NoteAdvOptions.DefaultUseForEL[pnl];

          if PnlUse = pnuHidePanel then continue;                               // It shouldn't
          if PanelConfig <> nil then continue;    // ,,

          Changes:= true;
          FNNodeUIConfig.CreateDefaultPanelConfig (pnl, PnlUse, FNNode);
       end;

   LoadFromNNode(FNNode, False, neLastLayout);   // The content will have been saved previously (from TKntNoteEntriesUI.btnOptionsClick)

end;


procedure TKntNoteUI.TreeFocused;
begin
{
 *1 Commented: When AutoExpandInPanels option is enabled -> The TL, TR, BL, and BR panels will expand when they are focused.
 This line here prevented the panel to keep been expanded when moving the focus to the tree.
    See TKntApp.TreeFocused and commit 8875c57de (25/5/26) "Entries: New option, AutoExpandInPanels -> The TL, TR, BL,
    and BR panels will expand when they are focused"

 However this lead to forget the panel with the focus and also it is not clear that this behaviour is better.
 In fact, when the focus is moved to another control, like Resource panel, the expanded panel is not restored to its normal size.
 Really it seems better to avoid many size changes.
}
//   FNNodeUIConfig.FocusedPanel:= pnNone;    // *1
end;


{
procedure TKntNoteUI.TestPanels;
begin
  FEditorL.Text := 'Left';
  FEditorBL.Text := 'BL';
  FEditorBR.Text := 'BR';
  FEditorTL.Text := 'TL';
  FEditorTR.Text := 'TR';

  ShowLeftPanel(False);
  Application.ProcessMessages;
  ShowLeftPanel(True);
  Application.ProcessMessages;

  ShowTopPanels(False);
  Application.ProcessMessages;
  ShowTopPanels(True);
  Application.ProcessMessages;

  ShowBottomPanels(False);
  Application.ProcessMessages;
  ShowBottomPanels(True);
  Application.ProcessMessages;


  ShowBottomPanels(False);
  Application.ProcessMessages;
  ShowPanelsBottom(True, False);
  Application.ProcessMessages;
  ShowPanelsBottom(False, True);
  Application.ProcessMessages;
  ShowPanelsBottom(True, True);
  Application.ProcessMessages;
  ShowPanelsBottom(False, False);
  Application.ProcessMessages;
  ShowBottomPanels(True);


  ShowTopPanels(False);
  Application.ProcessMessages;
  ShowPanelsTop(True, False);
  Application.ProcessMessages;
  ShowPanelsTop(True, True);
  Application.ProcessMessages;
  ShowPanelsTop(False, False);
  Application.ProcessMessages;
  ShowPanelsTop(False, True);
  Application.ProcessMessages;
  ShowTopPanels(True);
  Application.ProcessMessages;

  ShowPanelsBottom(True, True);
  Application.ProcessMessages;
  ShowPanelsTop(True, True);
  Application.ProcessMessages;
end;
}

{$ENDREGION}


// Entries =========================================

{$REGION Entries }

function TKntNoteUI.GetNEntriesUI (Panel: TNEntriesPanel): TKntNoteEntriesUI;
var
  pnl: TPanel;
begin
   pnl:= GetPanel(panel);
   if FNEntriesUI[Panel] =  nil then begin
      FNEntriesUI[Panel]:= TKntNoteEntriesUI.Create(pnl, Self );
      SetUpEditor(FNEntriesUI[Panel].Editor, Folder.ZoomGoal);
      FNEntriesUI[Panel].Parent:= pnl;
      // We call UpdateEditor after having set the Parent property of the assigned TKntNoteEntriesUI object
      // as indicated in comment *1 in TKntNoteEntriesUI.Create
      UpdateEditor (FNEntriesUI[Panel].Editor, FKntFolder, true); // do this BEFORE placing RTF text in editor
   end;

   Result:= FNEntriesUI[Panel];
end;


function TKntNoteUI.GetNEntriesUI (Editor: TKntRichEdit): TKntNoteEntriesUI;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].Editor = Editor) then
         exit (FNEntriesUI[p]);

   Result:= nil;
end;

function TKntNoteUI.GetSelectedNEntriesUI (Editor: TKntRichEdit): TObject;
begin
   Result:= GetNEntriesUI(Editor);
end;


function TKntNoteUI.GetNEntriesUITargetForJump(LocationObj: TObject): TObject;
var
  Content: TContentInMultiEntryMode;
  MainEntriesUI, MaximizedEntriesUI: TKntNoteEntriesUI;
  NEntry: TNoteEntry;
  Location: TLocation;

type
  TFindPanelType = (fTagLinkedPanel, fSelectedEntryPanel);

  function FindNEntriesUI(Find: TFindPanelType): TKntNoteEntriesUI;
  var
    p : TNEntriesPanel;
    NEntrUI: TKntNoteEntriesUI;
  begin
      Result:= nil;
      for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do begin
         NEntrUI:= FNEntriesUI[p];
         if (NEntrUI = nil) or not NEntrUI.OnUse then continue;

         case Find of
           fTagLinkedPanel:
                if (NEntrUI.PanelConfig.Use <> pnuShowTagLinkedEntries) or
                    not NEntry.HasTags(NEntrUI.PanelConfig.LinkedTags)  then continue;

           fSelectedEntryPanel:
                if (NEntrUI.PanelConfig.Use <> pnuShowSelectedEntry) then continue;
         end;

         if NEntrUI.EntryWithNoAlteredContent(NEntry, True) then
            exit (NEntrUI);
      end;
  end;


begin                                                                           // ** TODO: Inmersive Mode

 {

  Search order (in all cases, 'including the searched entry')

  1- Maximized panel in Multi-Entry mode or in Single-Entry mode with that entry selected
     Could be previously switched to Single-Entry mode if it is in Multi-Entry mode and is displaying
     only fragments of that entry or that entry with folded blocks removed or expanded


  Look for a panel in which the entry is visible (not filtered out or hidden)
  and in which, if the panel is in Multi-Entry mode, the entry is not displayed merely as fragments, nor
  with folded blocks removed (*), following this order:

  2- Panel registered in Location (if any)

  3- "All entries" panel (Main)  TNEntriesPanelUse = pnuShowAllEntries
  4- "Panel linked to Tags"      TNEntriesPanelUse = pnuShowTagLinkedEntries

  5-
  If no one selected, and the entry is included in Main Panel  -> use Main panel
  If Main panel is in Multi-Entry mode and it is filtered and displaying only fragments of that entry
  ('Show Excerpts') or displaying that entry with folded blocks removed or expanded, then the "Selected entry" panel (^)
  will be used instead (or the same panel, toggled to Single-Entry)
  If the entry is not visible in the main panel, it will be shown temporarily
  (it can be hidden again via the context menu: "Hide revealed").


    (^) By default, the "selected entry" panel, the place where we are most likely to be making edits,
        will not be the one we choose; the only exception is when the entry being accessed is displayed with some of
        its content omitted.
 }


   Location:= TLocation(LocationObj);
   NEntry:= Location.NEntry;


   if FNNodeUIConfig.MaximizedPanel <> pnNone then begin
      MaximizedEntriesUI:= GetNEntriesUI(FNNodeUIConfig.MaximizedPanel);

      if MaximizedEntriesUI.IsDisplayingEntry(NEntry, Content) and
         ((MaximizedEntriesUI.PanelConfig.CurrentMode = meMultiEntry) or (MaximizedEntriesUI.NEntry = NEntry)) then begin

         Result:= MaximizedEntriesUI;                                                                         // 1
         exit;
      end;
   end;


   if (Location.NEntriesUIObj <> nil) and TKntNoteEntriesUI(Location.NEntriesUIObj).EntryWithNoAlteredContent(NEntry, True) then
      Result:= TKntNoteEntriesUI(Location.NEntriesUIObj)                                                      // 2

   else begin
      MainEntriesUI:= GetNEntriesUI(FNNodeUIConfig.GetMainPanel);
      if MainEntriesUI.EntryWithNoAlteredContent(NEntry, True) then
         Result:= MainEntriesUI                                                                               // 3

      else begin
         Result:= FindNEntriesUI(fTagLinkedPanel);                                                            // 4

         if Result = nil then begin
            if MainEntriesUI.EntryWithNoAlteredContent(NEntry, False) then                                    // 5
               Result:= MainEntriesUI
            else
               Result:= FindNEntriesUI(fSelectedEntryPanel);

            if Result = nil then
               Result:= MainEntriesUI
         end;

      end;
   end;

   if (Result <> nil) and (FNNodeUIConfig.MaximizedPanel <> pnNone) then
      ToggleMaximizeSelectedPanel;
end;


function TKntNoteUI.GetPanelConfigForFindSelection(NNodeUIConfig: TNNodeUIConfiguration; NEntry: TNoteEntry; TagsIncl: TNoteTagArray = nil): TPanelConfiguration;

  function FindPanelConfigVinculatedToTags: TPanelConfiguration;
  var
    i: integer;
    PanelConfig: TPanelConfiguration;
  begin
      Result:= nil;

      for i := 0 to High(NNodeUIConfig.PanelsConfig) do begin
          PanelConfig:= NNodeUIConfig.PanelsConfig[i];
          if PanelConfig.Hidden then continue;
          if TNoteTagArrayUtils.HasTags(PanelConfig.LinkedTags, TagsIncl) then
             exit (PanelConfig);
      end;
  end;

begin

   if (FSelectedNEntriesUI.NEntry = NEntry) and (FSelectedNEntriesUI.PanelConfig.CurrentMode = meSingleEntry) then
      Result:= FSelectedNEntriesUI.PanelConfig

   else
   if TagsIncl <> nil then
      Result:= FindPanelConfigVinculatedToTags

   else
      Result:= NNodeUIConfig.PanelConfig(NNodeUIConfig.GetMainPanel);
end;


function TKntNoteUI.GetNEntriesUITargetForFindSelection(NEntry: TNoteEntry; TagsIncl: TNoteTagArray = nil): TObject;
begin
   Result:= GetNEntriesUI(GetPanelConfigForFindSelection(FNNodeUIConfig, NEntry, TagsIncl).Panel);
end;


procedure TKntNoteUI.GetPanelConfigOrderForFindSearch(NNode: TNoteNode; NEntry: TNoteEntry; TagsIncl: TNoteTagArray; var DescendingOrder: boolean);
var
   QueryLayout: boolean;
   NNodeUIConfig: TNNodeUIConfiguration;
   PanelConfig: TPanelConfiguration;
begin
   if NNode = nil then exit;

   QueryLayout:= not ActiveFile.GetNoteIsOnEditingLayout(NNode.Note);

   NNodeUIConfig:= Folder.GetNNodeUIConfig(NNode, QueryLayout);     // Get current layout
   if NNodeUIConfig <> nil then begin
      PanelConfig:= GetPanelConfigForFindSelection(NNodeUIConfig, NEntry, TagsIncl);
      DescendingOrder:= PanelConfig.MECustomiz.DescendingOrder;
   end
   else
      TNNodeUIConfiguration.GetDefaultPanelOrder(NNode, Folder, DescendingOrder);
end;


function TKntNoteUI.MultipleVisibleEditors: boolean;
begin
   Result:= FMultipleVisibleEditors;
end;


function TKntNoteUI.NumberOfVisibleEntries(Panel: TNEntriesPanel): integer;
var
  pnl: TPanel;
begin
   pnl:= GetPanel(panel);
   Result:= 0;
   if (FNEntriesUI[Panel] =  nil) or (not FNEntriesUI[Panel].OnUse) or (FNEntriesUI[Panel].PanelConfig = nil) then exit;

   Result:= FNEntriesUI[Panel].NumberOfIncludedEntries(True);
end;


procedure TKntNoteUI.UpdateFMultipleVisibleEditors;
var
  p: TNEntriesPanel;
  i: integer;
begin
   FMultipleVisibleEditors:= false;
   i:= 0;
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and FNEntriesUI[p].OnUse and not FNEntriesUI[p].PanelHidden then begin
         inc(i);
         if i > 1 then begin
            FMultipleVisibleEditors:= True;
            exit;
         end;
      end;
end;


function TKntNoteUI.NavigatePanels(NavDirection: TNavDirection): boolean;
var
  pnl, nextPnl: TNEntriesMainPanel;
  panelConfig: TPanelConfiguration;

begin
  Result:= false;
  if not FMultipleVisibleEditors or (FNNodeUIConfig.MaximizedPanel <> pnNone) then exit;
  if (FSelectedNEntriesUI = nil) or not FSelectedNEntriesUI.Editor.NavigatePanelsEnabled then exit;

  pnl:= FSelectedNEntriesUI.PanelConfig.Panel;

  case NavDirection of
     navUp  :  if not FNNodeUIConfig.GetUpperVisiblePanel(pnl, nextPnl) then
                  exit;

     navDown:  if not FNNodeUIConfig.GetBelowVisiblePanel(pnl, nextPnl) then
                  exit;

     navLeft:  begin
                 if pnl = pnTR then
                    nextPnl:= pnTL
                 else
                 if pnl = pnBR then
                    nextPnl:= pnBL
                 else
                    exit;
               end;

     navRight: begin
                 if pnl = pnTL then
                    nextPnl:= pnTR
                 else
                 if pnl = pnBL then
                    nextPnl:= pnBR
                 else
                    exit;
               end;
  end;


  panelConfig:= FNNodeUIConfig.GetCreatedPanelConfig(nextPnl);
  if (panelConfig <> nil) and not panelConfig.Hidden then begin
     FNEntriesUI[nextPnl].SetFocusOnEditor;
     Result:= True;
  end;
end;


procedure TKntNoteUI.ToggleMaximizeSelectedPanel;
begin
   ToggleMaximizeMainPanel(FSelectedNEntriesUI.PanelConfig.Panel);
end;


procedure TKntNoteUI.SetBGColorInEditors(Color: TColor);
var
  p: TNEntriesPanel;
begin
   LockControl(pnlAuxC, True);
   try
      for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
         if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then begin
            FNEntriesUI[p].Editor.Color:= Color;
            FNEntriesUI[p].RefreshHeaderOfEntries;
         end;

   finally
      LockControl(pnlAuxC, False);
   end;
end;

procedure TKntNoteUI.SetEditorZoom( ZoomValue : integer; const ZoomString : string; Increment: integer= 0);
var
  p: TNEntriesPanel;
begin
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].Editor.SetZoom(ZoomValue, ZoomString, Increment);
end;


procedure TKntNoteUI.RestoreZoomGoal;
var
  p: TNEntriesPanel;
begin
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].Editor.RestoreZoomGoal;
end;


procedure TKntNoteUI.RefreshHeaderOfEntries(OnlyNEntry: TNoteEntry = nil);
var
  p: TNEntriesPanel;
begin
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].RefreshHeaderOfEntries(OnlyNEntry);
end;


procedure TKntNoteUI.ApplyChangeInPanelCustomiz(MECustomiz: TMEPanelCustomization; ForceApplyFilter: boolean; IgnorePanel: TNEntriesPanel);
var
  p: TNEntriesPanel;
begin
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (p <> IgnorePanel) and (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].ApplyChangeInPanelCustomiz(MECustomiz, ForceApplyFilter);
end;


procedure TKntNoteUI.ReconsiderVisibilityOfEntries;
var
  p: TNEntriesPanel;
begin
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].ReloadFromDataModel(false, nil, aChangedVisibility);
end;

procedure TKntNoteUI.ReconsiderVisibilityOfHiddenPanels;
var
  pnl: TNEntriesMainPanel;
begin
   if not FChangingLayout and FQueryLayout then begin
      for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
          if (FNEntriesUI[Pnl] <> nil) and FNEntriesUI[Pnl].OnUse and FNEntriesUI[Pnl].PanelHidden then
              FNEntriesUI[Pnl].ReloadFromDataModel(false);
   end;
end;


procedure TKntNoteUI.ReconsiderFilteredStatusOnEncryptedEntries;
var
  p: TNEntriesPanel;
begin
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].ReconsiderFilteredStatusOnEncryptedEntries;
end;


procedure TKntNoteUI.ShowHiddenEntries;
var
  p: TNEntriesPanel;
begin
  // (Ctrl: Show and undo hidden)
  // Shift: Only not hidden (Alt+DblClick)
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].ShowHiddenEntries;

  ReconsiderVisibilityOfHiddenPanels;
end;

procedure TKntNoteUI.HideHiddenRevealed;
var
  p: TNEntriesPanel;
begin
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].HideHiddenRevealed;
end;


procedure TKntNoteUI.ModifiedMetadataOfEntry(NEntry: TNoteEntry);
var
  p: TNEntriesPanel;
  NoteEntriesUI: TKntNoteEntriesUI;
  N: integer;
begin
  N:= 0;

  LockControl(pnlAuxC, True);
  try
     for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
        if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then begin
           FNEntriesUI[p].ModifiedMetadataOfEntry(NEntry);
           if FQueryLayout then begin
              FNEntriesUI[p].PanelConfig.ShowEditorInfoPanel:= false;
              FNEntriesUI[p].ReconsiderEditorInfoBarVisibility;
           end;
           inc(N);
        end;

     if N = 0 then exit;

     if FQueryLayout then begin
        p:= FNNodeUIConfig.GetWhereToShowEditorInfoBar;
        FNNodeUIConfig.PanelConfig(p).ShowEditorInfoPanel:= True;
        NoteEntriesUI:= GetNEntriesUI(p);
        if NoteEntriesUI.PanelConfig = nil then exit;
        NoteEntriesUI.ReconsiderEditorInfoBarVisibility;
     end;

  finally
     LockControl(pnlAuxC, false);
  end;
end;


procedure TKntNoteUI.ClearFilterInfoInAllEntries;
var
  p: TNEntriesPanel;
begin
  for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
     if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
        FNEntriesUI[p].ClearFilterInfoInAllEntries;
end;



{$IF Defined(DEBUG) AND Defined(KNT_DEBUG)}
function TKntNoteUI.GetDBG_NEntriesUI(): TKntNoteEntriesUIArray;
var
  p: TNEntriesPanel;
  i: integer;
begin
   SetLength(FDBGEntriesUI, TNEntriesPanel_Count);
   i:= 0;
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then begin
          FDBGEntriesUI[i]:= FNEntriesUI[p];
          inc(i);
      end;
   SetLength(FDBGEntriesUI, i);
   Result:= FDBGEntriesUI;
end;

{$ENDIF}



procedure TKntNoteUI.Refresh;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].RefreshEntry;
end;

procedure TKntNoteUI.SetMargins;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].Editor.SetMargins;
end;



// Only Ctrl+INTRO are intercepted
// or, also, INTRO in editors where Editor.MultiEntry = True (=> NEntriesUI.CurrentMode = meMultiEntry)

{
Ctrl+Enter:  Switch to the other layout (No matter if the editor is in single or multi-entry mode)

-- Discarded ---------------- It is more easy to use Shift+Enter to toggle between Single ad Multi-Entry
Behavior of Ctrl+Enter
Ctrl+Enter: Outside of its objective mode (MainMode)?
     Yes: Return to that mode, keeping the layout -> ToggleMulti
     No: Switch to the other layout.
Examples:
- In QL: in "All entries" panel (MainMode=MultiEntry), multi-entry mode => switch to EditingLayout (EL)
- In QL: in "All entries" panel, single-entry mode => stay in QueryLayout (QL) and return to multi-entry mode
- In QL: in "Linked to tags" panel (MainMode=MultiEntry), multi-entry mode => switch to EL
- In QL: in "Selected entry" panel (MainMode=SingleEntry), single-entry mode => switch to EL
- In QL: in "Selected entry" panel, multi-entry mode  => stay in QL and return to single-entry mode
- Idem with EL


(*1) Exception to that rule:
   If in EL there is no "Selected entry" panel and we are in the "All Entries" panel (MainMode=MultiEntry and not vinculated to tags)
   displaying a single entry, as a consequence of a switch from QL => Ctrl+Enter will switch back to QL.
   If in that situation (no "Selected entry" panel), in EL, while we are in the "All Entries" panel we return to multi-entry mode
   using the button in info panel (button with the number of the current entry) and then edit any entry using ENTER, when we then
   press Ctrl+Enter with "All Entries" panel displaying a single entry, the behaviour will reset to default: the panel will return
   to multi-entry mode.

   This behavior aims to make it more intuitive the inmediate return to QL from EL: select an entry from QL, press Ctrl+Enter ->
   switch to EL and edit that entry in that layout, on its "All entries" panel in single-entry mode; Ctrl+Enter -> switch back to QL
   (the same observed behaviour, with that sequence, if in EL there was a "Selected entry" panel)
   However, if once we switched to EL from QL we have moved the "All Entries" panel to multi-entry mode (using the button),
   it seems more intuitive to prioritize the default behavior, that is, returning to what it is more recent: the panel in
   multi-entry mode, which is the target mode, MainMode.
-- Discarded ----------------

Switching from EL to QL or vice versa
- If an entry is selected in EL from an "All entries" panel or from the "Selected entry" panel, upon returning to QL,
  that same entry will be selected. If there is a "Selected entry" panel in QL, it will be selected there; otherwise,
  it will be selected in the "All entries" panel.
  Regardless of this possible change in the selected entry, upon returning, the focus will remain on the panel where it
  was previously selected.

- When switching to EL from QL, the focus is always placed on the "Selected entry" panel, if present, and otherwise on
  the "All entries" panel. In both cases: the panel that allows viewing/editing the entry.
}

procedure TKntNoteUI.IntroInEditorOfEntriesUI(RequestedFromEditor: TKntRichEdit; CtrlDown: boolean);
var
   NEntriesUI: TKntNoteEntriesUI;
   NEntry: TNoteEntry;
   ToQueryLayout, ToEditingLayout: boolean;
   PnlEdit: TNEntriesMainPanel;
begin
  if ActiveFile.EncryptedContentMustBeHidden and FNote.IsEncrypted then exit;

  ToQueryLayout:= False;
  ToEditingLayout:= False;

  NEntriesUI:= GetNEntriesUI(RequestedFromEditor);
  NEntry:= NEntriesUI.NEntry;
  FHideFocusFlag:= false;

  if CtrlDown then begin
    { -- Discarded ----------------
     if (FQueryLayout and (NEntry = nil) and (NEntriesUI.PanelConfig.CurrentMode <> meMultiEntry)) or
        ((FNote.NumEntries > 1) and FNNodeUIConfig.AnyPanelInQL_ets) then begin

        LoadFromNNode(FNNode, True, neQueryLayout);
        if (NEntriesUI.PanelConfig.EntryModeForUse <> NEntriesUI.PanelConfig.CurrentMode) then
           NEntriesUI.btnToggleMultiClick(nil);
        exit;
     end
     else
     if (not NEntriesUI.PanelConfig.UseIsMultiEntry) and (NEntriesUI.PanelConfig.CurrentMode = meMultiEntry) then begin
        NEntriesUI.btnToggleMultiClick(nil);
        exit;
     end
     else
     if (NEntriesUI.PanelConfig.CurrentMode = meSingleEntry) then begin
        if not FQueryLayout and FReturnToQLFromAllEntriesInSingleMode and (NEntriesUI.PanelConfig.Panel= FNNodeUIConfig.GetMainPanel) and not FNNodeUIConfig.GetSingleEntryPanelForEditing(PnlEdit) then
           // -> ToQueryLayout:= True    (*1)

        else begin
           if (NEntriesUI.PanelConfig.UseIsMultiEntry) and (FNote.NumEntries > 1) then begin   // -> Single <> Multi
              NEntriesUI.btnToggleMultiClick(nil);
              exit;
           end
           else
           if FQueryLayout and (NEntry = nil) then begin
              NEntriesUI.ReloadFromDataModel(false, nil);
              exit;
           end;
        end;

     end;
    }

     if FQueryLayout then
        ToEditingLayout:= True
     else
        ToQueryLayout:= True;
  end
  else begin                                        // Not CtrlDown => CurrentMode= meMultiEntries
     // Edit in single panel (pnuShowSelectedEntry), if found; otherwise -> btnToggleMultiClick
     EditInInMultiEntries(NEntriesUI, NEntry, false);
     exit;
  end;


  // (ToQueryLayout or ToEditingLayout) = True

  SwitchToLayout(ToEditingLayout, NEntriesUI);
end;


procedure TKntNoteUI.SwitchToLayout(ToEditingLayout: boolean; NEntriesUI: TKntNoteEntriesUI);
var
  Pnl: TNEntriesPanel;
  NEntry: TNoteEntry;
  SS, SL: integer;
  PanelConfig: TPanelConfiguration;
begin
  NEntry:= NEntriesUI.NEntry;

  if (FNNodeUIConfig.MaximizedPanel <> pnNone) then
      ToggleMaximizeSelectedPanel;

  if ToEditingLayout then begin
     splB.MinSize:= FsplBMinSize_EL;
     Pnl:= NEntriesUI.PanelConfig.Panel;
     LoadFromNNode(FNNode, True, neEditingLayout);
     SS:= 0;
     SL:= 0;
     if FNNodeUIConfig_QL <> nil then begin
         PanelConfig:= FNNodeUIConfig_QL.GetCreatedPanelConfig(Pnl);
         if PanelConfig <> nil then begin
            SS:= PanelConfig.SSImLink;
            SL:= PanelConfig.SelLength;
         end;
     end;
     EditInInMultiEntries(nil, NEntry, false, nil, SS, SL);       // ReqFromNEntriesUI=Nil: We don't know if the same panel is configured in EL
  end
  else begin
     splB.MinSize:= FsplBMinSize_QL;
     ActiveFile.SetNoteIsOnEditingLayout(FNote, false);
     LoadFromNNode(FNNode, True, neQueryLayout);
  end;

  SetInfoPanelHidden(Folder.EditorInfoPanelHidden);       // Reconsider..
end;

procedure TKntNoteUI.SwitchLayout(RequestedFromEditor: TKntRichEdit);
var
  NEntriesUI: TKntNoteEntriesUI;
begin
   NEntriesUI:= GetNEntriesUI(RequestedFromEditor);
   if NEntriesUI <> nil then
      SwitchToLayout(FQueryLayout, NEntriesUI);
end;

procedure TKntNoteUI.EditEntry(RequestedFromEditor: TKntRichEdit);
begin
   if RequestedFromEditor.MultiEntry then
      IntroInEditorOfEntriesUI(RequestedFromEditor, false);
end;


function TKntNoteUI.IsQueryLayout: boolean;
begin
  Result:= FQueryLayout;
end;

procedure TKntNoteUI.EditorChangedInEmptyPanel(Editor: TKntRichEdit);
var
  p: TNEntriesPanel;
  NEntriesUI: TKntNoteEntriesUI;

begin
   if DisableChangedInEmptyPanelAt <> 0 then exit;

   Editor.OnEditorChanged:= nil;

   NEntriesUI:= GetNEntriesUI(Editor);
   if (NEntriesUI = nil) or (NEntriesUI.NEntry <> nil) then exit;       // For safety...


   // This handler is configured only to 'listen' for editor changes in 'empty' panels, without any entry set yet.
   CreateNewEntry(NEntriesUI);
   NEntriesUI.TagsToUseOnNewEntry:= nil;
end;


procedure TKntNoteUI.NewEntryRequested(ReqFromEditor: TKntRichEdit);
var
  ReqFromNEntriesUI: TKntNoteEntriesUI;
  TagsToAddToNewEntry: TNoteTagArray;
  PnlEdit: TNEntriesMainPanel;
begin
   if ActiveFile.EncryptedContentMustBeHidden and FNote.IsEncrypted then exit;
   if ActiveFolder.ReadOnly then begin
      App.WarnFolderIsReadOnly(Folder);
      exit;
   end;

   ReqFromNEntriesUI:= GetNEntriesUI(ReqFromEditor);
   { LoadFromNNode(.., True, neEditingLayout) if FQueryLayout:
     The Query mode does allow modifications from the visible panels, but only while mode = meSingleEntry.
     It's simply a different configuration/layout, designed for viewing notes as we navigate through the tree.
     This mode is typically configured to offer fewer panels, or only when there is data to display.
     For example, if the note has only one entry, normally only one panel will be shown. }

   TagsToAddToNewEntry:= ReqFromNEntriesUI.PanelConfig.LinkedTags;


   DisableChangedInEmptyPanelAt:= Now;              // Will be enabled in TForm_Main.ApplicationEventsIdle

   if FQueryLayout and (FNote.NumEntries = 1) then begin
      if FNNodeUIConfig.GetSingleEntryPanelForEditing(PnlEdit) and (PnlEdit <> FNNodeUIConfig.GetMainPanel) then begin
         if ReqFromNEntriesUI.PanelConfig.UseIsMultiEntry then begin
            ReqFromNEntriesUI.SaveToDataModel;
            ReqFromNEntriesUI.PanelConfig.CurrentMode:= meMultiEntry;
         end;
         LoadFromNNode(FNNode, True, neQueryLayout, true);
         exit;
      end;
   end;

   if FQueryLayout and Folder.NoteAdvOptions.NewEntriesAlwaysOnEdLayout then begin
      if (FNNodeUIConfig.MaximizedPanel <> pnNone) then
          ToggleMaximizeSelectedPanel;
      LoadFromNNode(FNNode, True, neEditingLayout, true, TagsToAddToNewEntry)
   end
   else begin
      EditInInMultiEntries(ReqFromNEntriesUI, nil, true, TagsToAddToNewEntry);
   end;

   FSelectedNEntriesUI.Editor.OnEditorChanged := EditorChangedInEmptyPanel;
   DisableChangedInEmptyPanelAt:= now;
   sleep(50);
end;


procedure TKntNoteUI.SelectNextEntry;
begin
   FSelectedNEntriesUI.btnNextEntryClick(nil);
end;


procedure TKntNoteUI.SelectPreviousEntry;
begin
   FSelectedNEntriesUI.btnPrevEntryClick(nil);
end;


procedure TKntNoteUI.CreateNewEntry(ReqFromNEntriesUI: TKntNoteEntriesUI);
var
  NewNEntry: TNoteEntry;
  p: TNEntriesPanel;
begin
   if (ReqFromNEntriesUI = nil) or (Note = nil) then exit;

   if (ReqFromNEntriesUI.Editor.TextLength=0) then exit;  // Do not create a new entry by mistake if the current entry is empty

   CreatingNewEntry:= True;
   try
     NewNEntry:= Note.AddNewEntry;
     Folder.Modified:= True;

     if ReqFromNEntriesUI.TagsToUseOnNewEntry <> nil then
        NewNEntry.Tags:= ReqFromNEntriesUI.TagsToUseOnNewEntry
     else
     if ReqFromNEntriesUI.PanelConfig.LinkedTags <> nil then
        NewNEntry.Tags:= ReqFromNEntriesUI.PanelConfig.LinkedTags;

     if ReqFromNEntriesUI.NEntry = nil then begin
        // Add new entry in panel (the user has just started making changes in the empty editor of the associated panel)
        ReqFromNEntriesUI.PanelConfig.SelNEntry:= NewNEntry;
        ReqFromNEntriesUI.NEntry:= NewNEntry;
        ReqFromNEntriesUI.ReloadMetadataFromDataModel;
        ReqFromNEntriesUI.ConfigureEditor;
     end;

     // Inform the panels that a new entry has been added. Those panels where it fits will include it, initially only showing the header
     for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do begin
        if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
           FNEntriesUI[p].ReloadFromDataModel(false, NewNEntry, aCreated);
     end;

   finally
     CreatingNewEntry:= false;
   end;
end;


procedure TKntNoteUI.EditInInMultiEntries(ReqFromNEntriesUI: TKntNoteEntriesUI; NEntry: TNoteEntry; NewEntry: boolean;
                                          TagsToAddToNewEntry: TNoteTagArray = nil;
                                          SS: integer=-1; SL: integer=-1);
var
  NEntriesUI: TKntNoteEntriesUI;
  PanelConfig: TPanelConfiguration;
  PnlReq, PnlEdit: TNEntriesMainPanel;
  Action: TActionOnEntry;
  DefinedSingleEntryPanelForEditing: boolean;
  InitialReqWasNil: boolean;

begin
   if (Note = nil) then exit;

   DefinedSingleEntryPanelForEditing:= FNNodeUIConfig.GetSingleEntryPanelForEditing(PnlEdit);
   InitialReqWasNil:= (ReqFromNEntriesUI = nil);

   if not InitialReqWasNil then
      PnlReq:= ReqFromNEntriesUI.PanelConfig.Panel
   else begin
      PnlReq:= FNNodeUIConfig.GetMainPanel;               // "Main" panel:  "All entries" panel
      ReqFromNEntriesUI:= GetNEntriesUI(PnlReq);
   end;


   if FNNodeUIConfig.MaximizedPanel = PnlReq then
      PnlEdit:= PnlReq
   else
   if not DefinedSingleEntryPanelForEditing or (not Folder.NoteAdvOptions.EditEntryInSelectedEntryPanel) then begin
      PnlEdit:= PnlReq;
      if not NewEntry and not InitialReqWasNil then begin
         ReqFromNEntriesUI.btnToggleMultiClick(nil);       // Use requested NEntriesUI for editing (from that method, SavePositionInPanel is called)
         exit;
      end;
   end;
   NEntriesUI:= GetNEntriesUI(PnlEdit);

   NEntriesUI.SaveToDataModel();

   PanelConfig:= NEntriesUI.PanelConfig;

   if NEntriesUI <> ReqFromNEntriesUI then begin
      if not InitialReqWasNil then
         ReqFromNEntriesUI.SavePositionInPanel;     // Can modify PanelConfig.SelNEntry
      PanelConfig.SSImLink:= ReqFromNEntriesUI.PanelConfig.SSImLink;
      PanelConfig.SelLength:= ReqFromNEntriesUI.PanelConfig.SelLength;
      if NEntriesUI.PanelHidden and not FMultipleVisibleEditors and (ReqFromNEntriesUI.PanelConfig.CurrentMode = meSingleEntry) then
         ReqFromNEntriesUI.btnToggleMultiClick(nil);
   end;

   PanelConfig.SelNEntry:= NEntry;

   if SS >= 0 then begin
      PanelConfig.SSImLink:= SS;
      PanelConfig.SelLength:= SL;
   end;

   Action:= aNull;
   if NewEntry then begin
      Action:= aCreating;
      NEntriesUI.TagsToUseOnNewEntry:= TagsToAddToNewEntry;
   end;

   NEntriesUI.Editor.HideNestedFloatingEditor;

   if (NEntry <> nil) and (NEntriesUI <> ReqFromNEntriesUI) and (NEntriesUI.NEntry = NEntry) and (NEntriesUI.PanelConfig.CurrentMode = meSingleEntry) then begin
      SS:= PanelConfig.SSImLink - GetPositionOffset(NEntriesUI.Editor, NEntry, PanelConfig.SSImLink, -1, False, 0, -1);
      SL:= PanelConfig.SelLength;

      if NEntry.IsRTF then
         CheckSelectionHiddenInFoldedBlock(NEntriesUI.Editor, SS, SL);

      NEntriesUI.Editor.SelStart:= SS;
      NEntriesUI.Editor.SelLength:= SL;
   end
   else begin
      NEntriesUI.PanelConfig.CurrentMode:= meSingleEntry;
      NEntriesUI.ReloadFromDataModel(True, nil, Action, true);
   end;

   FNNodeDeleted:= false;
   NEntriesUI.SetFocusOnEditor;
   NEntriesUI.ReconsiderEditorInfoBarVisibility;
end;


procedure TKntNoteUI.NEntriesUIEditorEnter(Sender: TObject);
var
  p, FocPanel: TNEntriesPanel;
begin
   FHideFocusFlag:= false;

   if FSelectedNEntriesUI <> nil then
     FSelectedNEntriesUI.cFocusedFlag.Color:= clBtnFace;

   if not FloatingEditorCannotBeSaved then
      for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
        if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then begin
           FNEntriesUI[p].Editor.NavigatePanelsEnabled:= True;
           if not FNEntriesUI[p].HideNestedFloatingEditor then
              exit;
        end;

  FSelectedNEntriesUI:= TKntNoteEntriesUI(Sender);
  FSelectedNEntriesUI.cFocusedFlag.Color:= clSkyBlue;
  if FSelectedNEntriesUI.PanelConfig <> nil then begin
     FocPanel:= FSelectedNEntriesUI.PanelConfig.Panel;
     FNNodeUIConfig.FocusedPanel:= FocPanel;
  end;

  if (Folder.NoteAdvOptions.AutoExpandInPanels) or
     ((FocPanel in [pnCenter, pnTL,pnTR]) and
         ( ((FNNodeUIConfig.PanelReducedToHidden(pnTL)) and (PnlTL.Visible or PnlTR.Visible)) or
           ((PnlTL.Visible and (NumberOfVisibleEntries(pnTL) = 0)) or ((PnlTR.Visible and (NumberOfVisibleEntries(pnTR)=0)))) ) ) or
     ((FocPanel in [pnCenter, pnBL,pnBR]) and
         ( ((FNNodeUIConfig.PanelReducedToHidden(pnBL)) and (PnlBL.Visible or PnlBR.Visible)) or
           ((PnlBL.Visible and (NumberOfVisibleEntries(pnBL) = 0)) or ((PnlBR.Visible and (NumberOfVisibleEntries(pnBR)=0)))) ) )  then
     FrameResizePendingInNoteUI:= Self;

  TimerInfoPanel.Enabled:= False;
  TimerInfoPanel.Enabled:= True;
end;

function TKntNoteUI.GetHideFocusFlag: boolean;
begin
   Result:= FHideFocusFlag;
end;

procedure TKntNoteUI.SetHideFocusFlag(value: boolean);
begin
   FHideFocusFlag:= value;
   KeepInfoPanelTemporarilyVisible;
end;


procedure TKntNoteUI.TimerInfoTimer(Sender: TObject);
var
  p: TNEntriesPanel;
  KeepEnabled: boolean;
begin
   KeepEnabled:= False;

   if Sender <> nil then
      FHideFocusFlag:= true;

   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do begin
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) and (FNEntriesUI[p].PanelConfig <> nil) then begin
         FNEntriesUI[p].cFocusedFlag.Refresh;
         if (Folder.EditorInfoPanelHidden or not FNEntriesUI[p].PanelConfig.ShowEditorInfoPanel) and not FNEntriesUI[p].HideTemporarilyEditorInfoBar then
            KeepEnabled:= True;
      end;
   end;

   if not KeepEnabled and (Sender <> nil) then
      TimerInfoPanel.Enabled:= False;
end;


procedure TKntNoteUI.KeepInfoPanelTemporarilyVisible;
begin
  TimerInfoPanel.Enabled:= False;
  TimerInfoPanel.Enabled:= True;
end;


{$ENDREGION}

// Tags =========================================

{$REGION Tags }

procedure TKntNoteUI.RefreshTags;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].RefreshTags;
end;

procedure TKntNoteUI.EditTags;
begin
   FSelectedNEntriesUI.EditTags;
end;



{$ENDREGION}


// Load and save Editor from Note node =========================================

{$REGION Load, save and configure Editor for a Note node }


function TKntNoteUI.GetNNode: TNoteNode;
begin
   Result:= FNNode;
end;

function TKntNoteUI.GetFolder: TObject;
begin
   Result:= FKntFolder;
end;

function TKntNoteUI.GetSelectedNEntry: TNoteEntry;
begin
   Result:= FSelectedNEntriesUI.NEntry;
end;

function TKntNoteUI.GetBasicNEntriesLayout: boolean;
begin
   Result:= FQueryLayout;
end;

procedure TKntNoteUI.LoadFromNNode(NNode: TNoteNode; SavePreviousContent: boolean;
                                   LayoutToUse: TBasicNEntriesLayout;
                                   OfferEditorForNewEntry: boolean = False;
                                   TagsToAddToNewEntry: TNoteTagArray = nil;
                                   PanelsToLoad: TPanelsToLoad = plAll);             // PanelsToLoad: See comment *2 in KntFileOpen (kn_NoteFileMng)
var
   ShowPanels: boolean;
   Pnl, PnlEdit, PnlToSetFocus, MainPanel, PnlWithEditorInfoPanel: TNEntriesMainPanel;
   i: integer;
   PanelConfig: TPanelConfiguration;
   ShowPanel: array[TNEntriesMainPanel] of boolean;
   NEntriesUI: TKntNoteEntriesUI;
   QueryLayout: boolean;
   DefinedSingleEntryPanelForEditing: boolean;
   SetNoteSelEntry: boolean;
   EnableNavigatePanels: boolean;
   Action: TActionOnEntry;
   CancelMaximizedPanelNeeded: boolean;
   PreviousNodeWithNewNNodeUIConfig: boolean;
   NewEditorCreated: boolean;
   ToBeLoaded: boolean;

   procedure AdjustScrollBars;
   var
     Pnl: TNEntriesMainPanel;
     Editor: TKntRichEdit;
   begin
       for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
          if (FNEntriesUI[Pnl] <> nil) and FNEntriesUI[Pnl].OnUse then begin
             Editor:= FNEntriesUI[Pnl].Editor;
             if (FNEntriesUI[Pnl].PanelConfig.ScrollPosInEditor.Y > 0) then
                Editor.SetScrollPosInEditor(FNEntriesUI[Pnl].PanelConfig.ScrollPosInEditor);
             Editor.Perform( EM_SCROLLCARET, 0, 0 );
          end;
   end;

begin
 EnableNavigatePanels:= (LayoutToUse <> neLastLayout);

 if SavePreviousContent and (FNNode <> nil) and not FNNodeDeleted then
    SaveToDataModel;

 PreviousNodeWithNewNNodeUIConfig:= false;
 if FNNode <> nil then
    PreviousNodeWithNewNNodeUIConfig:= FNewNNodeUIConfig;

 FHideFocusFlag:= false;
 if FloatingEditorCannotBeSaved then exit;

 LockControl(pnlAuxC, True);
 FChangingLayout:= True;
 //FReturnToQLFromAllEntriesInSingleMode:= True;

 NewEditorCreated:= False;

 try

   { It will be called with plOnlyWithFilterEnabled exclusively from KntFileOpen (kn_NoteFileMng), following the prior loading of
     the remaining panels using plOnlyWithoutFilterEnabled. It should be noted that this second, consecutive call will be executed with
     SavePreviousContent=False, and without the configuration for this note having been persisted to Folders.NNodesUIConfig.
     We must ensure that the existing FNewNNodeUIConfig (which contains the PanelConfig settings established within the NEntriesUI of
     this note) is not lost. }
   if PanelsToLoad <> plOnlyWithFilterEnabled then begin    // ----------------

       CancelMaximizedPanelNeeded:= (FNNodeUIConfig <> nil) and (FNNodeUIConfig.MaximizedPanel <> pnNone);


       { *1
         When switching from EditingLayout (EL) to QueryLayout (QL), set the entry selected in EL as the active entry (*)
         in the panel that held the focus in QL (e.g., the one from which Ctrl+Enter was pressed), subject to the following constraints:
         - If the panel that held the focus in QL is linked to tags, and the entry selected in EL lacks those tags, move the focus in QL
           to the main panel (AllEntries).
         - Set the entry selected in EL —along with the selection position within it— in the panel that held the focus in QL.
           For the other QL panels: update the selection position and length only if they currently have the same entry selected in EL active.

           (*) This will have been saved in FNote.SelEntry from TKntNoteUI.SaveToDataModel
       }
       SetNoteSelEntry:= (LayoutToUse = neQueryLayout) and not FQueryLayout;              // *1

       if (LayoutToUse = neLastLayout) then begin
          FNNodeUIConfig_QL:= nil;
          FNNodeUIConfig_EL:= nil;
       end;


       FNNode:= NNode;
       FNNodeUIConfig:= nil;
       QueryLayout:= True;

       if assigned(NNode) then begin
         FNote:= NNode.Note;
         if LayoutToUse = neLastLayout then
            QueryLayout:= not ActiveFile.GetNoteIsOnEditingLayout(FNote)
         else
            QueryLayout:= (LayoutToUse = neQueryLayout);

         FNNodeUIConfig:= Folder.GetNNodeUIConfig(NNode, QueryLayout);
         FNewNNodeUIConfig:= false;
         if FNNodeUIConfig = nil then begin
            FNNodeUIConfig:= TNNodeUIConfiguration.CreateDefault (NNode, Folder, QueryLayout);
            FNewNNodeUIConfig:= true;
         end;
         if (FNNodeUIConfig.MaximizedPanel <> pnNone) and (FNote.NumEntries = 1) then
            FNNodeUIConfig.MaximizedPanel:= pnNone;
       end
       else
          FNNodeUIConfig:= TNNodeUIConfiguration.CreateDefault (nil, Folder, QueryLayout);

       if QueryLayout then
          FNNodeUIConfig_QL:= FNNodeUIConfig
       else
          FNNodeUIConfig_EL:= FNNodeUIConfig;


       FQueryLayout:= QueryLayout;

       if CancelMaximizedPanelNeeded then
          CancelMaximizedPanel;


       for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do begin
          ShowPanel[Pnl]:= false;
          if (FNEntriesUI[Pnl] <> nil) and not FNEntriesUI[Pnl].HideNestedFloatingEditor then
             exit;
       end;

       for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do begin
          if (FNEntriesUI[Pnl] <> nil) then begin
             if PreviousNodeWithNewNNodeUIConfig then
                FreeAndNil(FNEntriesUI[Pnl].PanelConfig);
             FNEntriesUI[Pnl].SetAsUnused;
          end;
       end;

   end;   //------- PanelsToLoad <> plOnlyWithFilterEnabled


   if assigned(NNode) then begin
      MainPanel:= pnCenter;
      if not (FQueryLayout and not OfferEditorForNewEntry and (FNote.NumEntries = 1)) then
         MainPanel:= FNNodeUIConfig.GetMainPanel;

      PnlToSetFocus:= MainPanel;
      DefinedSingleEntryPanelForEditing:= FNNodeUIConfig.GetSingleEntryPanelForEditing(PnlEdit);

      if OfferEditorForNewEntry then begin
         if DefinedSingleEntryPanelForEditing then
            PnlToSetFocus:= PnlEdit;
      end
      else begin
         if FNNodeUIConfig.FocusedPanel <> pnNone then
            PnlToSetFocus:= FNNodeUIConfig.FocusedPanel;
         if FNNodeUIConfig.MaximizedPanel <> pnNone then
            PnlToSetFocus:= FNNodeUIConfig.MaximizedPanel;

      { See comment *1 in TKntNoteUI.TreeFocused
         if ((PnlToSetFocus in [pnTL, pnTR]) and FNNodeUIConfig.PanelReducedToHidden(pnTL)) or
            ((PnlToSetFocus in [pnBL, pnBR]) and FNNodeUIConfig.PanelReducedToHidden(pnBL))    then
            PnlToSetFocus:= pnCenter;
      }
         FNNodeUIConfig.FocusedPanel:= PnlToSetFocus;
      end;

      if SetNoteSelEntry then begin                                                            // *1
         PanelConfig:= FNNodeUIConfig.PanelConfig(PnlToSetFocus);
         if (PanelConfig.Use = pnuShowTagLinkedEntries) and not FNote.SelEntry.HasTags(PanelConfig.LinkedTags) then
             PnlToSetFocus:= MainPanel;
      end;


      for i := 0 to High(FNNodeUIConfig.PanelsConfig) do begin
          PanelConfig:= FNNodeUIConfig.PanelsConfig[i];
          Pnl:= PanelConfig.Panel;
          ToBeLoaded:=  (PanelsToLoad = plAll) or
                        ((PanelsToLoad = plOnlyWithFilterEnabled)    and PanelConfig.IsFiltered) or
                        ((PanelsToLoad = plOnlyWithoutFilterEnabled) and not PanelConfig.IsFiltered);

          if ToBeLoaded then begin
             ShowPanel[Pnl]:= True;
             PanelConfig.Hidden:= false;               // By now
             PanelConfig.ShowEditorInfoPanel:= False;  //  ,,
          end;

          NEntriesUI:= FNEntriesUI[Pnl];
          if NEntriesUI = nil then begin
             NEntriesUI:= GetNEntriesUI(Pnl);
             NewEditorCreated:= True;
          end;


          if SetNoteSelEntry then begin                                                         // *1
             if (Pnl = PnlToSetFocus) or (PanelConfig.SelNEntry = FNote.SelEntry) then begin
                if PanelConfig.SelNEntry <> FNote.SelEntry then
                   PanelConfig.ScrollPosInEditor.Y:= 0;
                PanelConfig.SelNEntry:= FNote.SelEntry;
                PanelConfig.SSImLink:= FNote.SSImLink;
                PanelConfig.SelLength:= FNote.SelLength;
             end;
          end;

          Action:= aNull;
          if OfferEditorForNewEntry then begin
             Action:= aCreatingFromOtherPanel;
             if (Pnl = PnlToSetFocus) then begin
                PanelConfig.SelNEntry:= nil;
                PanelConfig.CurrentMode:= meSingleEntry;
                Action:= aCreating;
                NEntriesUI.TagsToUseOnNewEntry:= TagsToAddToNewEntry;
             end;
          end;

          if (FNote.NumEntries = 1) and PanelConfig.Maximized then
             PanelConfig.Maximized:= False;

          if ToBeLoaded then begin
              NEntriesUI.LoadFromDataModel(PanelConfig, False, (Pnl = PnlToSetFocus), Action);
              if (NEntriesUI.NEntry = nil) then begin
                 NEntriesUI.Editor.OnEditorChanged := EditorChangedInEmptyPanel;
                 DisableChangedInEmptyPanelAt:= now;
              end
              else
                 NEntriesUI.Editor.OnEditorChanged := nil;
          end
          else
          if PanelsToLoad = plOnlyWithoutFilterEnabled then
             NEntriesUI.SetAsLoadPending(PanelConfig, (Pnl = PnlToSetFocus));

      end;
   end
   else
      GetNEntriesUI(pnCenter).LoadFromDataModel(nil, False);


   if PanelsToLoad <> plOnlyWithFilterEnabled then begin
      for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
          if (FNEntriesUI[Pnl] <> nil) and not ShowPanel[Pnl] then
              FNEntriesUI[Pnl].SetAsUnused;          // Clear unused editors

      UpdateFMultipleVisibleEditors;

      PnlWithEditorInfoPanel:= FNNodeUIConfig.GetWhereToShowEditorInfoBar;

      for Pnl := Low(TNEntriesMainPanel) to High(TNEntriesMainPanel) do
          if (FNEntriesUI[Pnl] <> nil) and FNEntriesUI[Pnl].OnUse then begin
             { We calculate ShowEditorInfoPanel now because, in QL, as a result of previous calls to NEntriesUI.LoadFromDataModel,
               the Hidden (PanelHidden) state of the panel may have changed, by having (or not having) some visible entry}

             if Pnl = PnlWithEditorInfoPanel then
                FNEntriesUI[Pnl].PanelConfig.ShowEditorInfoPanel:= True;

             if (Pnl <> pnCenter) and QueryLayout and not FNEntriesUI[Pnl].PanelConfig.MECustomiz.Filter.Enabled and
                                   not (OfferEditorForNewEntry and (Pnl = PnlToSetFocus)) and (FNEntriesUI[Pnl].NEntry = nil) then
                ShowPanel[Pnl]:= False        // OnUse but not visible for now

             else begin
                FNEntriesUI[Pnl].Editor.NavigatePanelsEnabled:= EnableNavigatePanels;
                if ((Pnl = PnlWithEditorInfoPanel) or EnableNavigatePanels) and not FNNodeUIConfig.PanelReducedToHidden(Pnl) then
                   FNEntriesUI[Pnl].ReconsiderEditorInfoBarVisibility
                else
                   FNEntriesUI[Pnl].HideTemporarilyEditorInfoBar;
             end;
          end;


      ShowLeftPanel(False);
      ShowPanelsTop(ShowPanel[pnTL], ShowPanel[pnTR]);
      ShowPanelsBottom(ShowPanel[pnBL], ShowPanel[pnBR]);

      if assigned(NNode) then begin
         FixPossibleProblemWith0HeigthPanels;

         FSelectedNEntriesUI:= GetNEntriesUI(PnlToSetFocus);
         if not ActiveTreeUI.Focused then
            FSelectedNEntriesUI.SetFocusOnEditor;
         FSelectedNEntriesUI.Editor.NavigatePanelsEnabled:= EnableNavigatePanels;

         KeepInfoPanelTemporarilyVisible;

         if not QueryLayout then
            ActiveFile.SetNoteIsOnEditingLayout(FNote, True);
      end;
   end;


{$IF Defined(DEBUG) AND Defined(KNT_DEBUG)}
   GetDBG_NEntriesUI;
{$ENDIF}

   FNNodeDeleted:= false;

 finally
    LockControl(pnlAuxC, False);
    if NewEditorCreated and KeyOptions.AltMargins then begin
       SetMargins;
       Refresh;
    end;

    if PanelsToLoad <> plOnlyWithFilterEnabled then
       FrameResize(nil);

    if PanelsToLoad = plOnlyWithoutFilterEnabled then
       SetInfoPanelHidden(Folder.EditorInfoPanelHidden);

    AdjustScrollBars;
    FChangingLayout:= False;
 end;
end;

procedure TKntNoteUI.ReloadMetadataFromDataModel(ReloadTags: boolean = true);
begin
   FNEntriesUI[pnCenter].ReloadMetadataFromDataModel(ReloadTags);        //***
end;


procedure TKntNoteUI.ReloadFromDataModel;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].ReloadFromDataModel(true,nil,aNull, (FNEntriesUI[p]=FSelectedNEntriesUI) );
end;

procedure TKntNoteUI.SaveToDataModel;
var
  p: TNEntriesPanel;
  iOnUse: integer;
  SelNEntriesUI: TKntNoteEntriesUI;
  DoSaveNNodeUIConfig, ChangesInCustomiz, ChangesInRatios: boolean;
  i: integer;

begin
   if FNNode = nil then exit;

   Log_StoreTick('TKntNoteUI.SaveToDataModel - BEGIN', 4, +1);


   { *1 
    This can trigger the updating of other panels via App.EditorSaved, potentially causing a recalculation of position or filtering information
    (including extract-related data, if applicable). If filtering-related recalculations occur, it is beneficial to store them in FNNodeUIConfig.PanelsConfig
     to avoid repeating them. Therefore, it is advisable to save all the  the data first (FNEntriesUI[p].SaveToDataModel), followed by
     any recalculations that may have taken place }

   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].SaveToDataModel;                           // *1

   SetLength(FNNodeUIConfig.PanelsConfig, TNEntriesPanel_Count);
   SelNEntriesUI:= nil;
   iOnUse:= 0;
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) then begin
         if FNEntriesUI[p].OnUse then begin
            FNEntriesUI[p].SavePositionInPanel;
            FNEntriesUI[p].SaveCustomizeInfo;
            FNNodeUIConfig.PanelsConfig[iOnUse]:= FNEntriesUI[p].PanelConfig;
            inc(iOnUse);
            if p in MainPanels then begin                              // Main panels: [pnTL..pnBR]
               if FNEntriesUI[p].PanelConfig.LinkedTags = nil then
                  SelNEntriesUI:= FNEntriesUI[p];
            end;
         end
         else
            FreeAndNil(FNEntriesUI[p].PanelConfig);
      end;

   if (FSelectedNEntriesUI <> nil) and FSelectedNEntriesUI.OnUse and (FSelectedNEntriesUI.PanelConfig.Panel in MainPanels) and (FSelectedNEntriesUI.PanelConfig.Use <> pnuShowTagLinkedEntries) then
      SelNEntriesUI:= FSelectedNEntriesUI;

   if SelNEntriesUI <> nil then
      with SelNEntriesUI do begin
         FNote.ScrollPosInEditor:= Editor.GetScrollPosInEditor;
         FNote.SelEntry  := NEntry;
         FNote.SSImLink  := PanelConfig.SSImLink;
         FNote.SelLength := PanelConfig.SelLength;
      end
   else
      FNote.SelEntry:= nil;

   SetLength(FNNodeUIConfig.PanelsConfig, iOnUse);



   if FNewNNodeUIConfig then begin
       DoSaveNNodeUIConfig:= (NNode.Note.NumEntries > 1) or (Editor.ZoomCurrent <> Editor.ZoomGoal);

       if not DoSaveNNodeUIConfig then
           for i:= 0 to iOnUse - 1 do begin
               if FNNodeUIConfig.DiffersFromFolderDef(FNNodeUIConfig.PanelsConfig[i].Panel, ChangesInCustomiz, ChangesInRatios) then begin
                  DoSaveNNodeUIConfig:= True;
                  break;
               end;
           end;

       if DoSaveNNodeUIConfig then begin
          Folder.AddNNodeUIConfig(FNNodeUIConfig);
          FNewNNodeUIConfig:= false;
       end;

   end;

   Log_StoreTick('TKntNoteUI.SaveToDataModel - END', 4, -1);
end;

procedure TKntNoteUI.ReloadNoteName;
begin
   FNEntriesUI[pnCenter].ReloadNoteName;
end;


procedure TKntNoteUI.NNodeDeleted;
begin
   FNNodeDeleted:= True;
end;

function TKntNoteUI.GetNNodeDeleted: boolean;
begin
  Result:= FNNodeDeleted;
end;

procedure TKntNoteUI.ConfigureEditor;
begin
  FNEntriesUI[pnCenter].ConfigureEditor;
end;


procedure TKntNoteUI.SetAsDefaultLayoutInFolder(var NoteAdvOptions: TNoteAdvancedOptions);
var
  i: integer;
  NNodeUIConfig: TNNodeUIConfiguration;
  PanelConfig: TPanelConfiguration;

  procedure SaveSizeRatio (PSR: PPanelSizeRatios; SR: TPanelSizeRatios);
  begin
     if SR.Top > 0 then
        PSR.Top:= SR.Top;
     if SR.Bottom > 0 then
        PSR.Bottom:= SR.Bottom;
     if SR.TLTR > 0 then
        PSR.TLTR:= SR.TLTR;
     if SR.BLBR > 0 then
        PSR.BLBR:= SR.BLBR;
  end;

begin
   // Use the layout configuration of this note (size ratios, headers and filters) as the default in this folder


   // Query Layout
   if FQueryLayout then
      NNodeUIConfig:= FNNodeUIConfig

   else begin
      SaveToDataModel;
      NNodeUIConfig:= Folder.GetNNodeUIConfig(NNode, true);
   end;


   for i := 0 to High(NNodeUIConfig.PanelsConfig) do begin
      PanelConfig:= NNodeUIConfig.PanelsConfig[i];
      NoteAdvOptions.DefaultMECustomizForQL[PanelConfig.Panel]:= PanelConfig.MECustomiz;
   end;
   SaveSizeRatio(@NoteAdvOptions.SizeRatiosQL, NNodeUIConfig.InternalSizeRatios);

   // Editing Layout
   NNodeUIConfig:= Folder.GetNNodeUIConfig(NNode, false);

   if NNodeUIConfig <> nil then begin
      for i := 0 to High(NNodeUIConfig.PanelsConfig) do begin
         PanelConfig:= NNodeUIConfig.PanelsConfig[i];
         NoteAdvOptions.DefaultMECustomizForEL[PanelConfig.Panel]:= PanelConfig.MECustomiz;
      end;

      SaveSizeRatio(@NoteAdvOptions.SizeRatiosEL, NNodeUIConfig.InternalSizeRatios);
   end;

end;


procedure TKntNoteUI.ResetPanelSizes(QL: boolean);
var
  NNodeUIConfig: TNNodeUIConfiguration;
begin
   if QL then begin
     // Query Layout
      if FQueryLayout then
         NNodeUIConfig:= FNNodeUIConfig
      else begin
         SaveToDataModel;
         NNodeUIConfig:= Folder.GetNNodeUIConfig(NNode, true);
      end;
      NNodeUIConfig.InternalSizeRatios:= Folder.NoteAdvOptions.SizeRatiosQL;

   end
   else begin
      // Editing Layout
      NNodeUIConfig:= Folder.GetNNodeUIConfig(NNode, false);
      if NNodeUIConfig <> nil then
         NNodeUIConfig.InternalSizeRatios:= Folder.NoteAdvOptions.SizeRatiosEL;
   end;

   FrameResizePendingInNoteUI:= Self;
end;


{$ENDREGION}


// Images  =========================================

{$REGION Images }

function TKntNoteUI.GetImagesInstances: TImageIDs;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         CombineImagesInstances(FNEntriesUI[p].ImagesInstances, Result);
end;


procedure TKntNoteUI.ResetImagesReferenceCount;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].ResetImagesReferenceCount;
end;


procedure TKntNoteUI.ReloadImagesOnEditor;
var
  p: TNEntriesPanel;
begin
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].ReloadImagesOnEditor;
end;

procedure TKntNoteUI.ReconsiderImageDimensionGoalsOnEditor(Selection: boolean; ImagesMode: TImagesMode);
begin
   FSelectedNEntriesUI.ReconsiderImageDimensionGoalsOnEditor(Selection, ImagesMode);
end;

procedure TKntNoteUI.SetImagesMode(ImagesMode: TImagesMode);
var
  p: TNEntriesPanel;
begin
   SaveToDataModel;
   for p := Low(TNEntriesPanel) to High(TNEntriesPanel) do
      if (FNEntriesUI[p] <> nil) and (FNEntriesUI[p].OnUse) then
         FNEntriesUI[p].SetImagesMode(ImagesMode);
end;


{$ENDREGION}


end.
