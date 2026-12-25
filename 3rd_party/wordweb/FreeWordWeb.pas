{*******************************************************}
{                                                       }
{    TFreeWordWeb Thesaurus/Dictionary component        }
{                                                       }
{    Uses the free WordWeb thesaurus/dictionary         }
{    available from http://wordweb.co.uk/free           }
{                                                       }
{    For even more flexibility see WordWeb Developer    }
{    at http://www.x-word.com/wwdev/                    }
{                                                       }
{    Copyright (c) 2000 Antony Lewis                    }
{    This component is freeware                         }
{                                                       }
{*******************************************************}
(* ------------------------------------------------------
  + Changes by Daniel Prado Velasco <dprado.keynote@gmail.com> (Spain) [dpv]

   >> Changes to original source code available in KeyNote NF project.
   >> Fore more information, please see 'README.md' and 'doc/README_SourceCode.txt'
      in https://github.com/dpradov/keynote-nf
--------------------- -----------------------------------*)


unit FreeWordWeb;

interface

uses
   Winapi.Windows,
   Winapi.Messages,
   System.SysUtils,
   System.Classes,
   Vcl.Graphics,
   Vcl.Controls,
   Vcl.Forms,
   Vcl.Dialogs;

//Type TShowModalWordWeb = function(InP,OutP:PChar;CloseOnCopy:WordBool;AParent:Integer):WordBool;stdcall;
Type TShowModalWordWeb = function(InP, OutP: PAnsiChar; CloseOnCopy: WordBool; AParent:Integer): WordBool; stdcall;     // [dpv]
Type TShowModalWordWebW = function(InP,OutP:PChar; CloseOnCopy:Boolean; AParent:Integer): Boolean; stdcall;             // [dpv] Unicode version, for WordWeb 6+


Type EFreeWordWebError=Class(Exception);

type
  TFreeWordWeb = class(TComponent)
  private
    { Private declarations }
    FLookupWord: String;
    FReturnWord: String;
    FCloseOnCopy:Boolean;
    LoadCount : Integer;
    HWordWeb:THandle;
    //ShowModal:TShowModalWordWeb;
    ShowModal:TShowModalWordWebW;          // [dpv]
    FReplyWnd: HWND;                       // [dpv]

  protected
    { Protected declarations }
  public
    { Public declarations }
     procedure LoadWordWeb;
      //Load the WordWeb DLL. If not found an EFreeWordWeb exception is raised
     procedure UnLoadWordWeb;
      //Unload the WordWeb DLL.
     function Execute:Boolean;
      //Show the WordWeb window (modally)

{$IFDEF WIN64}
     function ShowWordWebTray(const AWord: string; AReplyWnd: HWND): Boolean;        // [dpv]
{$ENDIF}

  published
    { Published declarations }
     property CloseOnCopy:Boolean read FCloseOnCopy write FCloseOnCopy;
       //Set to true if you want WordWeb to return when the user presses
       //the copy button. Use "Return Word" to find which word was copied
       //If false the word is copied to the clipboard
     property LookupWord:String read FLookupWord write FLookupWord;
       //The word to lookup when WordWeb starts
     property ReturnWord:String read FReturnWord write FReturnWord;
       //The word copied if CloseOnCopy is true

     property ReplyWnd: HWND read FReplyWnd write FReplyWnd;
  end;

procedure Register;

{$IFDEF WIN64}
var
  WM_WordWebShowAtom: UINT;
{$ENDIF}

implementation


{ TFreeWordWeb }



{$IFDEF WIN64}

function TFreeWordWeb.Execute:Boolean;
begin
   LoadWordWeb;

   if not ShowWordWebTray(LookupWord, FReplyWnd) then
      Raise EFreeWordWebError.Create('Could not load WordWeb (Must be version 2.2+ and show from the system tray');
end;

procedure TFreeWordWeb.LoadWordWeb;
begin
   if WM_WordWebShowAtom = 0 then
      WM_WordWebShowAtom := RegisterWindowMessage('WordWebShowAtom');
end;

procedure TFreeWordWeb.UnLoadWordWeb;
begin
end;


function TFreeWordWeb.ShowWordWebTray(const AWord: string; AReplyWnd: HWND): Boolean;
var
  H: HWND;
begin
  H := FindWindow('WordWeb Tray Icon', 'WordWeb Tray Icon');
  Result := H <> 0;
  if not Result then Exit;
  SetForegroundWindow(H);
  SendMessage(H, WM_WordWebShowAtom, GlobalAddAtom(PChar(AWord)), AReplyWnd);
end;


{$ELSE}


function TFreeWordWeb.Execute:Boolean;
var
   OutS:Array[0..255] of Char;
begin
   LoadWordWeb;
   try
     Result:= ShowModal(PChar(LookupWord),@OutS,CloseOnCopy,Application.Handle);
     if Result then
         ReturnWord:=OutS;
   finally
     UnLoadWordWeb;
   end;
end;


{
function TFreeWordWeb.Execute: Boolean;          // [dpv]  For use with ShowModalWordWeb in Delphi 2009+
var
  OutS: array[0..255] of AnsiChar;
begin
  LoadWordWeb;
  try
    OutS[0]:= #0;
    Result:= ShowModal(PAnsiChar(AnsiString(LookupWord)), @OutS[0], CloseOnCopy, Application.Handle);

    if Result then
      ReturnWord:= String(AnsiString(PAnsiChar(@OutS[0])));

  finally
    UnLoadWordWeb;
  end;
end;
}

procedure TFreeWordWeb.LoadWordWeb;
begin
if LoadCount>0 then
 begin
 inc(LoadCount);
 end
  else
   begin
    HWordWeb:=LoadLibrary('WWEB32.DLL');
    If HWordWeb>HINSTANCE_ERROR then
            @ShowModal:=GetProcAddress(HWordWeb,'ShowModalWordWebW');        // [dpv] ShowModalWordWeb -> ShowModalWordWebW
    If (HWordWeb>HINSTANCE_ERROR) and Assigned(ShowModal) then
     begin
     Inc(LoadCount);
     end
      else
       begin
       HWordWeb:=0;
       Raise EFreeWordWebError.Create('Could not load WordWeb (Must be version 6+)');
       end;
   end;
end;

procedure TFreeWordWeb.UnLoadWordWeb;
begin
  if (HWordWeb<>0) then
   begin
    Dec(LoadCount);
    if LoadCount=0 then FreeLibrary(HWordWeb);
   end;
end;

{$ENDIF}

procedure Register;
begin
  RegisterComponents('Freeware', [TFreeWordWeb]);
end;


initialization

{$IFDEF WIN64}
   WM_WordWebShowAtom:= 0;
{$ENDIF}


end.
