unit NMConsentDialog;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ButtonPanel;

type

  { TNodeMavenConsentDlg }

  TNodeMavenConsentDlg = class(TForm)
    ButtonPanel1: TButtonPanel;
    Label1: TLabel;
    procedure FormShow(Sender: TObject);
    procedure OKButtonClick(Sender: TObject);
  private
    FAgree: boolean;
  public
    AdditionalText: string;
    property Agree: boolean read FAgree;
  end;

var
  NodeMavenConsentDlg: TNodeMavenConsentDlg;

implementation

{$R *.lfm}

{ TNodeMavenConsentDlg }

procedure TNodeMavenConsentDlg.FormShow(Sender: TObject);
begin
  FAgree:=false;

  ButtonPanel1.CancelButton.SetFocus;

  if not AdditionalText.IsEmpty then
    Label1.Caption:=Label1.Caption+sLineBreak+sLineBreak+AdditionalText;
end;

procedure TNodeMavenConsentDlg.OKButtonClick(Sender: TObject);
begin
  FAgree:=true;
end;

end.

