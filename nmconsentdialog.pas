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
    procedure FormCreate(Sender: TObject);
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

uses uLocalization;

{$R *.lfm}

{ TNodeMavenConsentDlg }

procedure TNodeMavenConsentDlg.FormShow(Sender: TObject);
begin
  FAgree:=false;

  ButtonPanel1.CancelButton.SetFocus;

  if not AdditionalText.IsEmpty then
    Label1.Caption:=Label1.Caption+sLineBreak+sLineBreak+AdditionalText;
end;

procedure TNodeMavenConsentDlg.FormCreate(Sender: TObject);
begin
  ButtonPanel1.OKButton.Caption := Localizer.I18N('IAgree');
  ButtonPanel1.CancelButton.Caption := Localizer.I18N('IDisagree');
end;

procedure TNodeMavenConsentDlg.OKButtonClick(Sender: TObject);
begin
  FAgree:=true;
end;

end.

