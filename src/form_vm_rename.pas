{ SPDX-License-Identifier: BSD-3-Clause

Copyright (c) 2026, J. Alonso Cárdenas <acardenas@bsd-peru.org>

}

unit form_vm_rename;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Buttons,
  ComCtrls;

type

  { TFormVmRename }

  TFormVmRename = class(TForm)
    BitBtnClose: TBitBtn;
    BitBtnSave: TBitBtn;
    EditCurrentVmName: TEdit;
    EditNewVmName: TEdit;
    GroupBox1: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    StatusBarVmRename: TStatusBar;
    procedure FormShow(Sender: TObject);
  private

  public
    function FormValidate():Boolean;
  end;

var
  FormVmRename: TFormVmRename;

implementation

{$R *.lfm}

{ TFormVmRename }

uses
  unit_util, unit_language, unit_global;

procedure TFormVmRename.FormShow(Sender: TObject);
begin
  StatusBarVmRename.Font.Color:=clTeal;
  StatusBarVmRename.SimpleText:=EmptyStr;

  EditNewVmName.Clear;
  EditNewVmName.SetFocus;
end;

function TFormVmRename.FormValidate(): Boolean;
begin
  Result:=True;

  StatusBarVmRename.Font.Color:=clTeal;
  StatusBarVmRename.SimpleText:=EmptyStr;

  if GetNewVmName(EditCurrentVmName.Text) then
  begin
    StatusBarVmRename.Font.Color:=clRed;
    StatusBarVmRename.SimpleText:=vm_rename_not_exists;

    Result:=False;
    Exit;
  end
  else if not CheckVmName(EditNewVmName.Text) then
  begin
    StatusBarVmRename.Font.Color:=clRed;
    StatusBarVmRename.SimpleText:=check_vm_name;

    Result:=False;
    Exit;
  end
  else if not GetNewVmName(EditNewVmName.Text) then
  begin
    StatusBarVmRename.Font.Color:=clRed;
    StatusBarVmRename.SimpleText:=vm_rename_exists;

    Result:=False;
    Exit;
  end
end;

end.

