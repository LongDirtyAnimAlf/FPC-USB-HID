unit usbbase;

interface

{$ifdef FPC}
{$mode Delphi}
{$endif}

uses
  {$ifdef MSWindows}
  Windows,
  {$endif}
  SysUtils, Classes,
  usb;

type
  EUSBException = class(Exception);

  TDeviceEvent    = procedure(Sender: TObject;datacarrier:integer) of object;

  TDataDevice=class;

  TMyUSB = class(TUSB)
  public
    function CheckVendorProduct(const VID,PID:word):boolean;override;
  end;

  TDataDevice=class
  strict private
    FDataSource    : TMyUSB;
    FEmulation     : boolean;
    FEnabled       : boolean;
  private
    FOnDeviceChange: TDeviceEvent;

    AppName:string;

    function  GetErrors:String;
    procedure AddErrors(data:string);

    function  GetInfo:String;
    procedure AddInfo(data:string);

    procedure UpdateUSBDevice(Sender: TObject;Board:TUSBController);

    procedure SetEnabled(Value: Boolean);
  public
    MaxErrors:word;

    constructor Create(aName:string);
    destructor Destroy;override;

    function  CheckParameters(board:word):boolean;

    property  OnDeviceChange: TDeviceEvent read FOnDeviceChange write FOnDeviceChange;

    property  DataSource:TMyUSB read FDataSource;
    property  Emulation:boolean read FEmulation;
    property  Enabled: Boolean read FEnabled write SetEnabled;

    property  Errors:String read GetErrors;
    property  Info:String read GetInfo;
  end;

implementation

function TMyUSB.CheckVendorProduct(const VID,PID:word):boolean;
const
  VENDORID_BASE                 = $04D8;
  PRODUCTID_BASE                = $003E;
  VENDORID_ALT                  = $ABCD;
  PRODUCTID_ALT                 = $1234;
begin
  result:=
  (
  ( (VENDORID_BASE=VID) AND (PRODUCTID_BASE=PID) )
  OR
  ( (VENDORID_ALT=VID) AND (PRODUCTID_ALT=PID) )
  );
end;

constructor TDataDevice.Create(aName:string);
begin
  AppName:=aName;
  MaxErrors  := 2;

  FDataSource:=TMyUSB.Create;
end;

destructor TDataDevice.Destroy;
var
  Ctrl:TUSBController;
  I: integer;
begin
  FDataSource.Destroy;
end;

procedure TDataDevice.SetEnabled(Value: Boolean);
begin
  if (Value <> FEnabled) then
  begin
    FEnabled := Value;
    if FEnabled then
    begin
      DataSource.OnUSBDeviceChange:=UpdateUSBDevice;
    end
    else
    begin
      DataSource.OnUSBDeviceChange:=nil;
    end;
    DataSource.Enabled:=FEnabled;
  end;
end;

procedure TDataDevice.UpdateUSBDevice(Sender: TObject;Board:TUSBController);
var
  localboard:word;
begin
  localboard:=0;

  if Assigned(Board) then
  begin
    // We perform a check
    // If check fails, do not accept device !!
    Board.Accepted:=false;

    if (NOT Board.FlagForRemoval) then
    begin
      Board.Accepted:=True;

      localboard:=DataSource.USBMasterController.NumCheckedOutDevices;

      if Assigned(DataSource.FindBoard(localboard)) then
      begin
        raise EUSBException.Create('USBboard to be added with boardnumber that is already taken !! Should never happen. Please check code !');
      end;

      Board.BoardNumber:=localboard;

      //Board.OnDataReceived:=OnDeviceData;
      if (Board.Accepted AND Assigned(FOnDeviceChange)) then FOnDeviceChange(Self,localboard);
    end
    else
    begin
      // Removal
      localboard:=Board.BoardNumber;
      AddInfo('Board [#'+InttoStr(localboard)+'] removed.');

      if Assigned(FOnDeviceChange) then FOnDeviceChange(Self,-1*localboard);

      if (localboard=0) then
      begin
        // In theory, we should never get here, but anyhow.
        raise EUSBException.Create('Databoard to be removed does not exist. Should never happen. Please check code !');
      end;
    end;

    if Assigned(Board) then
    begin
      if (Board.Accepted) then
        AddInfo('Correct device accepted. VID: '+InttoStr(Board.HidCtrl.Attributes.VendorID)+'. PID: '+InttoStr(Board.HidCtrl.Attributes.ProductID)+'.')
      else
        AddInfo('Correct device NOT accepted. VID: '+InttoStr(Board.HidCtrl.Attributes.VendorID)+'. PID: '+InttoStr(Board.HidCtrl.Attributes.ProductID)+'.');
    end;

    AddInfo('Done.');
  end;
end;

function TDataDevice.CheckParameters(board:word):boolean;
var
  Ctrl:TUSBController;
begin
  result:=true;
  if FEmulation then exit;
  if (DataSource.BoardCount=0) then exit;
  Ctrl:=DataSource.FindBoard(board);
  if (NOT Assigned(Ctrl)) then exit;
  result:=(NOT Assigned(Ctrl.HidCtrl));
end;

function TDataDevice.GetErrors:String;
begin
  result:=DataSource.Errors;
  DataSource.Errors:='';
end;

function TDataDevice.GetInfo:String;
begin
  result:=DataSource.Info;
  DataSource.Info:='';
end;

procedure TDataDevice.AddInfo(data:string);
begin
  if Length(data)>0 then
  begin
    DataSource.Info:=data;
  end;
end;

procedure TDataDevice.AddErrors(data:string);
begin
  if Length(data)>0 then
  begin
    DataSource.Errors:=data;
  end;
end;

end.
