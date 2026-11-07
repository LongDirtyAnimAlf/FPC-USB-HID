unit usb;

{$ifdef FPC}
{$mode DELPHI}
{$endif}

interface

uses
  SysUtils, Classes, SyncObjs,
  contnrs,
  {$ifdef MSWINDOWS}
  {$ifdef FPC}
  Windows,
  {$else}
  Winapi.Windows,
  {$endif}
  JvHidControllerClass;
  {$else}
  usbcontroller;
  {$endif}

const
  USBSERIALREMOVEME ='I_AM_UNPLUGGED_AND_REMOVED';

type
  EUSBException = class(Exception);

  {$push}
  {$packrecords c}
  TReport = packed record
    ReportID: byte;
    //Data:    {packed?} array [0..15] of byte; // <-- this needs to be adapted to the report size
    Data:    packed array [0..63] of byte; // <-- this needs to be adapted to the report size
  end;
  {$pop}
  PReport = ^TReport;

  TDataEvent    = procedure(Sender: TObject; ReportID: Byte; const Data: Pointer; {%H-}Size: Word) of object;

  TUSBController = class
  strict private
    FDataEvent     : TDataEvent;
    FHidCtrl       : TJvHidDevice;
    FProductSerial : ansistring;
    //FaultCounter   : word;
    procedure SetDataEvent(const DataEvent: TJvHidDataEvent);
    function  GetDataEvent:TJvHidDataEvent;
    procedure SetDataReceived(const DataEvent: TDataEvent);
    function GetDataReceived: TDataEvent;
    procedure ReadCallBack({%H-}HidDev: TJvHidDevice; ReportID: Byte;const Data: Pointer; {%H-}Size: Word);
    procedure OnDataCallBack({%H-}HidDev: TJvHidDevice; ReportID: Byte;const Data: Pointer; {%H-}Size: Word);
    function GetShowReadThreading:boolean;
    function GetHidCtrl:TJvHidDevice;
  private
    LocalDataTimer    : TEvent;
    property OnData   : TJvHidDataEvent read GetDataEvent write SetDataEvent;
  public
    LocalData         : TReport;
    Accepted          : boolean;
    FlagForRemoval    : boolean;
    FaultCounter      : word;
    BoardNumber       : word;
    ControllerData    : TObject;
    constructor Create(HidDev: TJvHidDevice; SN:ansistring='');
    destructor Destroy;override;
    procedure EnableReadThreading;
    procedure DisableReadThreading;
    property  HidCtrl            : TJvHidDevice read GetHidCtrl;
    property  ProductSerial      : ansistring read FProductSerial;
    property  ReadThreading      : boolean read GetShowReadThreading;
    property  OnDataReceived     : TDataEvent read GetDataReceived write SetDataReceived;
  end;

  TUSBChangeEvent  = procedure(Sender: TObject;datacarrier:TUSBController) of object;

  TUSB=class
  strict private
    FHidCtl      : TJvHidDeviceController;

    FErrorLock   : TRTLCriticalSection;
    FInfoLock    : TRTLCriticalSection;

    FErrors      : TStringList;
    FInfo        : TStringList;
    FEmulation   : boolean;

    FEnabled     : Boolean;
    FWaitEx      : Boolean;

    FTargetBoardNumber: word;
    FFoundController : TUSBController;

    FAcceptedDevices: TFPObjectHashTable;

    FOnUSBDeviceChange: TUSBChangeEvent;

    procedure AddErrors(data:string);
    function  GetErrors:String;
    procedure AddInfo(data:string);
    function  GetInfo:String;
    procedure SetEnabled(Value: Boolean);

    procedure SendDevice(USBDev: TUSBController);
    function  HidCtlEnumerate(HidDev: TJvHidDevice;const {%H-}Idx: Integer): Boolean;
    function  GetHidCtl:TJvHidDeviceController;

    function  Enumerate:integer;

    procedure FindByBoardNumber(Item: TObject; const Key: string; var Continue: Boolean);

    function  FGetBoardCount:Longword;
  protected
    procedure DeviceArrival(HidDev: TJvHidDevice);
    procedure DeviceRemoval(HidDev: TJvHidDevice);
  public
    constructor Create;
    destructor Destroy;override;

    function  CheckVendorProduct(const {%H-}VID,{%H-}PID:word):boolean;virtual;
    function  CheckHIDDevice(const {%H-}HidDev: TJvHidDevice):boolean;virtual;

    function  HidWriteReadSimple(Ctrl: TUSBController; WriteOnly:boolean=false):boolean;
    function  HidWriteRead(Ctrl: TUSBController; WriteOnly:boolean=false):boolean;

    function  HidReadWrite(Ctrl: TUSBController; WriteOnly:boolean=false):boolean; deprecated 'use HidWriteRead or HidWriteReadSimple';

    function  FindBoard(const BN: word): TUSBController;

    property  Emulation:boolean read FEmulation;

    property  Errors:String read GetErrors write AddErrors;
    property  Info:String read GetInfo write AddInfo;

    property  Enabled: Boolean read FEnabled write SetEnabled;
    property  WaitEx: Boolean read FWaitEx write FWaitEx;

    property  OnUSBDeviceChange: TUSBChangeEvent read FOnUSBDeviceChange write FOnUSBDeviceChange;

    property  USBMasterController:TJvHidDeviceController read GetHidCtl;

    property  BoardCount:Longword read FGetBoardCount;
  end;

implementation

{$ifndef MSWINDOWS}
uses
  Unix,
  BaseUnix;
{$endif}

function UTF16ToUTF8(const s: UnicodeString): string;
begin
  {$IFDEF UNICODE}
  Result:=s;
  {$ELSE}
    if s='' then exit('');
    Result:=UTF8Encode(s);
    // prevent UTF8 codepage appear in the strings - we don't need codepage
    // conversion magic
    SetCodePage(RawByteString(Result), CP_ACP, False);
  {$ENDIF}
end;

constructor TUSBController.Create(HidDev: TJvHidDevice; SN:ansistring);
begin
  Inherited Create;
  ControllerData:=nil;
  LocalDataTimer:=nil;
  FaultCounter:=0;
  Accepted:=true; // normally, we accept the devices !
  FlagForRemoval:=false;
  BoardNumber:=MaxWord;
  FProductSerial:=SN;
  //HidDev.OnData:=nil;
  //FHidCtrl:=@HidDev;
  FHidCtrl:=HidDev;
end;

destructor TUSBController.Destroy;
begin
  if Assigned(LocalDataTimer) then LocalDataTimer.Destroy;
  LocalDataTimer:=nil;
  if Assigned(ControllerData) then ControllerData.Destroy;
  ControllerData:=nil;

  FHidCtrl:=nil;

  inherited Destroy;
end;

procedure TUSBController.EnableReadThreading;
begin
  if Assigned(HidCtrl) then
  begin
    HidCtrl.FlushQueue;
    // Start reading thread and direct data to ReadCallBack
    OnData:=ReadCallBack;
    // Sleep a bit to give threads some time to startup
    Sleep(25);
  end;
end;

procedure TUSBController.DisableReadThreading;
begin
  OnData:=nil;
end;

function TUSBController.GetShowReadThreading:boolean;
begin
  result:=Assigned(OnData);
end;

function TUSBController.GetHidCtrl:TJvHidDevice;
begin
  //result:=FHidCtrl^;
  result:=FHidCtrl;
end;

procedure TUSBController.ReadCallBack(HidDev: TJvHidDevice; ReportID: Byte;const Data: Pointer; Size: Word);
var
  x: Integer;
  P: PByte;
begin
  LocalData.ReportID:=ReportID;
  P := PByte(Data);
  for x := Low(LocalData.Data) to High(LocalData.Data) do
  begin
    LocalData.Data[x]:=P^;
    Inc(P);
  end;
  if Assigned(LocalDataTimer) then LocalDataTimer.SetEvent;
end;

procedure TUSBController.OnDataCallBack(HidDev: TJvHidDevice; ReportID: Byte;const Data: Pointer; Size: Word);
begin
  //if Assigned(FDataEvent) then FDataEvent(HidDev,ReportID,Data,Size);
  if Assigned(FDataEvent) then FDataEvent(Self,ReportID,Data,Size);
end;

procedure TUSBController.SetDataEvent(const DataEvent: TJvHidDataEvent);
begin
  if Assigned(HidCtrl) then
  begin
    if (NOT Assigned(HidCtrl.OnData)) then
      HidCtrl.OnData:=DataEvent
    else
      raise EUSBException.Create('OnData is already set !!');
    //HidCtrl.OnData:=DataEvent;
    if Assigned(HidCtrl.OnData) then
    begin
      LocalDataTimer:=TEvent.Create(nil, true, false, '');
      LocalDataTimer.ResetEvent;
    end;
  end;
  if Assigned(LocalDataTimer) then
  begin
    if ((NOT Assigned(HidCtrl)) OR (NOT Assigned(DataEvent))) then
    begin
     LocalDataTimer.Destroy;
     LocalDataTimer:=nil;
    end;
  end;
end;

function TUSBController.GetDataEvent: TJvHidDataEvent;
begin
  if Assigned(HidCtrl) then
    result:=HidCtrl.OnData
  else
    result:=nil;
end;

procedure TUSBController.SetDataReceived(const DataEvent: TDataEvent);
begin
  FDataEvent:=DataEvent;
  if Assigned(HidCtrl) then
  begin
    if Assigned(FDataEvent) then
      HidCtrl.OnData:=OnDataCallBack
    else
      HidCtrl.OnData:=nil;

    (*
    if (NOT Assigned(HidCtrl.OnData)) then
      HidCtrl.OnData:=OnDataCallBack
    else
      raise EUSBException.Create('OnData is already set !!');
    *)
  end;
end;

function TUSBController.GetDataReceived: TDataEvent;
begin
  result:=FDataEvent;
end;

constructor TUSB.Create;
begin
  inherited Create;

  {$ifdef FPC}
  InitCriticalSection(FErrorLock);
  InitCriticalSection(FInfoLock);
  {$else}
  InitializeCriticalSection(FErrorLock);
  InitializeCriticalSection(FInfoLock);
  {$endif}

  FErrors       := TStringList.Create;
  FInfo         := TStringList.Create;
  FEmulation    := True;
  FEnabled      := False;
  FWaitEx       := False;

  // Set OwnsObjects to True if you want the dictionary to free the objects on destroy/clear
  FAcceptedDevices := TFPObjectHashTable.Create(true);

  if (NOT Assigned(FHidCtl)) then
  begin
   FHidCtl:=TJvHidDeviceController.Create(nil);
   //FHidCtl:=HidCtl;
   //USBMasterController.DevThreadSleepTime:=USBTimeout;
   //USBMasterController.DevThreadSleepTime:=10;
   USBMasterController.OnArrival:= nil;
   USBMasterController.OnRemoval:= nil;
   USBMasterController.OnDeviceChange:=nil;
   USBMasterController.OnEnumerate:=HidCtlEnumerate;
  end;
end;

destructor TUSB.Destroy;
begin
  if Assigned(FHidCtl) then
  begin
   FHidCtl.OnArrival:= nil;
   FHidCtl.OnRemoval:= nil;
   FHidCtl.OnDeviceChange:=nil;
   FHidCtl.OnEnumerate:=nil;
   FHidCtl.Destroy;
   FHidCtl:=nil;
  end;
  FErrors.Free;
  FInfo.Free;

  FAcceptedDevices.Free; // Automatically frees stored objects if OwnsObjects was True

  {$ifdef FPC}
  DoneCriticalSection(FInfoLock);
  DoneCriticalSection(FErrorLock);
  {$else}
  DeleteCriticalSection(FInfoLock);
  DeleteCriticalSection(FErrorLock);
  {$endif}

  inherited Destroy;
end;

procedure TUSB.SendDevice(USBDev: TUSBController);
begin
  if Assigned(FOnUSBDeviceChange) then FOnUSBDeviceChange(Self,USBDev);
end;

procedure TUSB.SetEnabled(Value: Boolean);
begin
  if Value <> FEnabled then
  begin
    FEnabled := Value;
    USBMasterController.Enabled:=FEnabled;
    if FEnabled then
    begin
      USBMasterController.OnArrival:= DeviceArrival;
      USBMasterController.OnRemoval:= DeviceRemoval;
      // Get and process the connected devices
      Enumerate;
    end
    else
    begin
      USBMasterController.OnArrival:= nil;
      USBMasterController.OnRemoval:= nil;
    end;
  end;
end;

function TUSB.HidCtlEnumerate(HidDev: TJvHidDevice; const Idx: Integer): Boolean;
begin
  result:=True;
  DeviceArrival(HidDev);
end;

function TUSB.Enumerate:integer;
begin
  result:=USBMasterController.Enumerate;
end;

function TUSB.HidWriteReadSimple(Ctrl: TUSBController; WriteOnly:boolean):boolean;
var
  error           : boolean;
  BytesProcessed  : DWORD;
  Err             : DWORD;
begin
  error:=True;

  if Assigned(Ctrl) then
  begin
    try
      if Assigned(Ctrl.HidCtrl) then
      begin
        if ((NOT WriteOnly) and Ctrl.ReadThreading) then
          raise EUSBException.Create('Simple reading not allowed with threaded reading enabled !')
        else
        begin
          BytesProcessed:=0;
          if (NOT WriteOnly) then Ctrl.HidCtrl.FlushQueue;
          error:=(NOT Ctrl.HidCtrl.WriteFile(Ctrl.LocalData, Ctrl.HidCtrl.Caps.OutputReportByteLength, BytesProcessed));
          error:=(error OR (BytesProcessed<>Ctrl.HidCtrl.Caps.OutputReportByteLength));
          if (error) then
          begin
            {$ifdef MSWINDOWS}
            Err := GetLastError;
            {$else}
            Err := fpgeterrno;
            {$endif}
            AddErrors(Format('USB normal write error: %s (%x)', [SysErrorMessage(Err), Err]));
          end;

          if ( (NOT WriteOnly) AND (NOT error) AND (NOT Ctrl.ReadThreading) ) then
          begin
            FillChar(Ctrl.LocalData, SizeOf(Ctrl.LocalData), 0);
            BytesProcessed:=0;
            //error:=(NOT Ctrl.HidCtrl.ReadFile(Ctrl.LocalData, Ctrl.HidCtrl.Caps.InputReportByteLength, BytesProcessed));
            error:=(NOT Ctrl.HidCtrl.ReadFileTimeOut(Ctrl.LocalData, Ctrl.HidCtrl.Caps.InputReportByteLength, BytesProcessed, Ctrl.HidCtrl.ThreadSleepTime));
            error:=(error OR (BytesProcessed<>Ctrl.HidCtrl.Caps.InputReportByteLength));
            if (error) then
            begin
              {$ifdef MSWINDOWS}
              Err := GetLastError;
              {$else}
              Err := fpgeterrno;
              {$endif}
              AddErrors(Format('USB normal read error: %s (%x)', [SysErrorMessage(Err), Err]));
            end;
          end;
        end;
      end;
    except
      error:=true;
      AddErrors('Unknown USB exception !!');
    end;
  end;

  result:=error;
end;

function TUSB.HidWriteRead(Ctrl: TUSBController; WriteOnly:boolean):boolean;
var
  error                   : boolean;
  BytesProcessed          : DWORD;
  TotalBytesProcessed     : DWORD;
  Err                     : DWORD;
begin
  error:=True;

  if Assigned(Ctrl) then
  begin
    try
      if Assigned(Ctrl.HidCtrl) then
      begin
        if (NOT WriteOnly) then
        begin
          Ctrl.HidCtrl.FlushQueue;
          if (Assigned(Ctrl.OnData) AND Assigned(Ctrl.LocalDataTimer)) then Ctrl.LocalDataTimer.ResetEvent;
        end;
        TotalBytesProcessed:=0;
        while true do
        begin
          BytesProcessed:=0;
          error:=(NOT Ctrl.HidCtrl.WriteFile(Ctrl.LocalData, Ctrl.HidCtrl.Caps.OutputReportByteLength, BytesProcessed));
          error:=(error OR (BytesProcessed=0));
          if (error) then
          begin
            {$ifdef MSWINDOWS}
            Err := GetLastError;
            {$else}
            Err := fpgeterrno;
            {$endif}
            AddErrors(Format('USB normal write error: %s (%x)', [SysErrorMessage(Err), Err]));
            break;
          end;
          Inc(TotalBytesProcessed,BytesProcessed);
          if (TotalBytesProcessed=Ctrl.HidCtrl.Caps.OutputReportByteLength) then break;
          //break;
        end;

        if (NOT error) AND (NOT WriteOnly) then
        begin
          if Assigned(Ctrl.OnData) then
          begin
           error:=True;
           if (WaitEx {OR True}) then
           begin
             Err:=0;
             repeat
               if (IsMultiThread AND (MainThreadID=GetCurrentThreadID)) then
               begin
                 CheckSynchronize(Ctrl.HidCtrl.ThreadSleepTime DIV 10);
                 //CheckSynchronize;
               end;
               // While we are waiting, the device might be removed
               // So check if the device is still valid
               if Assigned(Ctrl) then
                 error:=(Ctrl.LocalDataTimer.WaitFor(Ctrl.HidCtrl.ThreadSleepTime DIV 10)<>wrSignaled)
               else
                 error:=true;
               Inc(Err);
             until ((NOT error) OR (Err>10) OR (NOT Assigned(Ctrl)));
           end
           else
           begin
             if (IsMultiThread AND (MainThreadID=GetCurrentThreadID)) then
             begin
               CheckSynchronize(Ctrl.HidCtrl.ThreadSleepTime);
               //CheckSynchronize;
             end;
             // While we are waiting, the device might be removed
             // So check if the device is still valid
             if Assigned(Ctrl) then
               error:=(Ctrl.LocalDataTimer.WaitFor(Ctrl.HidCtrl.ThreadSleepTime)<>wrSignaled)
             else
               error:=true;
           end;
           if error then
           begin
             FillChar(Ctrl.LocalData, SizeOf(Ctrl.LocalData), 0);
             AddErrors('USB thread read timeout !!');
           end;
          end
          else
          begin
            TotalBytesProcessed:=0;
            while true do
            begin
              FillChar(Ctrl.LocalData, SizeOf(Ctrl.LocalData), 0);
              BytesProcessed:=0;
              //error:=(NOT Ctrl.HidCtrl.ReadFile(Ctrl.LocalData, Ctrl.HidCtrl.Caps.InputReportByteLength, BytesProcessed));
              error:=(NOT Ctrl.HidCtrl.ReadFileTimeOut(Ctrl.LocalData, Ctrl.HidCtrl.Caps.InputReportByteLength, BytesProcessed, Ctrl.HidCtrl.ThreadSleepTime));
              error:=(error OR (BytesProcessed=0));
              if (error) then
              begin
                //windows.beep(1000,100);
                FillChar(Ctrl.LocalData, SizeOf(Ctrl.LocalData), 0);
                if (Ctrl.HidCtrl.Err<>ERROR_SUCCESS) then
                  AddErrors(Format('USB normal read error: %s (%x)', [SysErrorMessage(Ctrl.HidCtrl.Err), Ctrl.HidCtrl.Err]));
                break;
              end
              else
              begin
                Inc(TotalBytesProcessed,BytesProcessed);
                if (TotalBytesProcessed=Ctrl.HidCtrl.Caps.InputReportByteLength) then break;
                //break;
              end;
            end;
          end;
        end;
      end;
    except
      error:=true;
      AddErrors('Unknown USB exception !!');
    end;
  end;

  result:=error;
end;

function TUSB.HidReadWrite(Ctrl: TUSBController; WriteOnly:boolean):boolean;
begin
  result:=HidWriteReadSimple(Ctrl,WriteOnly);
  //result:=HidWriteRead(Ctrl,WriteOnly);
end;

procedure TUSB.DeviceRemoval(HidDev: TJvHidDevice);
var
  Controller : TUSBController;
begin
  //AddInfo('Device removal. VID: '+InttoStr(HidDev.Attributes.VendorID)+'. PID: '+InttoStr(HidDev.Attributes.ProductID)+'.');
  if (CheckVendorProduct(HidDev.Attributes.VendorID,HidDev.Attributes.ProductID) AND CheckHIDDevice(HidDev)) then
  begin
    AddInfo('Correct device removal. VID: '+InttoStr(HidDev.Attributes.VendorID)+'. PID: '+InttoStr(HidDev.Attributes.ProductID)+'.');

    // Retrieve the stored instance directly
    Controller := TUSBController(FAcceptedDevices.Items[HidDev.PnPInfo.DevicePath]);

    if Assigned(Controller) then
    begin
      Controller.FlagForRemoval := true;
      SendDevice(Controller);
      FAcceptedDevices.Delete(HidDev.PnPInfo.DevicePath);
    end;

    if HidDev.IsCheckedOut then USBMasterController.CheckIn(HidDev);
  end;
  FEmulation:=(USBMasterController.NumCheckedOutDevices=0);
  //if (MainThreadID=GetCurrentThreadID) then CheckSynchronize;
end;

procedure TUSB.DeviceArrival(HidDev: TJvHidDevice);
var
  LocalSerial      : string;
  Controller : TUSBController;
begin
  if (CheckVendorProduct(HidDev.Attributes.VendorID,HidDev.Attributes.ProductID) AND CheckHIDDevice(HidDev)) then
  begin
    AddInfo('Correct device arrival. VID: '+InttoStr(HidDev.Attributes.VendorID)+'. PID: '+InttoStr(HidDev.Attributes.ProductID)+'.');

    LocalSerial:='';
    // Our special processing of product serial
    // Should be removed if not needed by our main application
    if ((LocalSerial='') OR (Length(LocalSerial)<>29)) then LocalSerial:=HidDev.DeviceStrings[6];
    if ((LocalSerial='') OR (Length(LocalSerial)<>29)) then LocalSerial:=HidDev.DeviceStrings[5];
    if ((LocalSerial='') OR (Length(LocalSerial)<>29)) then LocalSerial:=HidDev.DeviceStrings[4];
    if ((LocalSerial='') OR (Length(LocalSerial)<>29)) then LocalSerial:=string(HidDev.SerialNumber);
    // Last resort serial
    if ((LocalSerial='') OR (Length(LocalSerial)<>29)) then LocalSerial:=InttoStr(HidDev.Attributes.VendorID)+'_'+InttoStr(HidDev.Attributes.ProductID)+'_'+InttoStr(HidDev.PnPInfo.DeviceID);

    // Check serial
    if LocalSerial='' then
    begin
      AddInfo('Severe error while receiving serial number of controller !!!!');
      AddInfo('Therefor: ignoring the USB device !!');
    end
    else
    // Check if our report fits the device report
    if ((SizeOf(TReport)<HidDev.Caps.OutputReportByteLength) AND (SizeOf(TReport)<HidDev.Caps.InputReportByteLength)) then
    begin
      AddInfo('Severe error whith app report length (too short) against that of the controller !!!!');
      AddInfo('Therefor: ignoring the USB device !!');
    end
    else
    begin
      // Flush all pending reports
      HidDev.FlushQueue;
      // To prevent overlapped read/write errors
      // Prevent frequent ERROR_OPERATION_ABORTED (0x3E3) and timeouts.
      {$ifdef MSWINDOWS}
      HidDev.NumInputBuffers:=128;
      HidDev.NumOverlappedBuffers:=128;
      {$endif}

      // Create a new controller for this HID device
      Controller := TUSBController.Create(HidDev,LocalSerial);
      // Add controller into the list of HID controllers that we maintain
      FAcceptedDevices.Add(HidDev.PnPInfo.DevicePath, Controller);

      if (NOT HidDev.IsCheckedOut) then
      begin
        // Perform checkout and send device to boss with serial to indicate arrival
        //AddInfo('Correct device arrival not yet checked out. VID: '+InttoStr(HidDev.Attributes.VendorID)+'. PID: '+InttoStr(HidDev.Attributes.ProductID)+'.');
        if HidDev.CheckOut then
        begin
          // Give internal threads some time to start
          //sleep(200);
          //AddInfo('Correct device arrival checked out. VID: '+InttoStr(HidDev.Attributes.VendorID)+'. PID: '+InttoStr(HidDev.Attributes.ProductID)+'.');
          // Send device to boss
          SendDevice(Controller);
          if (NOT Controller.Accepted) then
          begin
            // Remove the controller from the list of HID controllers that we maintain
            FAcceptedDevices.Delete(HidDev.PnPInfo.DevicePath);
            // The device is not accepted by the boss, we need to checkin again !
            USBMasterController.CheckIn(HidDev);
          end;
        end;
      end;
    end;
  end
  else
  begin
    if Assigned(FOnUSBDeviceChange) then
    begin
      // We might send some info about other devices not in our list of accepted devices
      FOnUSBDeviceChange(Self,nil);
    end;
  end;
  FEmulation:=(USBMasterController.NumCheckedOutDevices=0);
  //if (MainThreadID=GetCurrentThreadID) then CheckSynchronize;
end;

procedure TUSB.AddErrors(data:string);
begin
  if length(data)>0 then
  begin
    EnterCriticalSection(FErrorLock);
    while (FErrors.Count>1000) do FErrors.Delete(0);
    FErrors.Append(DateTimeToStr(Now)+'; USB error: '+data);
    //FErrors.Append('USB error: '+data);
    LeaveCriticalSection(FErrorLock);
  end;
end;

function TUSB.GetErrors:String;
begin
  EnterCriticalSection(FErrorLock);
  if FErrors.Count>0 then
  begin
    result:=FErrors.CommaText;
    FErrors.Clear;
  end else result:='';
  LeaveCriticalSection(FErrorLock);
end;

procedure TUSB.AddInfo(data:string);
begin
  if Length(data)>0 then
  begin
    EnterCriticalSection(FInfoLock);
    while FInfo.Count>1000 do FInfo.Delete(0);
    FInfo.Append(data);
    LeaveCriticalSection(FInfoLock);
  end;
end;

function TUSB.GetInfo:String;
begin
  {$ifdef UNIX}
  AddInfo(USBMasterController.DebugInfo);
  {$endif}
  EnterCriticalSection(FInfoLock);
  if FInfo.Count>0 then
  begin
    result:=FInfo.Text;
    FInfo.Clear;
  end else result:='';
  LeaveCriticalSection(FInfoLock);
end;

function TUSB.CheckVendorProduct(const VID,PID:word):boolean;
begin
  result:=true;
end;

function TUSB.CheckHIDDevice(const HidDev: TJvHidDevice):boolean;
begin
  result:=true;
end;

function TUSB.GetHidCtl:TJvHidDeviceController;
begin
  result:=FHidCtl;
end;

procedure TUSB.FindByBoardNumber(Item: TObject; const Key: string; var Continue: Boolean);
var
  UC: TUSBController;
begin
  UC := TUSBController(Item);
  if (UC.BoardNumber = FTargetBoardNumber) then
  begin
    FFoundController := UC;
    Continue := False;
  end
  else
  begin
    Continue := True;
  end;
end;

function TUSB.FindBoard(const BN: word): TUSBController;
begin
  if (Assigned(FFoundController) AND (BN=FFoundController.BoardNumber)) then
  begin
    result:=nil;

    // Retrieve the stored instance directly
    //FFoundController := TUSBController(FAcceptedDevices.Items[FFoundController.HidCtrl.PnPInfo.DevicePath]);
    //if (Assigned(FFoundController) AND (BN=FFoundController.BoardNumber)) then Result := FFoundController;

    //OR just do this !!

    // Quick lookup of latest search result when correct !!
    Result := FFoundController;
  end
  else
  begin
    FTargetBoardNumber := BN;
    FFoundController := nil;
    FAcceptedDevices.Iterate(FindByBoardNumber);
    Result := FFoundController;
  end;
end;

function TUSB.FGetBoardCount:Longword;
begin
  result:=FAcceptedDevices.Count;
end;

end.
