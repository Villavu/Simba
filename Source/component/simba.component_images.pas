{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Images for components.
  Images are stored as resources added with "Project options > Resources"
}
unit simba.component_images;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Graphics, ImgList,
  simba.base;

type
  TSimbaImages = class(TImageList)
  protected
    // OnGetWidthForPPI: the screen DPI's icon size, whatever APPI asks for.
    procedure DoWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer; var AResultWidth: Integer);
  public
    SIMBA: Integer;
    DOCUMENT: Integer;
    FOLDER: Integer;
    FOLDER_RECENT: Integer;
    ARROW_RIGHT: Integer;
    ARROW_DOWN: Integer;
    ARROW_UP_GREEN: Integer;
    ARROW_DOWN_RED: Integer;
    TICK: Integer;
    CLOSE: Integer;
    CLOSE_ALL: Integer;
    COMPILE: Integer;
    PLAY: Integer;
    PAUSE: Integer;
    STOP: Integer;
    POWER: Integer;
    NEW: Integer;
    SAVE: Integer;
    SAVE_AS: Integer;
    SAVE_ALL: Integer;
    COLOR_PICKER: Integer;
    AREA_SELECTOR: Integer;
    TARGET_SELECTOR: Integer;
    ERASER: Integer;
    PACKAGE: Integer;
    PACKAGE_UPDATES: Integer;
    SETTINGS: Integer;
    COLORS: Integer;
    SHAPES: Integer;
    COPY: Integer;
    CUT: Integer;
    PASTE: Integer;
    UNDO: Integer;
    REDO: Integer;
    UPPERCASE: Integer;
    LOWERCASE: Integer;
    SELECT_ALL: Integer;
    SELECT_LINE: Integer;
    SELECT_WORD: Integer;

    FIND: Integer;
    FIND_NEXT: Integer;
    FIND_PREV: Integer;
    FIND_REPLACE: Integer;
    FIND_FILES: Integer;
    GOTO_LINE: Integer;
    PROP: Integer;
    METHOD: Integer;
    TYPE_DECL: Integer;
    VARIABLE: Integer;
    ENUM: Integer;
    EYE: Integer;
    WRITE_BUG: Integer;
    GITHUB: Integer;
    INFO: Integer;
    SECTION: Integer;
    PEN: Integer;
    WINDOW: Integer;
  end;

var
  SimbaImages: TSimbaImages;

implementation

uses
  LCLType, Forms,
  simba.initializations,
  simba.ide_utils;

procedure TSimbaImages.DoWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer; var AResultWidth: Integer);
begin
  AResultWidth := ImageWidthForDPI(Screen.PixelsPerInch);
end;

procedure CreateSimbaImages;

  function ImageFromResource(const Name: String): TCustomBitmap;
  var
    Stream: TStream;
  begin
    Stream := TResourceStream.Create(HINSTANCE, Name, RT_RCDATA);
    try
      Result := TPortableNetworkGraphic.Create();
      Result.LoadFromStream(Stream);
    finally
      Stream.Free();
    end;
  end;

  function Add(const Name: String): Integer;
  var
    Bmp16, Bmp24, Bmp32: TCustomBitmap;
  begin
    Bmp16 := ImageFromResource(Name);
    Bmp24 := ImageFromResource(Name + '_150');
    Bmp32 := ImageFromResource(Name + '_200');

    Result := SimbaImages.AddMultipleResolutions([
      Bmp16, Bmp24, Bmp32
    ]);

    Bmp16.Free();
    Bmp24.Free();
    Bmp32.Free();
  end;

begin
  SimbaImages := TSimbaImages.Create(Application);
  SimbaImages.RegisterResolutions([16,24,32]);
  SimbaImages.OnGetWidthForPPI := @SimbaImages.DoWidthForPPI;

  SimbaImages.SIMBA         := Add('SIMBA');
  SimbaImages.DOCUMENT      := Add('DOCUMENT');
  SimbaImages.FOLDER        := Add('FOLDER');
  SimbaImages.FOLDER_RECENT := Add('FOLDER_RECENT');

  SimbaImages.ARROW_RIGHT     := Add('ARROW_RIGHT');
  SimbaImages.ARROW_DOWN      := Add('ARROW_DOWN');
  SimbaImages.ARROW_UP_GREEN  := Add('ARROW_UP_GREEN');
  SimbaImages.ARROW_DOWN_RED  := Add('ARROW_DOWN_RED');
  SimbaImages.TICK            := Add('TICK');
  SimbaImages.CLOSE           := Add('CLOSE');
  SimbaImages.CLOSE_ALL       := Add('CLOSE_ALL');
  SimbaImages.COMPILE         := Add('COMPILE');
  SimbaImages.PLAY            := Add('RUN');
  SimbaImages.PAUSE           := Add('PAUSE');
  SimbaImages.STOP            := Add('STOP');
  SimbaImages.POWER           := Add('POWER');
  SimbaImages.NEW             := Add('NEW');

  SimbaImages.SAVE            := Add('SAVE');
  SimbaImages.SAVE_AS         := Add('SAVE_AS');
  SimbaImages.SAVE_ALL        := Add('SAVE_ALL');
  SimbaImages.COLOR_PICKER    := Add('PIPETTE');
  SimbaImages.TARGET_SELECTOR := Add('TARGET');
  SimbaImages.AREA_SELECTOR   := Add('ALIGN');
  SimbaImages.ERASER          := Add('ERASER');
  SimbaImages.PACKAGE         := Add('PACKAGE');
  SimbaImages.PACKAGE_UPDATES := Add('PACKAGE_UPDATES');
  SimbaImages.SETTINGS        := Add('SETTINGS');
  SimbaImages.COLORS          := Add('COLOR');
  SimbaImages.SHAPES          := Add('SHAPE');

  SimbaImages.COPY            := Add('COPY');
  SimbaImages.CUT             := Add('CUT');
  SimbaImages.PASTE           := Add('PASTE');
  SimbaImages.UNDO            := Add('UNDO');
  SimbaImages.REDO            := Add('REDO');
  SimbaImages.UPPERCASE       := Add('UPPERCASE');
  SimbaImages.LOWERCASE       := Add('LOWERCASE');
  SimbaImages.SELECT_ALL      := Add('SELECT_ALL');
  SimbaImages.SELECT_LINE     := Add('SELECT_LINE');
  SimbaImages.SELECT_WORD     := Add('SELECT_WORD');

  SimbaImages.FIND            := Add('SEARCH_FIND');
  SimbaImages.FIND_NEXT       := Add('FIND_NEXT');
  SimbaImages.FIND_PREV       := Add('FIND_PREVIOUS');
  SimbaImages.FIND_FILES      := Add('FIND_IN_FILES');
  SimbaImages.FIND_REPLACE    := Add('SEARCH_REPLACE');
  SimbaImages.GOTO_LINE       := Add('GOTO_LINE');

  SimbaImages.PROP      := Add('PROP');
  SimbaImages.METHOD    := Add('METHOD');
  SimbaImages.TYPE_DECL := Add('TYPE');
  SimbaImages.VARIABLE  := Add('VARIABLE');
  SimbaImages.ENUM      := Add('ENUM');

  SimbaImages.EYE       := Add('EYE');
  SimbaImages.WRITE_BUG := Add('BUG_WRITE');
  SimbaImages.GITHUB    := Add('MARK');
  SimbaImages.INFO      := Add('INFO');
  SimbaImages.SECTION   := Add('SECTION');
  SimbaImages.PEN       := Add('PEN');
  SimbaImages.WINDOW    := Add('WINDOW');
end;

initialization
  CreateSimbaImages();

end.

