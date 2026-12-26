{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.ide_analytics;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms;

implementation

uses
  simba.initializations, simba.httpclient, simba.threading;

procedure DoSendAnalytics;
begin
  try
    // Simple HTTP request - nothing extra is sent.
    // Only used for logging very basic (ide) launch count.
    Download(SIMBA_ANALYTICS_URL);
  except
  end;
end;

procedure SendAnalytics;
begin
  if Application.HasOption('noanalytics') or (SIMBA_COMMIT = '') then // SIMBA_COMMIT = '' is a local build. Don't log.
    Exit;

  RunInThread(@DoSendAnalytics, True); // its own thread, so closing Simba doesn't wait for the server
end;

initialization
  SimbaInitialization_Add(ESimbaInit.IDE_BEFORE_SHOW_BACKGROUND, @SendAnalytics, 'Analytics');

end.

