program Demo;

uses
  Forms,
  uDemoForm in 'uDemoForm.pas',
  PasLibVlcCrossfadePlayer in 'PasLibVlcCrossfadePlayer.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.Title := 'PasLibVlc Crossfade Player Demo';
  Application.CreateForm(TDemoForm, DemoForm);
  Application.Run;
end.
