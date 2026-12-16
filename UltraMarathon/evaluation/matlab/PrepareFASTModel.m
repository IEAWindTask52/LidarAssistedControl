% -----------------------------
% Function: Prepares the FAST v8.16 model for the FAST-based evaluation of
% the Summer Games 2026 from the template in ../fast:
% - FAST:       simulation time and text output at the time step of the data
% - ElastoDyn:  initial conditions from SLOW, output of the tower base moment
% - ServoDyn:   FASTBridge.dll
% - InflowWind: uniform wind file from v_0 with power-law shear
% ------------
% Input:
% - ModelFolder     folder for the prepared model
% - time            [s]     time of the data (equidistant, starting at 0)
% - v_0             [m/s]   rotor effective wind speed (used as wind speed
%                           at the reference height RefHt = 90 m)
% - x_0             initial SLOW states [rotor speed [rad/s], tower top
%                   displacement [m], tower top speed [m/s], pitch angle
%                   [rad], pitch rate [rad/s]]
% - ShearExponent   [-]     power-law exponent of the vertical shear (0: no shear)
% ------------
% Output: none (files in ModelFolder)
% ----------------------------------
function PrepareFASTModel(ModelFolder,time,v_0,x_0,ShearExponent)

% template and bridge
MatlabFolder    = fileparts(mfilename('fullpath'));
copyfile(fullfile(MatlabFolder,'..','fast'),ModelFolder);
copyfile(fullfile(MatlabFolder,'..','bridge','FASTBridge.dll'),ModelFolder);
FST             = fullfile(ModelFolder,'NRELOffshrBsline5MW_Onshore.fst');
ED              = fullfile(ModelFolder,'NRELOffshrBsline5MW_Onshore_ElastoDyn.dat');
SD              = fullfile(ModelFolder,'NRELOffshrBsline5MW_Onshore_ServoDyn.dat');
IW              = fullfile(ModelFolder,'NRELOffshrBsline5MW_InflowWind.dat');

% FAST: simulation time, text output at the time step of the data
SetValue(FST,'TMax',        sprintf('%.10g',time(end)));
SetValue(FST,'DT_Out',      sprintf('%.10g',time(2)-time(1)));
SetValue(FST,'OutFileFmt',  '1');

% ElastoDyn: initial conditions from SLOW, tower base fore-aft moment for the cost
SetValue(ED,'BlPitch(1)',   sprintf('%.10g',rad2deg(x_0(4))));
SetValue(ED,'BlPitch(2)',   sprintf('%.10g',rad2deg(x_0(4))));
SetValue(ED,'BlPitch(3)',   sprintf('%.10g',rad2deg(x_0(4))));
SetValue(ED,'RotSpeed',     sprintf('%.10g',x_0(1)*30/pi));
SetValue(ED,'TTDspFA',      sprintf('%.10g',x_0(2)));
ReplaceInFile(ED,'(OutList[^\r\n]*)(\r?\n)','$1$2"TwrBsMyt"$2');

% ServoDyn: bridge to MATLAB/Python
SetValue(SD,'DLL_FileName', '"FASTBridge.dll"');
SetValue(SD,'DLL_InFile',   '"FASTBridge.IN"');
SetValue(SD,'TPitManS(1)',  sprintf('%.10g',time(end)+1));
SetValue(SD,'TPitManS(2)',  sprintf('%.10g',time(end)+1));
SetValue(SD,'TPitManS(3)',  sprintf('%.10g',time(end)+1));
SetValue(SD,'TimGenOf',     sprintf('%.10g',time(end)+1));

% InflowWind: uniform wind file (the first Filename is the one for WindType = 2)
SetValue(IW,'WindType',     '2');
SetValue(IW,'Filename',     '"Wind.wnd"');
fid             = fopen(fullfile(ModelFolder,'Wind.wnd'),'w');
% columns: time, wind speed, direction, vertical speed, horizontal shear,
% vertical shear (power-law exponent), linear vertical shear, gust speed
fprintf(fid,'%.4f %.6f 0 0 0 %.10g 0 0\n',[time(:),v_0(:),repmat(ShearExponent,numel(time),1)]');
fclose(fid);

end

%% replace the value in front of a label (first occurrence) in a FAST input file
function SetValue(FileName,Label,Value)
ReplaceInFile(FileName,['^(\s*)\S+(\s+',regexptranslate('escape',Label),'\s)'],['$1',Value,'$2']);
end

%% replace the first match of a regular expression in a text file
function ReplaceInFile(FileName,Pattern,Replacement)
Text            = regexprep(fileread(FileName),Pattern,Replacement,'once','lineanchors');
fid             = fopen(FileName,'w');
fprintf(fid,'%s',Text);
fclose(fid);
end
