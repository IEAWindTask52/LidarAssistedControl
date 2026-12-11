% -----------------------------
% Function: Ends the FAST simulation: releases FASTBridge.dll, which holds
% the last commands until TMax, waits until FAST has ended and reads the
% tower base moment from the FAST output file.
% ------------
% Input:
% - FAST            struct from StartFAST
% ------------
% Output:
% - M_yT            [Nm]    tower base fore-aft moment at t = 0:dt:TMax
% ----------------------------------
function M_yT = FinishFAST(FAST)

% send [Command = 2, 0, 0]
FAST.Out.writeDouble(2);
FAST.Out.writeDouble(0);
FAST.Out.writeDouble(0);
FAST.Out.flush();

% wait until FAST has ended, read TwrBsMyt [kNm] from the text output
FAST.Process.waitFor();
FAST.Socket.close();
Data            = readmatrix(fullfile(FAST.RunFolder,'NRELOffshrBsline5MW_Onshore.out'),'FileType','text','NumHeaderLines',8);
M_yT            = Data(:,2)*1e3;

end
