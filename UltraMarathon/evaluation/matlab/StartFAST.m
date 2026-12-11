% -----------------------------
% Function: Starts FAST v8.16 as plant model for the Summer Games loop,
% replacing SLOW. FAST runs as a separate process in a copy of the prepared
% model folder and calls FASTBridge.dll every FAST time step. Every dt the
% bridge exchanges measurements and commands with MATLAB via TCP on
% 127.0.0.1 (see StepFAST and FinishFAST).
% ------------
% Input:
% - ModelFolder     prepared model (PrepareFASTModel)
% - RunFolder       folder for this run (copy of ModelFolder)
% - dt              [s]     time step of the loop
% - y_0             initial measurements of SLOW, used for the generator
%                   torque before the first command (power at t = 0)
% - Parameter       struct of parameters (pitch actuator, generator efficiency)
% ------------
% Output:
% - FAST            struct with the connection to FAST and the measurements
%                   at t = 0 (FAST.y_0)
% ----------------------------------
function FAST = StartFAST(ModelFolder,RunFolder,dt,y_0,Parameter)

% run folder: copy of the prepared model, absolute path for Java
copyfile(ModelFolder,RunFolder);
Listing         = dir(RunFolder);
FAST.RunFolder  = Listing(1).folder;

% bridge input file with a free TCP port
Server          = java.net.ServerSocket(0);
Port            = Server.getLocalPort();
Server.close();
eta_el          = Parameter.Generator.eta_el;
fid             = fopen(fullfile(FAST.RunFolder,'FASTBridge.IN'),'w');
fprintf(fid,'%d\tPort [-]\n',Port);
fprintf(fid,'%.17g\tDT_Host [s]\n',dt);
fprintf(fid,'%.17g\tomega [rad/s]\n',Parameter.PitchActuator.omega);
fprintf(fid,'%.17g\txi [-]\n',Parameter.PitchActuator.xi);
fprintf(fid,'%.17g\ttheta_dot_max [rad/s]\n',Parameter.PitchActuator.theta_dot_max);
fprintf(fid,'%.17g\tGenEff [-]\n',eta_el);
fprintf(fid,'%.17g\tM_g_0 [Nm]\n',y_0(4)/(y_0(1)*eta_el));
fclose(fid);

% start FAST, screen output to FAST.log. FAST is stopped when the struct is
% cleared (e.g. after an error in the loop), since the bridge waits for
% MATLAB without timeout.
Builder         = java.lang.ProcessBuilder({fullfile(FAST.RunFolder,'FAST_Win32.exe'),'NRELOffshrBsline5MW_Onshore.fst'});
Builder.directory(java.io.File(FAST.RunFolder));
Builder.redirectErrorStream(true);
Builder.redirectOutput(java.io.File(fullfile(FAST.RunFolder,'FAST.log')));
Process         = Builder.start();
FAST.Process    = Process;
FAST.Cleanup    = onCleanup(@() Process.destroyForcibly());

% connect to the bridge, which listens after the initialization of FAST
while true
    try
        FAST.Socket = java.net.Socket();
        FAST.Socket.connect(java.net.InetSocketAddress('127.0.0.1',Port),1000);
        break
    catch
        if ~Process.isAlive()
            error('StartFAST: FAST stopped before the connection, see %s.',fullfile(FAST.RunFolder,'FAST.log'))
        end
        pause(0.1)
    end
end
FAST.In         = java.io.DataInputStream(FAST.Socket.getInputStream());
FAST.Out        = java.io.DataOutputStream(java.io.BufferedOutputStream(FAST.Socket.getOutputStream()));

% measurements at t = 0: receive [t, Omega_g, theta, x_T_ddot, P_el], keep it without t
Message         = zeros(1,5);
for i = 1:5
    Message(i)  = FAST.In.readDouble();
end
FAST.y_0        = Message(2:5);

end
