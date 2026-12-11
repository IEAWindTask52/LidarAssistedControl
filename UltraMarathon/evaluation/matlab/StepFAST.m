% -----------------------------
% Function: One time step of FAST in the Summer Games loop, replacing SLOW:
% sends the commands for [t, t+dt) to FASTBridge.dll and returns the
% measurements at t+dt.
% ------------
% Input:
% - FAST            struct from StartFAST
% - u_ThisStep      commands [pitch angle [rad], generator torque [Nm]]
% ------------
% Output:
% - y_NextStep      measurements [generator speed [rad/s], pitch angle [rad],
%                   tower top acceleration [m/s^2], electrical power [W]]
% ----------------------------------
function y_NextStep = StepFAST(FAST,u_ThisStep)

% send [Command = 1, theta_c, M_g_c] as one message
FAST.Out.writeDouble(1);
FAST.Out.writeDouble(u_ThisStep(1));
FAST.Out.writeDouble(u_ThisStep(2));
FAST.Out.flush();

% receive [t, Omega_g, theta, x_T_ddot, P_el] and return it without t
Message         = zeros(1,5);
for i = 1:5
    Message(i)  = FAST.In.readDouble();
end
y_NextStep      = Message(2:5);

end
