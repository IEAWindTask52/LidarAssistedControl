% Runs the "Ultra Marathon" for the LAC Summer Games 2026:
% Purpose:
% We want to learn how Lidar Assisted Control (LAC) can be applied to real 
% world data. The data has been collected on April 5, 2026 on a turbine
% with 126 m rotor diameter and a 4-beam-pulsed lidar system.
% Details see instructions: https://doi.org/10.5281/zenodo.21728615.
% Evaluation version: the wind turbine is simulated with FAST v8.16
% (FAST_Win32.exe with FASTBridge.dll) instead of SLOW.
% DLL version: lidar data processing and controller of the team from DLLs
% (interface: ../baseline_dll/LDP.h, ../baseline_dll/Controller.h).

%% add paths and load data

clearvars;
close all;
clc;
addpath '../../matlab/functions' '../../data'
load('DataSummerGames2026.mat','time','lineOfSightWindSpeed','isValid','beamID','v_0')

%% simulation parameter (should not be changed)

Parameter   = NREL5MWDefaultParameter_SLOW;             % turbine parameters
Parameter   = NREL5MWDefaultParameter_FBNREL(Parameter); % controller parameters (feedback only reference)
x_0         = [rpm2radPs(12.1),0.2,0,deg2rad(13),0];    % initial values for states x = [rotor speed, tower top displacement, tower top speed, pitch angle, pitch rate]
y_0         = [rpm2radPs(12.1)*97,deg2rad(13),0,5e6];   % initial values for measurements y = [generator speed, pitch angle, tower top acceleration, electrical power]
dt          = time(2)-time(1);                          % [s]           time step size
n_t         = length(time);                             % [-]           number of time steps
m           = 4;                                        % [-]           Woehler Exponent for steel
N_REF       = 2e6/(20*8760)*12;                         % [-]           fraction of 2e6 in 20 years for 12 h
IdxEval     = time >= 100;                              % [-]           evaluated time steps (start-up transient of FAST excluded)
ShearExponent = 0.2;                                    % [-]           power-law exponent of the vertical wind shear in FAST

%% team DLLs (please add here the DLLs and headers of the team): as example, the baseline DLLs with the simple LDP and feedforward controller

LDPDLL                  = fullfile(pwd,'..','baseline_dll','LDP.dll');          % [-]   DLL of the lidar data processing
LDPHeader               = fullfile(pwd,'..','baseline_dll','LDP.h');            % [-]   header of the lidar data processing
ControllerDLL           = fullfile(pwd,'..','baseline_dll','Controller.dll');   % [-]   DLL of the controller
ControllerHeader        = fullfile(pwd,'..','baseline_dll','Controller.h');     % [-]   header of the controller
if libisloaded('TeamLDP'),        unloadlibrary('TeamLDP'),        end         % load freshly: clean internal states
if libisloaded('TeamController'), unloadlibrary('TeamController'), end
loadlibrary(LDPDLL,LDPHeader,'alias','TeamLDP');
loadlibrary(ControllerDLL,ControllerHeader,'alias','TeamController');

%% simulation feedback only (should not be changed)

% prepare FAST model (used for feedback only and lidar-assisted)
PrepareFASTModel('SimulationResults_FASTModel',time,v_0,x_0,ShearExponent);

% allocation and initialization
y_FB        = NaN(n_t,4);
u_FB        = NaN(n_t,2);
FAST        = StartFAST('SimulationResults_FASTModel','SimulationResults_FAST_FB',dt,y_0,NREL5MWDefaultParameter_SLOW);
y_FB(1,:)   = FAST.y_0; % init measurements from FAST
clear FBController % clear persistent variables

% loop over time
for i_t=1:n_t-1
    
    % calculate feedback controller
    y_ThisStep              = y_FB(i_t,:);
    u_ThisStep              = FBController(y_ThisStep,0,dt,Parameter);

    % simulate wind turbine
    y_NextStep              = StepFAST(FAST,u_ThisStep);

    % store simulation results
    u_FB(i_t,:)             = u_ThisStep;
    y_FB(i_t+1,:)           = y_NextStep;

end

% calculate overspeed, energy, loads, power quality and pitch travel
MaxSpeed_FB     = max(y_FB(IdxEval,1));
Energy_FB       = sum(y_FB(IdxEval,4))*dt;
PowerStd_FB     = std(y_FB(IdxEval,4));
M_yT_FB         = FinishFAST(FAST);
c               = rainflow(M_yT_FB(IdxEval));
TowerDEL_FB     = (sum(c(:,2).^m.*c(:,1))/N_REF).^(1/m);
PitchTravel_FB  = sum(abs(diff(y_FB(IdxEval,2))));

%% simulation lidar-assisted: only adjust the DLL calls between >>> <<< if the team states other inputs!

% allocation and initialization
y_LA        = NaN(n_t,4);
u_LA        = NaN(n_t,2);
v_0L        = NaN(n_t,1);
uPtr        = libpointer('doublePtr',zeros(1,2)); % output of the controller DLL
FAST        = StartFAST('SimulationResults_FASTModel','SimulationResults_FAST_LA',dt,y_0,NREL5MWDefaultParameter_SLOW);
y_LA(1,:)   = FAST.y_0; % init measurements from FAST

% loop over time
for i_t=1:n_t-1

    % >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    % First discipline (Preview Quality): Provide v_0L(i_t)  only based on current (i_t) or past lidar signals: isValid, beamID, lineOfSightWindSpeed
    % Second discipline (Load Reduction): Provide u_ThisStep only based on current (i_t) or past lidar signals and turbine signals from y_ThisStep

    % lidar data processing (DLL of the team, baseline interface: LDP.h)
    v_0L(i_t)               = calllib('TeamLDP','LDP',double(isValid(i_t,:)),beamID(i_t),lineOfSightWindSpeed(i_t,:),dt);

    % controller (DLL of the team, baseline interface: Controller.h)
    y_ThisStep              = y_LA(i_t,:);
    calllib('TeamController','Controller',y_ThisStep,v_0L(i_t),dt,uPtr);
    u_ThisStep              = uPtr.Value;
    % <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

    % simulate wind turbine
    y_NextStep              = StepFAST(FAST,u_ThisStep);

    % store simulation results
    u_LA(i_t,:)             = u_ThisStep;
    y_LA(i_t+1,:)           = y_NextStep;    

end
unloadlibrary('TeamLDP');           % release the DLL files
unloadlibrary('TeamController');

% calculate overspeed, energy, loads, power quality and pitch travel
MaxSpeed_LA     = max(y_LA(IdxEval,1));
Energy_LA       = sum(y_LA(IdxEval,4))*dt;
PowerStd_LA     = std(y_LA(IdxEval,4));
M_yT_LA         = FinishFAST(FAST);
c               = rainflow(M_yT_LA(IdxEval));
TowerDEL_LA     = (sum(c(:,2).^m.*c(:,1))/N_REF).^(1/m);
PitchTravel_LA  = sum(abs(diff(y_LA(IdxEval,2))));

%% plot simulation results

IdxPlot     = time<=600;

figure

subplot(511)
hold on; grid on; box on
plot(time(IdxPlot),v_0(IdxPlot))
plot(time(IdxPlot),v_0L(IdxPlot))
ylabel('[m/s]');
legend('rotor','lidar','Location','best')

subplot(512)
hold on; grid on; box on
plot(time(IdxPlot),rad2deg(u_FB(IdxPlot,1)))
plot(time(IdxPlot),rad2deg(u_LA(IdxPlot,1)))
ylabel({'pitch angle'; '[deg]'});
legend('FB','LA','Location','best')

subplot(513)
hold on; grid on; box on
plot(time(IdxPlot),u_FB(IdxPlot,2)/1e3)
plot(time(IdxPlot),u_LA(IdxPlot,2)/1e3)
ylabel({'generator torque';'[kNm]'});

subplot(514)
hold on; grid on; box on
plot(time(IdxPlot),radPs2rpm(y_FB(IdxPlot,1)/Parameter.Turbine.r_GB))
plot(time(IdxPlot),radPs2rpm(y_LA(IdxPlot,1)/Parameter.Turbine.r_GB))
ylabel({'rotor speed';'[rpm]'});

subplot(515)
hold on; grid on; box on
plot(time(IdxPlot),M_yT_FB(IdxPlot)/1e6)
plot(time(IdxPlot),M_yT_LA(IdxPlot)/1e6)
ylabel({'tower bending moment';'[MNm]'});
xlabel('time [s]')

linkaxes(findobj(gcf, 'Type', 'Axes'),'x');

%% estimate coherence and SDES (should not be changed) 

n_FFT           	    = 2^11; 
[gamma_Sq_est,f_est]    = mscohere(v_0(1:n_t-1)-mean(v_0(1:n_t-1)),v_0L(1:n_t-1)-mean(v_0L(1:n_t-1)),hamming(n_FFT),[],n_FFT,1/dt);
k_est                   = 2*pi*f_est./mean(v_0);

figure
hold on;grid on;box on
plot([1e-3 1],[1 1]*0.5)
plot(k_est,gamma_Sq_est,'-')
set(gca,'xScale','log')
xlabel('wave number [rad/m]')
ylabel('Coherence [-]')
xlim([1e-3 1])
ylim([0 1])

Idx         = (1:find(diff(gamma_Sq_est)>0,1,'first'));     % find monotonic descending values
if min(gamma_Sq_est(Idx)) <= 0.5 && max(gamma_Sq_est(Idx)) > 0.5
    MCB     = interp1(gamma_Sq_est(Idx),k_est(Idx),0.5);    % measurement coherence bandwidth
    SDES    = 2*pi/MCB/126;    
    fprintf('Smallest Detectable Eddy Size is estimated as %#.4g D.\n',SDES)
else
    fprintf('Smallest Detectable Eddy Size cannot be estimated since the monotonic descending values in the coherence do not cross 0.5.\n')
end

%% evaluate simulation results (should not be changed)

Cost            = TowerDEL_LA/TowerDEL_FB;
EnergyOK        = Energy_FB - Energy_LA <= 1 * 60*60*1e3;   % energy loss over 12h up to 1kWh acceptable
MaxSpeedOK      = MaxSpeed_LA <= MaxSpeed_FB;               % same or less overspeed
PowerStdOK      = PowerStd_LA <= PowerStd_FB;               % same or better power quality
PitchTravelOK   = PitchTravel_LA <= PitchTravel_FB;         % same or less pitch actuator duty

if EnergyOK && MaxSpeedOK && PowerStdOK && PitchTravelOK
    fprintf('Constraints OK. Cost for Summer Games 2026 is %#.4g %%.\n',Cost*100)
elseif ~EnergyOK 
    fprintf('Energy too low. Cost for Summer Games 2026 is %#.4g %%.\n',Cost*100)
elseif ~MaxSpeedOK 
    fprintf('Maximum rotor speed too high. Cost for Summer Games 2026 is %#.4g %%.\n',Cost*100)    
elseif ~PowerStdOK
    fprintf('Power standard deviation too high. Cost for Summer Games 2026 is %#.4g %%.\n',Cost*100)
elseif ~PitchTravelOK
    fprintf('Pitch travel too high. Cost for Summer Games 2026 is %#.4g %%.\n',Cost*100)
end