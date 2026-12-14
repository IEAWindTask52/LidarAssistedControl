/*
 * Controller: baseline controller DLL for the evaluation of the Summer Games
 * 2026 with FAST. Hand port of the simple feedforward controller of
 * RunUltraMarathon.m and of FBController.m (same structure) with the
 * parameters of NREL5MWDefaultParameter_FBNREL.m. The parameters are written
 * with the same order of operations as in MATLAB (deg2rad(x) = (pi/180)*x,
 * rpm2radPs(u) = u*2*pi/60), so that they are bit-identical.
 * Interface: see Controller.h.
 *
 * Build (MinGW-w64 x86_64 GCC, 64-bit like MATLAB and Python; do not use
 * -ffast-math, it changes the floating-point results):
 *   x86_64-w64-mingw32-gcc -shared -o Controller.dll Controller.c
 */

#include <math.h>
#include "Controller.h"

#define PI                      3.14159265358979323846

/* feedforward parameter (RunUltraMarathon.m) */
#define GRADIENT_STATIC_PITCH   ((PI/180)*1)                /* [rad/(m/s)]      gradient in static pitch curve, deg2rad(1) */

/* feedback controller parameters (NREL5MWDefaultParameter_FBNREL.m) */
#define THETA_K                 ((PI/180)*6.302336)         /* [rad]            gain-correction angle, deg2rad(6.302336) */
#define KP                      0.01882681                  /* [rad/(rad/s)]    proportional gain */
#define TI                      (0.01882681/0.008068634)    /* [s]              integral time */
#define OMEGA_G_RATED           ((12.1*97)*2*PI/60)         /* [rad/s]          rated generator speed, rpm2radPs(12.1*97) */
#define THETA_MAX               ((PI/180)*90)               /* [rad]            maximum pitch angle, deg2rad(90) */
#define THETA_MIN               ((PI/180)*0)                /* [rad]            minimum pitch angle, deg2rad(0) */
#define M_G_RATED               43093.55                    /* [Nm]             rated generator torque */
#define F_CUTOFF                0.25                        /* [Hz]             cut-off frequency of the generator speed filter */

/* FBController.m: low-pass filter of the generator speed, gain-scheduled PI
   pitch controller with anti-windup and feedforward input, constant-power
   torque controller */
static void FBController(const double *y, double theta_dot_FF, double dt, double *u)
{
    static int      Initialized = 0;
    static double   Omega_g_f;
    static double   integrator;
    double          Omega_g, theta;
    double          alpha, e, g, integrator_dot, theta_c_unc, theta_c, M_g_c;

    /* measurements */
    Omega_g         = y[0];                                 /* generator speed */
    theta           = y[1];                                 /* blade pitch angle */

    /* persistent variables */
    if (!Initialized) {
        Omega_g_f   = Omega_g;
        integrator  = theta;
        Initialized = 1;
    }

    /* low pass filter */
    alpha           = exp(-2*PI*dt*F_CUTOFF);               /* low-pass filter coefficient, equation (7-2) */
    Omega_g_f       = (1-alpha)*Omega_g+alpha*Omega_g_f;    /* filtered generator speed, equation (7-1) */

    /* pitch controller */
    e               = Omega_g_f-OMEGA_G_RATED;              /* speed error */
    g               = 1/(1+theta/THETA_K);                  /* gain-correction factor, equation (7-20) */
    integrator_dot  = g*KP*e/TI + theta_dot_FF;             /* integrator input */
    integrator      = integrator + dt*integrator_dot;       /* integrator output */
    integrator      = fmax(integrator,0);                   /* anti-windup */
    theta_c_unc     = g*KP*e + integrator;                  /* unconstrained commanded pitch */
    theta_c         = fmax(fmin(theta_c_unc,THETA_MAX),THETA_MIN);  /* constrained commanded pitch */

    /* torque controller */
    M_g_c           = M_G_RATED*OMEGA_G_RATED/Omega_g_f;    /* for constant power */

    /* final controller outputs */
    u[0]            = theta_c;
    u[1]            = M_g_c;
}

/* combined feedforward-feedback controller (block between >>> and <<< of RunUltraMarathon.m) */
__declspec(dllexport) void Controller(const double *y, double v_0L, double dt, double *u)
{
    static int      Initialized = 0;
    static double   v_0L_Last;                              /* v_0L of the previous time step */
    double          WindAcceleration;
    double          theta_dot_FF;

    /* in the first time step the previous v_0L is the current one (v_0L(max(i_t-1,1))) */
    if (!Initialized) {
        v_0L_Last   = v_0L;
        Initialized = 1;
    }

    /* simple collective pitch feedforward controller */
    WindAcceleration    = (v_0L-v_0L_Last)/dt;
    theta_dot_FF        = WindAcceleration*GRADIENT_STATIC_PITCH;
    v_0L_Last           = v_0L;

    /* combined feedback-feedforward controller */
    FBController(y, theta_dot_FF, dt, u);
}
