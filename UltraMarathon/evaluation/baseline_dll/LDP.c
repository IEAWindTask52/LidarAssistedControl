/*
 * LDP: baseline lidar data processing DLL for the evaluation of the Summer
 * Games 2026 with FAST. Hand port of LDP_v3.m (same structure, one static
 * function per MATLAB subfunction) with the baseline parameters of
 * RunUltraMarathon.m. Interface: see LDP.h.
 *
 * Build (MinGW-w64 x86_64 GCC, 64-bit like MATLAB and Python; do not use
 * -ffast-math, it breaks the NaN handling):
 *   x86_64-w64-mingw32-gcc -shared -o LDP.dll LDP.c
 */

#include <math.h>
#include "LDP.h"

/* baseline parameters (RunUltraMarathon.m) */
#define NUMBER_OF_BEAMS     4           /* [-]      number of beams measuring at different directions */
#define ANGLE_TO_CENTERLINE 19.176      /* [deg]    angle around centerline */
#define FLAG_LPF            1           /* [0/1]    enable low-pass filter */
#define OMEGA_CUTOFF        0.13        /* [rad/s]  corner frequency (-3 dB) of the low-pass filter */
#define T_BUFFER            0.2         /* [s]      buffer time for filtered REWS signal */
#define INDEX_GATE          0           /* [-]      range gate (IndexGate = 1 in MATLAB, C counts from 0) */
#define N_BUFFER            400         /* [-]      size of the REWS buffer, max 20 s at 20 Hz */

#define PI                  3.14159265358979323846

/* subfunction WindFieldReconstruction of LDP_v3.m: REWS as mean of the valid
   u components of the last NUMBER_OF_BEAMS measurements, NaN if none is valid */
static double WindFieldReconstruction(double v_los, double isValid)
{
    static int      Initialized = 0;
    static double   u_est_Buffer[NUMBER_OF_BEAMS];
    double          u_est;
    double          Sum = 0.0;
    int             n   = 0;
    int             i;

    /* init u_est_Buffer */
    if (!Initialized) {
        for (i = 0; i < NUMBER_OF_BEAMS; i++)
            u_est_Buffer[i] = NAN;
        Initialized = 1;
    }

    /* estimate u component assuming perfect alignment */
    if (isValid != 0.0)
        u_est = v_los/cos(PI/180.0*ANGLE_TO_CENTERLINE);
    else
        u_est = NAN;

    /* update buffer for estimated u component (newest first) */
    for (i = NUMBER_OF_BEAMS-1; i > 0; i--)
        u_est_Buffer[i] = u_est_Buffer[i-1];
    u_est_Buffer[0] = u_est;

    /* calculate REWS from mean over all valid estimated u components */
    for (i = 0; i < NUMBER_OF_BEAMS; i++) {
        if (!isnan(u_est_Buffer[i])) {
            Sum += u_est_Buffer[i];
            n++;
        }
    }
    return (n > 0) ? Sum/n : NAN;
}

/* subfunction LPFilter of LDP_v3.m: first-order low-pass filter (Tustin) */
static double LPFilter(double InputSignal, double DT, double CornerFreq)
{
    static int      Initialized = 0;
    static double   OutputSignalLast;
    static double   InputSignalLast;
    double          a1, a0, b1, b0;
    double          OutputSignal;

    /* initialization */
    if (!Initialized) {
        OutputSignalLast    = InputSignal;
        InputSignalLast     = InputSignal;
        Initialized         = 1;
    }

    /* define coefficients */
    a1 = 2 + CornerFreq*DT;
    a0 = CornerFreq*DT - 2;
    b1 = CornerFreq*DT;
    b0 = CornerFreq*DT;

    /* filter */
    OutputSignal = 1.0/a1 * (-a0*OutputSignalLast + b1*InputSignal + b0*InputSignalLast);

    /* save signals for next time step */
    InputSignalLast     = InputSignal;
    OutputSignalLast    = OutputSignal;
    return OutputSignal;
}

/* subfunction Buffer of LDP_v3.m: REWS from the buffer entry at T_buffer
   (MATLAB index Idx, entry 1 is the current value) */
static double Buffer(double REWS, double DT, double T_buffer)
{
    static int      Initialized = 0;
    static double   REWS_f_Buffer[N_BUFFER];
    int             Idx;
    int             i;

    /* init REWS_f_Buffer */
    if (!Initialized) {
        for (i = 0; i < N_BUFFER; i++)
            REWS_f_Buffer[i] = REWS;
        Initialized = 1;
    }

    /* update buffer (newest first) */
    for (i = N_BUFFER-1; i > 0; i--)
        REWS_f_Buffer[i] = REWS_f_Buffer[i-1];
    REWS_f_Buffer[0] = REWS;

    /* index for entry at T_buffer, minimum 1, maximum N_BUFFER (MATLAB counting) */
    Idx = (int)floor(T_buffer/DT);
    if (Idx < 1)
        Idx = 1;
    if (Idx > N_BUFFER)
        Idx = N_BUFFER;

    /* get buffered and filtered REWS from buffer */
    return REWS_f_Buffer[Idx-1];
}

/* main function LDP_v3 of LDP_v3.m */
__declspec(dllexport) double LDP(const double *isValid, double beamID,
                                 const double *lineOfSightWindSpeed, double dt)
{
    static double   PreviousBeamID  = -1;   /* force wind field reconstruction on first call */
    static double   REWS            = 18;   /* only necessary if first lineOfSightWindSpeed is not valid */
    double          REWS_new;
    double          REWS_f;

    /* if there is a new measurement perform wind field reconstruction */
    if (beamID != PreviousBeamID) {
        REWS_new = WindFieldReconstruction(lineOfSightWindSpeed[INDEX_GATE], isValid[INDEX_GATE]);
        if (!isnan(REWS_new))   /* update only if not NaN */
            REWS = REWS_new;
        PreviousBeamID = beamID;
    }

    /* low-pass filter the REWS */
    if (FLAG_LPF)
        REWS_f = LPFilter(REWS, dt, OMEGA_CUTOFF);
    else
        REWS_f = REWS;

    /* get buffered and filtered REWS from buffer */
    return Buffer(REWS_f, dt, T_BUFFER);
}
