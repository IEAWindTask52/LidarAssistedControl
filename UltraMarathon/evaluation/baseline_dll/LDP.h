/*
 * LDP: interface of the lidar data processing DLL for the evaluation of the
 * Summer Games 2026 with FAST (baseline version, same inputs as LDP_v3.m for
 * all range gates). Teams may use other inputs if they state them in their
 * own header delivered with the DLL.
 *
 * Called once per time step dt, before Controller. Internal states (filters,
 * buffers) are kept in static variables; the DLL is loaded freshly for each
 * simulation. Requirements: 64-bit Windows DLL with a C interface and without
 * runtime dependencies (e.g. no MATLAB Runtime).
 *
 * Returns v_0L [m/s]: estimate of the rotor-effective wind speed.
 */

#ifndef LDP_H
#define LDP_H

#ifdef __cplusplus
extern "C" {    /* C names also when compiled as C++ */
#endif

double LDP(const double *isValid,               /* [-]      validity of each range gate (0 or 1), 10 values */
           double beamID,                       /* [-]      active beam (1 to 4) */
           const double *lineOfSightWindSpeed,  /* [m/s]    line-of-sight wind speed of each range gate, 10 values */
           double dt);                          /* [s]      time step size */

#ifdef __cplusplus
}
#endif

#endif
