/*
 * Controller: interface of the controller DLL for the evaluation of the
 * Summer Games 2026 with FAST (baseline version: feedforward from v_0L and
 * FBController.m). Teams may use other inputs if they state them in their own
 * header delivered with the DLL.
 *
 * Called once per time step dt, after LDP. Internal states (filters,
 * integrators, previous values) are kept in static variables; the DLL is
 * loaded freshly for each simulation. Requirements: 64-bit Windows DLL with a
 * C interface and without runtime dependencies (e.g. no MATLAB Runtime).
 */

#ifndef CONTROLLER_H
#define CONTROLLER_H

#ifdef __cplusplus
extern "C" {    /* C names also when compiled as C++ */
#endif

void Controller(const double *y,    /* [-]      measurements, 4 values: Omega_g [rad/s], theta [rad], x_T_ddot [m/s^2], P_el [W] */
                double v_0L,        /* [m/s]    output of LDP in this time step */
                double dt,          /* [s]      time step size */
                double *u);         /* output   commands, 2 values: theta_c [rad], M_g_c [Nm] */

#ifdef __cplusplus
}
#endif

#endif
