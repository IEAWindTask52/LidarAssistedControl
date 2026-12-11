/*
 * FASTBridge: Bladed-style controller DLL for FAST v8.16 (32-bit) that
 * replaces SLOW in the Summer Games loop. FAST calls DISCON every FAST time
 * step h. Every DT_Host, which must be an integer multiple of h, the bridge
 * sends the measurements to the host (the MATLAB or Python process running
 * the Summer Games loop) via TCP on 127.0.0.1 and waits for the commands,
 * which are held until the next exchange. The pitch command passes through
 * the pitch actuator of SLOW, integrated in every FAST time step.
 *
 * Messages (float64, network byte order):
 *   bridge -> host: [t, Omega_g, theta, x_T_ddot, P_el]
 *     t        [s]       time
 *     Omega_g  [rad/s]   generator speed
 *     theta    [rad]     blade pitch angle
 *     x_T_ddot [m/s^2]   tower top fore-aft acceleration
 *     P_el     [W]       electrical power
 *   host -> bridge: [Command, theta_c, M_g_c]
 *     Command  [-]       1: new commands, 2: host finished (hold the commands)
 *     theta_c  [rad]     pitch angle command
 *     M_g_c    [Nm]      generator torque command
 *
 * Build (MinGW-w64 i686 GCC, 32-bit like FAST_Win32.exe):
 *   i686-w64-mingw32-gcc -shared -o FASTBridge.dll FASTBridge.c -lws2_32
 */

#include <winsock2.h>
#include <stdio.h>
#include <string.h>
#include <math.h>

#define N_TO_HOST       5       /* values per message to the host */
#define N_FROM_HOST     3       /* values per message from the host */
#define N_CONFIG        7       /* values in the input file */

/* configuration from the input file */
static double Port;             /* [-]      TCP port on 127.0.0.1 */
static double DT_Host;          /* [s]      exchange interval with the host */
static double omega;            /* [rad/s]  undamped natural frequency of the pitch actuator */
static double xi;               /* [-]      damping factor of the pitch actuator */
static double theta_dot_max;    /* [rad/s]  pitch rate limit */
static double GenEff;           /* [-]      generator efficiency */
static double M_g_0;            /* [Nm]     generator torque before the first command */

/* state */
static int    Initialized  = 0;
static int    HostFinished = 0;
static SOCKET HostSocket   = INVALID_SOCKET;
static long   iStep;            /* [-]      FAST time steps since t = 0 */
static long   nSub;             /* [-]      FAST time steps per exchange */
static double h;                /* [s]      FAST time step */
static double theta;            /* [rad]    pitch angle (actuator state) */
static double theta_dot;        /* [rad/s]  pitch rate (actuator state) */
static double theta_c;          /* [rad]    pitch command from the host */
static double M_g_c;            /* [Nm]     generator torque command from the host */

/* ------------------------------------------------------------------------- */
/* input file                                                                */
/* ------------------------------------------------------------------------- */

/* read the N_CONFIG values in the order of the variables above, one value per
 * line, each followed by a description */
static void ReadConfig(const char *FileName)
{
    double *Values[N_CONFIG] = {&Port, &DT_Host, &omega, &xi, &theta_dot_max, &GenEff, &M_g_0};
    FILE   *fid = fopen(FileName, "r");
    int     i;

    for (i = 0; i < N_CONFIG; i++) {
        fscanf(fid, "%lf%*[^\n]", Values[i]);  /* value, then skip the rest of the line */
    }
    fclose(fid);
}

/* ------------------------------------------------------------------------- */
/* TCP connection to the host                                                */
/* ------------------------------------------------------------------------- */

/* listen on 127.0.0.1:Port and wait for the connection of the host */
static void OpenConnection(void)
{
    WSADATA            WsaData;
    SOCKET             ListenSocket;
    struct sockaddr_in Address;
    int                NoDelay = 1;

    WSAStartup(MAKEWORD(2, 2), &WsaData);
    ListenSocket = socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
    memset(&Address, 0, sizeof(Address));
    Address.sin_family      = AF_INET;
    Address.sin_port        = htons((unsigned short)Port);
    Address.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    bind(ListenSocket, (struct sockaddr *)&Address, sizeof(Address));
    listen(ListenSocket, 1);
    HostSocket = accept(ListenSocket, NULL, NULL);
    closesocket(ListenSocket);

    /* send each message immediately instead of collecting small messages */
    setsockopt(HostSocket, IPPROTO_TCP, TCP_NODELAY, (const char *)&NoDelay, sizeof(NoDelay));
}

/* reverse the byte order of one float64 (little-endian <-> network byte order) */
static void SwapBytes(const unsigned char *In, unsigned char *Out)
{
    int i;
    for (i = 0; i < 8; i++) Out[i] = In[7 - i];
}

/* send N_TO_HOST values to the host and wait for N_FROM_HOST values,
 * returns -1 if the connection to the host is lost */
static int Exchange(const double *ToHost, double *FromHost)
{
    unsigned char SendBuffer[N_TO_HOST * 8];
    unsigned char RecvBuffer[N_FROM_HOST * 8];
    int           nRecv = 0;
    int           n, i;

    for (i = 0; i < N_TO_HOST; i++) {
        SwapBytes((const unsigned char *)&ToHost[i], &SendBuffer[8 * i]);
    }
    send(HostSocket, (const char *)SendBuffer, sizeof(SendBuffer), 0);

    /* recv may return only a part of the message */
    while (nRecv < (int)sizeof(RecvBuffer)) {
        n = recv(HostSocket, (char *)RecvBuffer + nRecv, (int)sizeof(RecvBuffer) - nRecv, 0);
        if (n <= 0) return -1;
        nRecv += n;
    }
    for (i = 0; i < N_FROM_HOST; i++) {
        SwapBytes(&RecvBuffer[8 * i], (unsigned char *)&FromHost[i]);
    }
    return 0;
}

/* ------------------------------------------------------------------------- */
/* pitch actuator                                                            */
/* ------------------------------------------------------------------------- */

/* pitch actuator of SLOW (state_eqs in SLOW.m), x = [theta, theta_dot] */
static void ActuatorODE(const double *x, double *dx)
{
    dx[0] = fmin(fmax(x[1], -theta_dot_max), theta_dot_max);
    dx[1] = omega * omega * (theta_c - x[0]) - 2.0 * xi * omega * x[1];
}

/* one RK4 step of length h with the held pitch command theta_c */
static void ActuatorStep(void)
{
    double x[2] = {theta, theta_dot};
    double xk[2], k1[2], k2[2], k3[2], k4[2];
    int    i;

    ActuatorODE(x, k1);
    for (i = 0; i < 2; i++) xk[i] = x[i] + 0.5 * h * k1[i];
    ActuatorODE(xk, k2);
    for (i = 0; i < 2; i++) xk[i] = x[i] + 0.5 * h * k2[i];
    ActuatorODE(xk, k3);
    for (i = 0; i < 2; i++) xk[i] = x[i] + h * k3[i];
    ActuatorODE(xk, k4);
    theta     = x[0] + h / 6.0 * (k1[0] + 2.0 * k2[0] + 2.0 * k3[0] + k4[0]);
    theta_dot = x[1] + h / 6.0 * (k1[1] + 2.0 * k2[1] + 2.0 * k3[1] + k4[1]);
}

/* ------------------------------------------------------------------------- */
/* DISCON, called by FAST every FAST time step                               */
/* avrSWAP is 0-based: record r is avrSWAP[r - 1]                            */
/* ------------------------------------------------------------------------- */

__declspec(dllexport) void __cdecl DISCON(float *avrSWAP, int *aviFAIL, const char *accINFILE,
                                          char *avcOUTNAME, char *avcMSG)
{
    double ToHost[N_TO_HOST];
    double FromHost[N_FROM_HOST];

    *aviFAIL = 0;

    /* final call (record 1 = -1): nothing to do */
    if (avrSWAP[0] == -1.0f) return;

    if (!Initialized) {
        /* first call (t = 0): configuration, initial states, connection */
        ReadConfig(accINFILE);
        nSub      = lround(DT_Host / avrSWAP[2]);  /* record 3: communication interval = FAST time step [s] */
        h         = DT_Host / nSub;                /* exact value instead of the single precision record */
        iStep     = 0;
        theta     = avrSWAP[3];                    /* record 4: initial blade 1 pitch angle [rad] */
        theta_dot = 0.0;
        theta_c   = theta;
        M_g_c     = M_g_0;
        OpenConnection();
        Initialized = 1;
    } else {
        /* every further call: advance the actuator by one FAST time step */
        iStep++;
        ActuatorStep();
    }

    /* every nSub FAST time steps: send the measurements, receive the commands */
    if (!HostFinished && iStep % nSub == 0) {
        ToHost[0] = iStep * h;                        /* time [s] */
        ToHost[1] = avrSWAP[19];                      /* record 20: generator speed [rad/s] */
        ToHost[2] = avrSWAP[3];                       /* record 4: blade 1 pitch angle [rad] */
        ToHost[3] = avrSWAP[52];                      /* record 53: tower top fore-aft acceleration [m/s^2] */
        ToHost[4] = M_g_c * avrSWAP[19] * GenEff;     /* electrical power [W], torque held since the last exchange */
        if (Exchange(ToHost, FromHost) != 0) {
            strcpy(avcMSG, "FASTBridge: connection to host lost");
            *aviFAIL = -1;
            return;
        }
        if (FromHost[0] == 2.0) {
            HostFinished = 1;
        } else {
            theta_c = FromHost[1];
            M_g_c   = FromHost[2];
        }
    }

    /* outputs to FAST */
    avrSWAP[34] = 1.0f;             /* record 35: generator contactor on */
    avrSWAP[44] = (float)theta;     /* record 45: collective pitch angle demand [rad] */
    avrSWAP[46] = (float)M_g_c;     /* record 47: generator torque demand [Nm] */
}
