#include "AffineDrive_ode.h"
#include <math.h>
#include <string.h>

static int run(double inertia, double expected_rhs, double expected_speed)
{
    double p[RUMOCA_AFFINEDRIVE_P_LEN];
    memcpy(p, AffineDrive_default_p, sizeof(p));
    int inertia_slot = AffineDrive_p_slot("inertia");
    int torque_slot = AffineDrive_p_slot("torque");
    if (inertia_slot < 0 || torque_slot < 0 || p[inertia_slot] != 0.5) return 1;
    p[inertia_slot] = inertia;
    p[torque_slot] = 3.0;

    double y[RUMOCA_AFFINEDRIVE_Y_LEN] = {0};
    if (AffineDrive_init_params(p) || AffineDrive_init_state(p, y)) return 2;
    if (y[0] != 0.0) return 3;

    double rhs[RUMOCA_AFFINEDRIVE_DERIVATIVE_LEN] = {0};
    if (AffineDrive_derivative_rhs(0.0, y, p, rhs)) return 4;
    if (!(fabs(rhs[0] - expected_rhs) < 1e-12)) return 5;

    /* Advance the initialized state to 0.1 using an explicit midpoint step. */
    double midpoint[RUMOCA_AFFINEDRIVE_Y_LEN] = {y[0] + 0.05 * rhs[0]};
    if (AffineDrive_derivative_rhs(0.05, midpoint, p, rhs)) return 6;
    y[0] += 0.1 * rhs[0];
    if (!(fabs(y[0] - expected_speed) < 1e-12)) return 7;
    return AffineDrive_refresh_algebraics(0.1, y, p);
}

int main(void)
{
    int status = run(0.5, 2.0, 0.19333333333333333);
    return status ? status : run(1.0, 1.0, 0.09833333333333333);
}
