// SPDX-License-Identifier: Apache-2.0
#define _POSIX_C_SOURCE 200809L
#include <arkode/arkode_arkstep.h>
#include <nvector/nvector_serial.h>
#include <sunlinsol/sunlinsol_dense.h>
#include <sunmatrix/sunmatrix_dense.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "model.h"

static const double checkpoints[] = {0.001, 0.01, 0.1, 1, 5, 10};
static const long step_budget = 1000000;

static double seconds(void) {
    struct timespec time;
    if (clock_gettime(CLOCK_MONOTONIC, &time)) exit(2);
    return (double)time.tv_sec + 1e-9*(double)time.tv_nsec;
}

static void check(int status) {
    if (status < 0) {
        fprintf(stderr,"SUNDIALS status %d\n",status);
        exit(2);
    }
}

static int explicit_rhs(double t, N_Vector x, N_Vector f, void* context) {
    (void)context;
    NV_Ith_S(f,0) = -sin(t);
    NV_Ith_S(f,1) = NV_Ith_S(x,0) - cos(t) - NV_Ith_S(x,1);
    return 0;
}

static int implicit_rhs(double t, N_Vector x, N_Vector f, void* context) {
    (void)context;
    NV_Ith_S(f,0) = -1000*(NV_Ith_S(x,0)-cos(t));
    NV_Ith_S(f,1) = 0;
    return 0;
}

static int jacobian(double t, N_Vector x, N_Vector rate, SUNMatrix jac,
                    void* context, N_Vector tmp1, N_Vector tmp2, N_Vector tmp3) {
    (void)t; (void)x; (void)rate; (void)context; (void)tmp1; (void)tmp2; (void)tmp3;
    SUNMatZero(jac);
    SM_ELEMENT_D(jac,0,0) = -1000;
    return 0;
}

typedef struct {
    SUNContext context;
    N_Vector state;
    SUNMatrix matrix;
    SUNLinearSolver solver;
    void* integrator;
} Upstream;

static Upstream open_upstream(const char* explicit_table, const char* implicit_table,
                              double t, const double initial[2], double tolerance) {
    Upstream result = {0};
    check(SUNContext_Create(SUN_COMM_NULL, &result.context));
    result.state = N_VNew_Serial(2,result.context);
    if (!result.state) exit(2);
    memcpy(N_VGetArrayPointer(result.state),initial,2*sizeof(double));
    result.integrator = ARKStepCreate(explicit_rhs,implicit_rhs,t,result.state,result.context);
    result.matrix = SUNDenseMatrix(2,2,result.context);
    if (!result.integrator || !result.matrix) exit(2);
    result.solver = SUNLinSol_Dense(result.state,result.matrix,result.context);
    if (!result.solver) exit(2);
    check(ARKStepSetTableName(result.integrator,implicit_table,explicit_table));
    check(ARKodeSetLinearSolver(result.integrator,result.solver,result.matrix));
    check(ARKodeSetJacFn(result.integrator,jacobian));
    check(ARKodeSetLinear(result.integrator,0));
    check(ARKodeSStolerances(result.integrator,tolerance,tolerance));
    check(ARKodeSetMaxNumSteps(result.integrator,step_budget));
    return result;
}

static void close_upstream(Upstream* model) {
    ARKodeFree(&model->integrator);
    SUNLinSolFree(model->solver);
    SUNMatDestroy(model->matrix);
    N_VDestroy(model->state);
    SUNContext_Free(&model->context);
}

static void modelica_step(double method, double t, double h, double tolerance,
                          const double initial[2], double fixed, double result[6],
                          unsigned char* workspace) {
    const double* inputs[] = {&method,&t,&h,&tolerance,initial,&fixed};
    const int status = RUMOCA_ARK_STEP(inputs,result,NULL,workspace);
    if (status || !(result[2] > 0) || result[2] > h || !isfinite(result[0]) || !isfinite(result[1])) {
        fprintf(stderr,"Rumoca ARK step failed for method %.0f at t %.17g with h %.17g, status %d\n",method,t,h,status);
        exit(2);
    }
}

static double compare_fixed(int method, const char* e, const char* i) {
    _Alignas(16) unsigned char workspace[RMC_TYPED_WORKSPACE_BYTES ? RMC_TYPED_WORKSPACE_BYTES : 1] = {0};
    const double times[] = {0,0.037,0.25,0.51,2.4};
    const double sizes[] = {0.0001,0.0007,0.003,0.009,0.020};
    double gap = 0;
    for (unsigned j=0; j<sizeof(times)/sizeof(*times); ++j) {
        for (unsigned k=0; k<sizeof(sizes)/sizeof(*sizes); ++k) {
            const double x[] = {cos(times[j]) + 0.1*(1+j), 1.0 - 0.1*k};
            Upstream model = open_upstream(e,i,times[j],x,1e-12);
            double reached;
            check(ARKodeSetFixedStep(model.integrator,sizes[k]));
            check(ARKodeEvolve(model.integrator,times[j]+sizes[k],model.state,&reached,ARK_ONE_STEP));
            double result[6];
            modelica_step(method,times[j],sizes[k],1e-13,x,1,result,workspace);
            gap = fmax(gap,fmax(fabs(NV_Ith_S(model.state,0)-result[0]),
                               fabs(NV_Ith_S(model.state,1)-result[1])));
            if (getenv("RUMOCA_ARK_FIXED_TRACE"))
                printf("# %.17g %.17g %.17g %.17g %.17g %.17g\n",times[j],sizes[k],
                       x[0],x[1],result[0],result[1]);
            close_upstream(&model);
        }
    }
    return gap;
}

typedef struct { double elapsed, error; long int steps, failed, explicitCalls, implicitCalls, setups; } Solve;

static double max_error(double t, const double *x) {
    const double exact[] = {cos(t)+0.1*exp(-1000*t), exp(-t)*(1-0.1/999*expm1(-999*t))};
    return fmax(fabs(x[0]-exact[0]),fabs(x[1]-exact[1]));
}

static Solve rumoca(int method, double tolerance) {
    Solve result = {0};
    _Alignas(16) unsigned char workspace[RMC_TYPED_WORKSPACE_BYTES ? RMC_TYPED_WORKSPACE_BYTES : 1] = {0};
    double t = 0, h = 0.001, state[] = {1.1,1.0};
    const double start = seconds();
    for (size_t c = 0; c < sizeof(checkpoints)/sizeof(*checkpoints); ++c) {
        const double end = checkpoints[c];
        while (t < end && result.steps < step_budget) {
            const double limit = fmin(h,end-t);
            double trial[6];
            modelica_step(method,t,limit,tolerance,state,0,trial,workspace);
            memcpy(state,trial,sizeof(state));
            ++result.steps;
            t = trial[2] == end-t ? end : t+trial[2];
            h = trial[3];
        }
        if (t != end) {
            fprintf(stderr,"Rumoca ARK exceeded %ld accepted steps at t %.17g for method %d\n",
                    step_budget,t,method);
            exit(2);
        }
        result.error = fmax(result.error,max_error(end,state));
    }
    result.elapsed = seconds() - start;
    return result;
}

static Solve sundials(const char* e, const char* i, double tolerance) {
    Solve result = {0};
    const double initial[] = {1.1,1.0};
    Upstream model = open_upstream(e,i,0,initial,tolerance);
    check(ARKodeSetInitStep(model.integrator,0.001));
    const double start = seconds();
    for (size_t c = 0; c < sizeof(checkpoints)/sizeof(*checkpoints); ++c) {
        const double end = checkpoints[c];
        double reached;
        check(ARKodeSetStopTime(model.integrator,end));
        check(ARKodeEvolve(model.integrator,end,model.state,&reached,ARK_NORMAL));
        result.error = fmax(result.error,max_error(end,N_VGetArrayPointer(model.state)));
    }
    result.elapsed = seconds() - start;
    check(ARKodeGetNumSteps(model.integrator,&result.steps));
    check(ARKodeGetNumErrTestFails(model.integrator,&result.failed));
    check(ARKodeGetNumRhsEvals(model.integrator,0,&result.explicitCalls));
    check(ARKodeGetNumRhsEvals(model.integrator,1,&result.implicitCalls));
    check(ARKodeGetNumLinSolvSetups(model.integrator,&result.setups));
    close_upstream(&model);
    return result;
}

int main(int argc, char** argv) {
    if (argc != 6) return 2;
    const int method = atoi(argv[1]), repeats = atoi(argv[5]);
    const double tolerance = strtod(argv[4],NULL);
    if (method < 1 || repeats < 1 || !(tolerance > 0)) return 2;
    const double gap = compare_fixed(method,argv[2],argv[3]);
    if (!(gap <= 2e-11)) {
        fprintf(stderr,"Fixed-step disagreement for %s: %.17g\n",argv[2],gap);
        return 1;
    }
    double total_local = 0, total_reference = 0;
    Solve local = {0}, reference = {0};
    for (int j = 0; j < repeats; ++j) {
        if (j % 2 == 0) {
            local = rumoca(method,tolerance);
            reference = sundials(argv[2],argv[3],tolerance);
        } else {
            reference = sundials(argv[2],argv[3],tolerance);
            local = rumoca(method,tolerance);
        }
        total_local += local.elapsed;
        total_reference += reference.elapsed;
    }
    printf("{\"fixedGap\":%.17g,\"fixedCases\":25,\"tolerance\":%.17g,"
           "\"rumocaUs\":%.3f,\"sundialsUs\":%.3f,\"rumocaError\":%.17g,\"sundialsError\":%.17g,"
           "\"rumocaSteps\":%ld,\"sundialsSteps\":%ld,\"sundialsRejections\":%ld,"
           "\"sundialsExplicitCalls\":%ld,\"sundialsImplicitCalls\":%ld,\"sundialsSetups\":%ld}\n",
           gap,tolerance,total_local*1e6/repeats,total_reference*1e6/repeats,local.error,reference.error,
           local.steps,reference.steps,reference.failed,reference.explicitCalls,reference.implicitCalls,reference.setups);
    return 0;
}
