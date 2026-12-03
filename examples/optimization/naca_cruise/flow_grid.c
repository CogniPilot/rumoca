// SPDX-License-Identifier: Apache-2.0
// Storage and iteration for two Modelica-generated scalar kernels.
#include "FlowCell_ode.c"
#include "SectionMask_ode.c"
#include <math.h>
enum { NX=112, NY=42, N=NX*NY };
static double field[2][N][3], damping[N];
static int active;
int width(void) { return NX; }
int height(void) { return NY; }
double *values(void) { return field[active][0]; }
void configure(double m,double p,double t,double degrees,int cold) {
    double args[RUMOCA_SECTIONMASK_P_LEN]={0}, dummy[]={0};
    args[SectionMask_p_slot("camber")]=m;
    args[SectionMask_p_slot("position")]=p;
    args[SectionMask_p_slot("thickness")]=t;
    args[SectionMask_p_slot("angle")]=degrees*0.017453292519943295;
    for(int j=0;j<NY;j++) for(int i=0;i<NX;i++){
        int k=j*NX+i;
        args[SectionMask_p_slot("x")]=(i+0.5)*4.0/NX-1;
        args[SectionMask_p_slot("y")]=(j+0.5)*4.0/NX-0.75;
        SectionMask_derivative_rhs(0,dummy,args,&damping[k]);
        if(cold) {field[active][k][0]=1;field[active][k][1]=field[active][k][2]=0;}
    }
}
double advance(int steps) {
    const int slots[5][3]={
        {FlowCell_p_slot("uw"),FlowCell_p_slot("vw"),FlowCell_p_slot("qw")},
        {FlowCell_p_slot("ue"),FlowCell_p_slot("ve"),FlowCell_p_slot("qe")},
        {FlowCell_p_slot("us"),FlowCell_p_slot("vs"),FlowCell_p_slot("qs")},
        {FlowCell_p_slot("un"),FlowCell_p_slot("vn"),FlowCell_p_slot("qn")},
        {FlowCell_p_slot("interiorU"),FlowCell_p_slot("interiorV"),FlowCell_p_slot("interiorQ")}};
    const int order[3]={FlowCell_y_slot("u"),FlowCell_y_slot("v"),FlowCell_y_slot("q")};
    double peak=0;
    for(int n=0;n<steps;n++){
        double (*f)[3]=field[active],(*next)[3]=field[1-active];
        peak=0;
        for(int j=0;j<NY;j++) for(int i=0;i<NX;i++){
            int k=j*NX+i,inner=i==0?k+1:i==NX-1?k-1:j==0?k+NX:k-NX;
            int boundary=i==0||i==NX-1||j==0||j==NY-1;
            int neighbors[5]={i?k-1:k,i<NX-1?k+1:k,j?k-NX:k,j<NY-1?k+NX:k,boundary?inner:k};
            double args[RUMOCA_FLOWCELL_P_LEN]={0},rhs[3];
            for(int side=0;side<5;side++)for(int d=0;d<3;d++)args[slots[side][d]]=f[neighbors[side]][order[d]];
            args[FlowCell_p_slot("boundary")]=boundary;
            args[FlowCell_p_slot("outlet")]=i==NX-1;
            args[FlowCell_p_slot("damping")]=damping[k];
            FlowCell_derivative_rhs(0,f[k],args,rhs);
            for(int d=0;d<3;d++){
                next[k][d]=f[k][d]+0.0025*rhs[d];
                if(n==steps-1)peak=fmax(peak,fabs(rhs[d]));
            }
        }
        active=1-active;
    }
    return peak;
}
