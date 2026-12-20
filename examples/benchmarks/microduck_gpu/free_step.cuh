// SPDX-License-Identifier: Apache-2.0
// Free-step arithmetic from the pinned MicroDuck CUDA replay archive.
// Source: 1fa1cd5f9:benchmarks/microduck-warp-4.1/microduck-warp-4.1-free-10.40x.tar.gz
#include <stddef.h>
#include <stdint.h>
#include <math.h>
#include <float.h>
#include <string.h>
#define RMC_CUDA_NUMERIC_LANE 1
typedef struct {
    float q[22],pos[48],rot[144],axis[45],v[21],gravity[3],mass[441],bias[21];
    float factor_input[2][156],factor_output[2][156],factor_inverse[2][21];
    float prepared_action[15],prepared_policy[15],prepared_load[21];
    float predicted_q[22],predicted_v[21],predicted_a[21];
    unsigned prepared_free,prepared_mode;
    unsigned valid_inertia,valid_factor[2],used;
} RmcTrialPose;
extern "C" {
__device__ RmcTrialPose* rmc_trial_pose_tasks;
__device__ unsigned long long rmc_trial_pose_stride = sizeof(RmcTrialPose);
}
static __device__ inline float trial_min32(float a, float b) { return ((isnan(a) && isnan(b)) ? (a + b) : ((isnan(b) || (a < b)) ? a : b)); }
static __device__ inline float trial_max32(float a, float b) { return ((isnan(a) && isnan(b)) ? (a + b) : ((isnan(b) || (a > b)) ? a : b)); }
static __device__ inline float trial_frame_dot(const float *a, const float *b, unsigned n) {
    float result=0.0f;
    for (unsigned k=0;k<n;++k) result+=a[k]*b[k];
    return result;
}
static __device__ inline void trial_frame_cross(float c[3], const float a[3], const float b[3]) {
    c[0]=a[1]*b[2]-a[2]*b[1];
    c[1]=a[2]*b[0]-a[0]*b[2];
    c[2]=a[0]*b[1]-a[1]*b[0];
}
static __device__ inline void trial_frame_product(float f[6],const float a[10],const float v[6]) {
    f[0]=a[0]*v[0]+a[3]*v[1]+a[4]*v[2]-a[8]*v[4]+a[7]*v[5];
    f[1]=a[3]*v[0]+a[1]*v[1]+a[5]*v[2]+a[8]*v[3]-a[6]*v[5];
    f[2]=a[4]*v[0]+a[5]*v[1]+a[2]*v[2]-a[7]*v[3]+a[6]*v[4];
    f[3]=a[8]*v[1]-a[7]*v[2]+a[9]*v[3];
    f[4]=a[6]*v[2]-a[8]*v[0]+a[9]*v[4];
    f[5]=a[7]*v[0]-a[6]*v[1]+a[9]*v[5];
}
#ifdef RMC_CUDA_NUMERIC_LANE
static __device__ void trial_rotation(const float *v, float (*out)[3]) {
    float x=v[0], y=v[1], z=v[2];
    float xx=x*x, yy=y*y, zz=z*z;
    float radiusSquared=(xx+yy)+zz;
    float a,b;
    if (radiusSquared<1e-8f) {
        a=1.0f-radiusSquared/6.0f;
        b=0.5f-radiusSquared/24.0f;
    } else {
        float radius=sqrtf(radiusSquared);
        a=sinf(radius)/radius;
        b=(1.0f-cosf(radius))/radiusSquared;
    }
    const float skew[3][3]={{0,-z,y},{z,0,-x},{-y,x,0}};
    const float squared[3][3]={{-(yy+zz),x*y,x*z},{x*y,-(xx+zz),y*z},{x*z,y*z,-(xx+yy)}};
    for (unsigned i=0;i<3;++i)
        for (unsigned j=0;j<3;++j)
            out[i][j]=(i==j ? 1.0f : 0.0f)+a*skew[i][j]+b*squared[i][j];
}

#endif
#ifdef RMC_CUDA_NUMERIC_LANE
#define RMC_POSE_SHARED __shared__
static RMC_POSE_SHARED float trial_block_pos[16][3];
static RMC_POSE_SHARED float trial_block_rot[16][3][3];

static __device__ inline void trial_pose_barrier(void) {
    __asm__ volatile("bar.warp.sync 0xffffffff;" ::: "memory");
}

#ifdef RMC_CUDA_NUMERIC_LANE
#define MASS_SHARED __shared__
static MASS_SHARED float mass_moment[16][3], mass_total[16], mass_reference[3];
static MASS_SHARED float mass_composite[16][10], mass_subspace[21][6];
static MASS_SHARED float mass_velocity[16][6], mass_acceleration[16][6], mass_wrench[16][6];
static MASS_SHARED float mass_speed[21], mass_gravity[3];
static MASS_SHARED bool mass_axis_valid[16];
static MASS_SHARED float trial_factor_work[2][156];

static __device__ inline void trial_factor_input(unsigned slot,float value) {
    trial_factor_work[0][slot]=value;
    trial_factor_work[1][slot]=value;
}

static __device__ inline float trial_prepare_inertia(RmcTrialPose *task,unsigned body,const double *velocity,const double *gravity,const float axis[3],bool fused) {
    float bias=0.0f,centre[3];
    float  rotated[3][3], mass=0.0f;
    if (body<21) {
        task->v[body]=(float)velocity[body];
        mass_speed[body]=(float)velocity[body];
    }
    if (body<3) {
        if (!fused) task->gravity[body]=(float)gravity[body];
        mass_gravity[body]=(float)gravity[body];
    }
    if (body<16) {
        mass=trial_const_mass[body];
        const float *local=(const float*)&trial_const_centre[3*body];
        const float (*central)[3]=(const float (*)[3])&trial_const_central[9*body];
        for (unsigned j=0;j<3;++j) {
            const float *r=(const float*)trial_block_rot[body][j];
            centre[j]=trial_block_pos[body][j]+trial_frame_dot(r,local,3);
            mass_moment[body][j]=mass*centre[j];
        }
        for (unsigned j=0;j<3;++j)
            for (unsigned k=0;k<3;++k) {
                float value=0.0f;
                for (unsigned l=0;l<3;++l) value+=trial_block_rot[body][j][l]*central[l][k];
                rotated[j][k]=value;
            }
    }
    trial_pose_barrier();
    if (body<9) {
        const unsigned top=1+5*(body/3),coord=body%3;
        float moment=mass_moment[top+4][coord];
        for (unsigned i=top+4;i>top;--i) moment=mass_moment[i-1][coord]+moment;
        mass_moment[top][coord]=moment;
    }
    trial_pose_barrier();
    if (body<3) {
        const float total=0x1.7977ee0000000p-1f;
        float moment=mass_moment[0][body];
        for (unsigned top=11;top>=1;top-=5) {
            moment+=mass_moment[top][body];
            if (top==1) break;
        }
        mass_reference[body]=total>0.0f ? moment/total : trial_block_pos[0][body];
    }
    trial_pose_barrier();
    if (body<16) {
        float offset[3], weight[3], sq[3];
        for (unsigned j=0;j<3;++j) {
            offset[j]=centre[j]-mass_reference[j];
            weight[j]=mass*offset[j];
            sq[j]=weight[j]*offset[j];
        }
        const float *r0=(const float*)trial_block_rot[body][0];
        const float *r1=(const float*)trial_block_rot[body][1];
        const float *r2=(const float*)trial_block_rot[body][2];
        float props[10]={
            trial_frame_dot(rotated[0],r0,3)+(sq[1]+sq[2]),
            trial_frame_dot(rotated[1],r1,3)+(sq[0]+sq[2]),
            trial_frame_dot(rotated[2],r2,3)+(sq[0]+sq[1]),
            trial_frame_dot(rotated[0],r1,3)-weight[0]*offset[1],
            trial_frame_dot(rotated[0],r2,3)-weight[0]*offset[2],
            trial_frame_dot(rotated[1],r2,3)-weight[1]*offset[2],
            weight[0],weight[1],weight[2],mass,
        };
        for (unsigned j=0;j<10;++j) {
            mass_composite[body][j]=props[j];
        }

        float axisSquared=body ? trial_frame_dot(axis,axis,3) : 1.0f;
        mass_axis_valid[body]=mass>=0.0f && axisSquared>0.0f && (!body || trial_rig_4[body-1]>=0.0f);
        for (unsigned i=0;i<(body==0 ? 3u : 1u);++i) {
            unsigned dof=body==0 ? i+3 : body+5;
            float direction[3], origin[3], linear[3];
            for (unsigned j=0;j<3;++j) {
                origin[j]=mass_reference[j]-trial_block_pos[body][j];
                direction[j]=body==0 ? trial_block_rot[0][j][i] : axis[j]/sqrtf(axisSquared);
            }
            trial_frame_cross(linear,direction,origin);
            for (unsigned j=0;j<3;++j) {
                mass_subspace[dof][j]=direction[j];
                mass_subspace[dof][j+3]=linear[j];
            }
        }
    }
    trial_pose_barrier();
    if (body==0) {
        for (unsigned j=0;j<6;++j) {
            float sum=0.0f;
            for (unsigned k=0;k<3;++k) sum+=mass_subspace[k+3][j]*mass_speed[k+3];
            mass_velocity[0][j]=(j<3 ? 0.0f : mass_speed[j-3])+sum;
        }
        float cross[3];
        trial_frame_cross(cross,(const float*)mass_speed,(const float*)mass_velocity[0]);
        for (unsigned j=0;j<3;++j) {
            mass_acceleration[0][j]=0.0f;
            mass_acceleration[0][j+3]=cross[j]-mass_gravity[j];
        }
    }
    trial_pose_barrier();
    if (body<3) {
        float velocity[6],acceleration[6];
        for (unsigned j=0;j<6;++j) {
            velocity[j]=mass_velocity[0][j];
            acceleration[j]=mass_acceleration[0][j];
        }
        const unsigned first=1+5*body;
        #pragma unroll
        for (unsigned depth=0;depth<5;++depth) {
            const unsigned child=first+depth,dof=child+5;
            const float *s=(const float*)mass_subspace[dof];
            const float rate=mass_speed[dof];
            float a[3],b[3],c[3];
            trial_frame_cross(a,velocity,s);
            trial_frame_cross(b,velocity,s+3);
            trial_frame_cross(c,velocity+3,s);
            for (unsigned j=0;j<3;++j) {
                acceleration[j]=acceleration[j]+rate*a[j];
                acceleration[j+3]=acceleration[j+3]+rate*(b[j]+c[j]);
            }
            for (unsigned j=0;j<6;++j) {
                velocity[j]=velocity[j]+rate*s[j];
                mass_velocity[child][j]=velocity[j];
                mass_acceleration[child][j]=acceleration[j];
            }
        }
    }
    trial_pose_barrier();
    if (body<16) {
        const float *properties=(const float*)mass_composite[body], *v=(const float*)mass_velocity[body];
        float momentum[6],bias[6],a[3],b[3],c[3];
        trial_frame_product(momentum,properties,v);
        trial_frame_product(bias,properties,(const float*)mass_acceleration[body]);
        trial_frame_cross(a,v,momentum);
        trial_frame_cross(b,v+3,momentum+3);
        trial_frame_cross(c,v,momentum+3);
        for (unsigned j=0;j<3;++j) {
            mass_wrench[body][j]=bias[j]+(a[j]+b[j]);
            mass_wrench[body][j+3]=bias[j+3]+c[j];
        }
    }
    trial_pose_barrier();
    if (body<30) {
        const unsigned top=1+5*(body/10),coord=body%10;
        float value=mass_composite[top+4][coord];
        for (unsigned i=top+4;i>top;--i) {
            value=mass_composite[i-1][coord]+value;
            mass_composite[i-1][coord]=value;
        }
        if (coord<6) {
            value=mass_wrench[top+4][coord];
            for (unsigned i=top+4;i>top;--i) {
                value=mass_wrench[i-1][coord]+value;
                mass_wrench[i-1][coord]=value;
            }
        }
    }
    trial_pose_barrier();
    if (body<10) {
        float value=mass_composite[0][body];
        value+=mass_composite[11][body];
        value+=mass_composite[6][body];
        value+=mass_composite[1][body];
        mass_composite[0][body]=value;
        if (body<6) {
            value=mass_wrench[0][body];
            value+=mass_wrench[11][body];
            value+=mass_wrench[6][body];
            value+=mass_wrench[1][body];
            mass_wrench[0][body]=value;
        }
    }
    if (body==0) {
        bool valid=true;
        for (unsigned i=0;i<16;++i) valid=valid && mass_axis_valid[i];
        task->valid_inertia=valid;
    }
    trial_pose_barrier();
    if (body<3) {
        bias=mass_wrench[0][body+3];
        const unsigned first=(unsigned)rmc_trial_tree_start[body]-1;
        for (unsigned col=0;col<body;++col) trial_factor_input(first+col,0.0f);
        trial_factor_input(first+body,mass_composite[0][9]);
    } else if (body<21) {
        unsigned link=body>5 ? body-5 : 0;
        const float *s=(const float*)mass_subspace[body];
        float momentum[6];
        bias=trial_frame_dot(s,(const float*)mass_wrench[link],6);
        trial_frame_product(momentum,(const float*)mass_composite[link],s);
        const unsigned first=(unsigned)rmc_trial_tree_start[body]-1;
        const unsigned diagonal=(unsigned)rmc_trial_tree_start[body+1]-2;
        trial_factor_input(diagonal,trial_frame_dot(s,momentum,6)+(body>5 ? trial_rig_4[body-6] : 0.0f));
        unsigned slot=diagonal;
        for (unsigned a=link;a>0;) {
            a=trial_pose_parent[a];
            if (a==0) break;
            unsigned anc=a+5;
            float value=trial_frame_dot((const float*)mass_subspace[anc],momentum,6);
            trial_factor_input(--slot,value);
        }
        for (unsigned j=0;j<3;++j) trial_factor_input(first+j,momentum[3+j]);
        for (unsigned j=3;j<6 && j<body;++j) {
            float value=trial_frame_dot((const float*)mass_subspace[j],momentum,6);
            trial_factor_input(first+j,value);
        }
    }
    if (body<21 && !fused) task->bias[body]=bias;
    return bias;
}
#undef MASS_SHARED
#endif


#ifdef RMC_CUDA_NUMERIC_LANE
static const __constant__ float trial_hinge_minimum[]={-0x1.becde60000000p-2f,-0x1.8930120000000p-2f,-0x1.921fb60000000p+0f,-0x1.921fb60000000p+0f,-0x1.921fb60000000p+0f,-0x1.921fb60000000p+0f,-0x1.921fb60000000p+0f,-0x1.7bc89c0000000p+1f,-0x1.becde60000000p-2f,0x0.0p+0f,-0x1.0c15240000000p-1f,-0x1.8930120000000p-2f,-0x1.921fb60000000p+0f,-0x1.921fb60000000p+0f,-0x1.921fb60000000p+0f};
static const __constant__ float trial_hinge_maximum[]={0x1.0c15240000000p-1f,0x1.8930120000000p-2f,0x1.921fb60000000p+0f,0x1.921fb60000000p+0f,0x1.921fb60000000p+0f,0x1.0c15240000000p+0f,0x1.921fb60000000p+0f,0x1.7bc89c0000000p+1f,0x1.becde60000000p-2f,0x1.38c3540000000p-1f,0x1.becde60000000p-2f,0x1.8930120000000p-2f,0x1.921fb60000000p+0f,0x1.921fb60000000p+0f,0x1.921fb60000000p+0f};
#endif
#ifdef RMC_CUDA_NUMERIC_LANE
#define FACTOR_SHARED __shared__
static FACTOR_SHARED float trial_factor_inverse[2][21];
static FACTOR_SHARED float trial_free_solution[2][21];
static FACTOR_SHARED unsigned trial_factor_valid[2],trial_branch_valid[2][3];




static __device__ void trial_factor_and_solve_root(unsigned flavor) {
    float *work=(float*)trial_factor_work[flavor];
    float *rhs=(float*)trial_free_solution[flavor];
    if (!trial_factor_valid[flavor]) return;
    float rhs0=rhs[0];
    float a0_0=work[0];
    float rhs1=rhs[1];
    float a1_0=work[1];
    float a1_1=work[2];
    float rhs2=rhs[2];
    float a2_0=work[3];
    float a2_1=work[4];
    float a2_2=work[5];
    float rhs3=rhs[3];
    float a3_0=work[6];
    float a3_1=work[7];
    float a3_2=work[8];
    float a3_3=work[9];
    float rhs4=rhs[4];
    float a4_0=work[10];
    float a4_1=work[11];
    float a4_2=work[12];
    float a4_3=work[13];
    float a4_4=work[14];
    float rhs5=rhs[5];
    float a5_0=work[15];
    float a5_1=work[16];
    float a5_2=work[17];
    float a5_3=work[18];
    float a5_4=work[19];
    float a5_5=work[20];
    const float pivot5=a5_5;
    if (!(pivot5>0.0f && pivot5<FLT_MAX)) {
        trial_factor_valid[flavor]=0;
        return;
    }
    const float inverse5=1.0f/pivot5;
    const float scaled5_0=a5_0*inverse5;
    const float strength5_0=-a5_0*inverse5;
    a0_0+=strength5_0*a5_0;
    if (rhs5!=0.0f) rhs0-=scaled5_0*rhs5;
    const float scaled5_1=a5_1*inverse5;
    const float strength5_1=-a5_1*inverse5;
    a1_0+=strength5_1*a5_0;
    a1_1+=strength5_1*a5_1;
    if (rhs5!=0.0f) rhs1-=scaled5_1*rhs5;
    const float scaled5_2=a5_2*inverse5;
    const float strength5_2=-a5_2*inverse5;
    a2_0+=strength5_2*a5_0;
    a2_1+=strength5_2*a5_1;
    a2_2+=strength5_2*a5_2;
    if (rhs5!=0.0f) rhs2-=scaled5_2*rhs5;
    const float scaled5_3=a5_3*inverse5;
    const float strength5_3=-a5_3*inverse5;
    a3_0+=strength5_3*a5_0;
    a3_1+=strength5_3*a5_1;
    a3_2+=strength5_3*a5_2;
    a3_3+=strength5_3*a5_3;
    if (rhs5!=0.0f) rhs3-=scaled5_3*rhs5;
    const float scaled5_4=a5_4*inverse5;
    const float strength5_4=-a5_4*inverse5;
    a4_0+=strength5_4*a5_0;
    a4_1+=strength5_4*a5_1;
    a4_2+=strength5_4*a5_2;
    a4_3+=strength5_4*a5_3;
    a4_4+=strength5_4*a5_4;
    if (rhs5!=0.0f) rhs4-=scaled5_4*rhs5;
    const float pivot4=a4_4;
    if (!(pivot4>0.0f && pivot4<FLT_MAX)) {
        trial_factor_valid[flavor]=0;
        return;
    }
    const float inverse4=1.0f/pivot4;
    const float scaled4_0=a4_0*inverse4;
    const float strength4_0=-a4_0*inverse4;
    a0_0+=strength4_0*a4_0;
    if (rhs4!=0.0f) rhs0-=scaled4_0*rhs4;
    const float scaled4_1=a4_1*inverse4;
    const float strength4_1=-a4_1*inverse4;
    a1_0+=strength4_1*a4_0;
    a1_1+=strength4_1*a4_1;
    if (rhs4!=0.0f) rhs1-=scaled4_1*rhs4;
    const float scaled4_2=a4_2*inverse4;
    const float strength4_2=-a4_2*inverse4;
    a2_0+=strength4_2*a4_0;
    a2_1+=strength4_2*a4_1;
    a2_2+=strength4_2*a4_2;
    if (rhs4!=0.0f) rhs2-=scaled4_2*rhs4;
    const float scaled4_3=a4_3*inverse4;
    const float strength4_3=-a4_3*inverse4;
    a3_0+=strength4_3*a4_0;
    a3_1+=strength4_3*a4_1;
    a3_2+=strength4_3*a4_2;
    a3_3+=strength4_3*a4_3;
    if (rhs4!=0.0f) rhs3-=scaled4_3*rhs4;
    const float pivot3=a3_3;
    if (!(pivot3>0.0f && pivot3<FLT_MAX)) {
        trial_factor_valid[flavor]=0;
        return;
    }
    const float inverse3=1.0f/pivot3;
    const float scaled3_0=a3_0*inverse3;
    const float strength3_0=-a3_0*inverse3;
    a0_0+=strength3_0*a3_0;
    if (rhs3!=0.0f) rhs0-=scaled3_0*rhs3;
    const float scaled3_1=a3_1*inverse3;
    const float strength3_1=-a3_1*inverse3;
    a1_0+=strength3_1*a3_0;
    a1_1+=strength3_1*a3_1;
    if (rhs3!=0.0f) rhs1-=scaled3_1*rhs3;
    const float scaled3_2=a3_2*inverse3;
    const float strength3_2=-a3_2*inverse3;
    a2_0+=strength3_2*a3_0;
    a2_1+=strength3_2*a3_1;
    a2_2+=strength3_2*a3_2;
    if (rhs3!=0.0f) rhs2-=scaled3_2*rhs3;
    const float pivot2=a2_2;
    if (!(pivot2>0.0f && pivot2<FLT_MAX)) {
        trial_factor_valid[flavor]=0;
        return;
    }
    const float inverse2=1.0f/pivot2;
    const float scaled2_0=a2_0*inverse2;
    const float strength2_0=-a2_0*inverse2;
    a0_0+=strength2_0*a2_0;
    if (rhs2!=0.0f) rhs0-=scaled2_0*rhs2;
    const float scaled2_1=a2_1*inverse2;
    const float strength2_1=-a2_1*inverse2;
    a1_0+=strength2_1*a2_0;
    a1_1+=strength2_1*a2_1;
    if (rhs2!=0.0f) rhs1-=scaled2_1*rhs2;
    const float pivot1=a1_1;
    if (!(pivot1>0.0f && pivot1<FLT_MAX)) {
        trial_factor_valid[flavor]=0;
        return;
    }
    const float inverse1=1.0f/pivot1;
    const float scaled1_0=a1_0*inverse1;
    const float strength1_0=-a1_0*inverse1;
    a0_0+=strength1_0*a1_0;
    if (rhs1!=0.0f) rhs0-=scaled1_0*rhs1;
    const float pivot0=a0_0;
    if (!(pivot0>0.0f && pivot0<FLT_MAX)) {
        trial_factor_valid[flavor]=0;
        return;
    }
    const float inverse0=1.0f/pivot0;
    const float x0=rhs0*inverse0 - (((0.0f) + (0.0f)) + ((0.0f) + (0.0f)));
    rhs[0]=x0;
    const float x1=rhs1*inverse1 - ((((0.0f) + (0.0f)) + ((0.0f) + (0.0f))) + scaled1_0*x0);
    rhs[1]=x1;
    const float x2=rhs2*inverse2 - (((((0.0f) + (0.0f)) + ((0.0f) + (0.0f))) + scaled2_0*x0) + scaled2_1*x1);
    rhs[2]=x2;
    const float x3=rhs3*inverse3 - ((((((0.0f) + (0.0f)) + ((0.0f) + (0.0f))) + scaled3_0*x0) + scaled3_1*x1) + scaled3_2*x2);
    rhs[3]=x3;
    const float x4=rhs4*inverse4 - (((0.0f + scaled4_0*x0) + (0.0f + scaled4_2*x2)) + ((0.0f + scaled4_1*x1) + (0.0f + scaled4_3*x3)));
    rhs[4]=x4;
    const float x5=rhs5*inverse5 - ((((0.0f + scaled5_0*x0) + (0.0f + scaled5_2*x2)) + ((0.0f + scaled5_1*x1) + (0.0f + scaled5_3*x3))) + scaled5_4*x4);
    rhs[5]=x5;
}

static __device__ void trial_prepare_factors(RmcTrialPose *task,unsigned thread) {
    const unsigned flavor=thread/16, worker=thread%16;
    const unsigned branch=worker/4, branch_worker=worker%4;
    if (branch<3 && branch_worker==0) trial_branch_valid[flavor][branch]=task->valid_inertia;
    for (int layer=4;layer>=0;--layer) {
        const unsigned base=6+branch*5;
        const unsigned row=base+(unsigned)layer;
        if (branch<3 && branch_worker==0) {
            const unsigned diagonal=(unsigned)rmc_trial_tree_start[row+1]-2;
            const float pivot=trial_factor_work[flavor][diagonal];
            const bool valid=trial_branch_valid[flavor][branch] && pivot>0.0f && pivot<FLT_MAX;
            trial_branch_valid[flavor][branch]=valid;
            trial_factor_inverse[flavor][row]=valid ? 1.0f/pivot : 0.0f;
        }
        trial_pose_barrier();
        if (branch<3 && branch_worker<(unsigned)layer && trial_branch_valid[flavor][branch]) {
            const unsigned begin=(unsigned)rmc_trial_tree_start[row]-1;
            const unsigned ancestor=base+branch_worker;
            const unsigned start=(unsigned)rmc_trial_tree_start[ancestor]-1;
            const unsigned length=7+branch_worker;
            const float entry=trial_factor_work[flavor][begin+6+branch_worker];
            const float inverse=trial_factor_inverse[flavor][row];
            const float strength=-entry*inverse;
            for (unsigned k=0;k<length;++k)
                trial_factor_work[flavor][start+k]+=strength*trial_factor_work[flavor][begin+k];
            const float rhs=trial_free_solution[flavor][row];
            if (rhs!=0.0f) trial_free_solution[flavor][ancestor]-=(entry*inverse)*rhs;
        }
        trial_pose_barrier();
    }

    if (worker==0)
        trial_factor_valid[flavor]=trial_branch_valid[flavor][0] && trial_branch_valid[flavor][1] &&
            trial_branch_valid[flavor][2];

    static const unsigned char root_left[]={0,1,1,2,2,2,3,3,3,3,4,4,4,4,4,5,5,5,5,5,5,0,1,2,3,4,5};
    static const unsigned char root_right[]={0,0,1,0,1,2,0,1,2,3,0,1,2,3,4,0,1,2,3,4,5,0,0,0,0,0,0};
    for (unsigned job=worker;job<27;job+=16) {
        const bool matrix=job<21;
        const unsigned left=root_left[job], right=root_right[job];
        float value=matrix ? trial_factor_work[flavor][job] : trial_free_solution[flavor][left];
        for (unsigned pivot=21;pivot-->6;) {
            const unsigned start=(unsigned)rmc_trial_tree_start[pivot]-1;
            const float entry=trial_factor_work[flavor][start+left];
            const float inv=trial_factor_inverse[flavor][pivot];
            const float rhs=matrix ? trial_factor_work[flavor][start+right] : trial_free_solution[flavor][pivot];
            const float matrix_updated=value+((-entry)*inv)*rhs;
            const float rhs_updated=rhs==0.0f ? value : value-(entry*inv)*rhs;
            value=matrix ? matrix_updated : rhs_updated;
        }
        if (matrix) trial_factor_work[flavor][job]=value;
        else trial_free_solution[flavor][left]=value;
    }
    trial_pose_barrier();

    if (worker==0) trial_factor_and_solve_root(flavor);
    for (unsigned row=6;row<21;++row) {
        const unsigned first=(unsigned)rmc_trial_tree_start[row]-1;
        const unsigned diagonal=(unsigned)rmc_trial_tree_start[row+1]-2;
        const unsigned slot=first+worker;
        if (slot<diagonal) trial_factor_work[flavor][slot]*=trial_factor_inverse[flavor][row];
    }
    if (worker==0) task->valid_factor[flavor]=trial_factor_valid[flavor];
}
#undef FACTOR_SHARED
#endif

#ifdef RMC_CUDA_NUMERIC_LANE

static __device__ float trial_actuation(unsigned,float,float,float,float,bool,float*);
static __device__ void trial_integrate_quaternion(float*,const float*,const float*);

static __device__ void trial_prepare_free_advance(RmcTrialPose *task,unsigned thread,const double *action,
    const double *policy,const double *load,double mode,double contacts,float bias,bool fused) {
    const unsigned flavor=thread/16,worker=thread%16;
    bool valid=contacts==0.0 && (mode==0.0 || mode==1.0) &&
        task->valid_inertia;
    if (thread==0) {
        task->prepared_free=valid;
        task->prepared_mode=mode!=0.0;
    }
    if (!valid) return;
    if (thread<21) {
        float servo=0.0f,damping=0.0f;
        if (thread>=6) {
            const unsigned joint=thread-6;
            const float request=(float)action[joint],target=(float)policy[joint];
            if (!fused) {
                task->prepared_action[joint]=request;
                task->prepared_policy[joint]=target;
            }
            servo=trial_actuation(joint,task->q[7+joint],task->v[thread],request,target,mode!=0.0,&damping);
        }
        const unsigned diagonal=(unsigned)rmc_trial_tree_start[thread+1]-2;
        trial_factor_work[1][diagonal]+=0.005f*damping;
        const float applied=(float)load[thread];
        if (!fused) task->prepared_load[thread]=applied;
        const float rhs=servo+applied-bias;
        trial_free_solution[0][thread]=rhs;
        trial_free_solution[1][thread]=rhs;
    }
    trial_pose_barrier();
    trial_prepare_factors(task,thread);
    trial_pose_barrier();
    if (!(task->valid_factor[0] && task->valid_factor[1])) {
        if (thread==0) task->prepared_free=0;
        return;
    }
    const float *lower=(const float*)trial_factor_work[flavor],*inverse=(const float*)trial_factor_inverse[flavor];
    float *solution=(float*)trial_free_solution[flavor];
    if (worker==0) {
        const float x6=solution[6]*inverse[6] - ((((0.0f + lower[21]*solution[0]) + (0.0f + lower[23]*solution[2])) + ((0.0f + lower[22]*solution[1]) + (0.0f + lower[24]*solution[3]))) + lower[25]*solution[4] + lower[26]*solution[5]);
        const float x7=solution[7]*inverse[7] - ((((0.0f + lower[28]*solution[0]) + (0.0f + lower[30]*solution[2])) + ((0.0f + lower[29]*solution[1]) + (0.0f + lower[31]*solution[3]))) + lower[32]*solution[4] + lower[33]*solution[5] + lower[34]*x6);
        const float x8=solution[8]*inverse[8] - ((((0.0f + lower[36]*solution[0] + lower[40]*solution[4]) + (0.0f + lower[38]*solution[2] + lower[42]*x6)) + ((0.0f + lower[37]*solution[1] + lower[41]*solution[5]) + (0.0f + lower[39]*solution[3] + lower[43]*x7))));
        const float x9=solution[9]*inverse[9] - ((((0.0f + lower[45]*solution[0] + lower[49]*solution[4]) + (0.0f + lower[47]*solution[2] + lower[51]*x6)) + ((0.0f + lower[46]*solution[1] + lower[50]*solution[5]) + (0.0f + lower[48]*solution[3] + lower[52]*x7))) + lower[53]*x8);
        const float x10=solution[10]*inverse[10] - ((((0.0f + lower[55]*solution[0] + lower[59]*solution[4]) + (0.0f + lower[57]*solution[2] + lower[61]*x6)) + ((0.0f + lower[56]*solution[1] + lower[60]*solution[5]) + (0.0f + lower[58]*solution[3] + lower[62]*x7))) + lower[63]*x8 + lower[64]*x9);
        solution[6]=x6;
        solution[7]=x7;
        solution[8]=x8;
        solution[9]=x9;
        solution[10]=x10;
    }
    else if (worker==1) {
        const float x11=solution[11]*inverse[11] - ((((0.0f + lower[66]*solution[0]) + (0.0f + lower[68]*solution[2])) + ((0.0f + lower[67]*solution[1]) + (0.0f + lower[69]*solution[3]))) + lower[70]*solution[4] + lower[71]*solution[5]);
        const float x12=solution[12]*inverse[12] - ((((0.0f + lower[73]*solution[0]) + (0.0f + lower[75]*solution[2])) + ((0.0f + lower[74]*solution[1]) + (0.0f + lower[76]*solution[3]))) + lower[77]*solution[4] + lower[78]*solution[5] + lower[79]*x11);
        const float x13=solution[13]*inverse[13] - ((((0.0f + lower[81]*solution[0] + lower[85]*solution[4]) + (0.0f + lower[83]*solution[2] + lower[87]*x11)) + ((0.0f + lower[82]*solution[1] + lower[86]*solution[5]) + (0.0f + lower[84]*solution[3] + lower[88]*x12))));
        const float x14=solution[14]*inverse[14] - ((((0.0f + lower[90]*solution[0] + lower[94]*solution[4]) + (0.0f + lower[92]*solution[2] + lower[96]*x11)) + ((0.0f + lower[91]*solution[1] + lower[95]*solution[5]) + (0.0f + lower[93]*solution[3] + lower[97]*x12))) + lower[98]*x13);
        const float x15=solution[15]*inverse[15] - ((((0.0f + lower[100]*solution[0] + lower[104]*solution[4]) + (0.0f + lower[102]*solution[2] + lower[106]*x11)) + ((0.0f + lower[101]*solution[1] + lower[105]*solution[5]) + (0.0f + lower[103]*solution[3] + lower[107]*x12))) + lower[108]*x13 + lower[109]*x14);
        solution[11]=x11;
        solution[12]=x12;
        solution[13]=x13;
        solution[14]=x14;
        solution[15]=x15;
    }
    else if (worker==2) {
        const float x16=solution[16]*inverse[16] - ((((0.0f + lower[111]*solution[0]) + (0.0f + lower[113]*solution[2])) + ((0.0f + lower[112]*solution[1]) + (0.0f + lower[114]*solution[3]))) + lower[115]*solution[4] + lower[116]*solution[5]);
        const float x17=solution[17]*inverse[17] - ((((0.0f + lower[118]*solution[0]) + (0.0f + lower[120]*solution[2])) + ((0.0f + lower[119]*solution[1]) + (0.0f + lower[121]*solution[3]))) + lower[122]*solution[4] + lower[123]*solution[5] + lower[124]*x16);
        const float x18=solution[18]*inverse[18] - ((((0.0f + lower[126]*solution[0] + lower[130]*solution[4]) + (0.0f + lower[128]*solution[2] + lower[132]*x16)) + ((0.0f + lower[127]*solution[1] + lower[131]*solution[5]) + (0.0f + lower[129]*solution[3] + lower[133]*x17))));
        const float x19=solution[19]*inverse[19] - ((((0.0f + lower[135]*solution[0] + lower[139]*solution[4]) + (0.0f + lower[137]*solution[2] + lower[141]*x16)) + ((0.0f + lower[136]*solution[1] + lower[140]*solution[5]) + (0.0f + lower[138]*solution[3] + lower[142]*x17))) + lower[143]*x18);
        const float x20=solution[20]*inverse[20] - ((((0.0f + lower[145]*solution[0] + lower[149]*solution[4]) + (0.0f + lower[147]*solution[2] + lower[151]*x16)) + ((0.0f + lower[146]*solution[1] + lower[150]*solution[5]) + (0.0f + lower[148]*solution[3] + lower[152]*x17))) + lower[153]*x18 + lower[154]*x19);
        solution[16]=x16;
        solution[17]=x17;
        solution[18]=x18;
        solution[19]=x19;
        solution[20]=x20;
    }
    trial_pose_barrier();
    bool lane_finite=true;
    for (unsigned i=worker;i<21;i+=16) {
        const float value=flavor ? task->v[i]+0.005f*trial_free_solution[flavor][i] : trial_free_solution[flavor][i];
        if (flavor) task->predicted_v[i]=value;
        else task->predicted_a[i]=value;
        lane_finite &= isfinite(value);
    }
    trial_pose_barrier();
    if (thread<3) task->predicted_q[thread]=task->q[thread]+0.005f*task->predicted_v[thread];
    if (thread>=7 && thread<22)
        task->predicted_q[thread]=task->q[thread]+0.005f*task->predicted_v[thread-1];
    if (thread==0) trial_integrate_quaternion(task->predicted_q+3,task->q+3,task->predicted_v+3);
    unsigned all_finite;
    __asm__ volatile("{ .reg .pred p, a; setp.ne.u32 p, %1, 0; "
        "vote.sync.all.pred a, p, 0xffffffff; selp.u32 %0, 1, 0, a; }"
        : "=r"(all_finite) : "r"((unsigned)lane_finite));
    if (thread==0 && !all_finite) task->prepared_free=0;
}
#endif


static RMC_POSE_SHARED float trial_chain_hinge_cos[16],trial_chain_hinge_sin[16];

static __device__ void rmc_trial_pose_build(unsigned world,unsigned body,const double *q,const double *v,const double *g,
    const double *action,const double *policy,const double *load,double mode,double contacts,bool fused) {
    if (!rmc_trial_pose_tasks) return;
    RmcTrialPose *task=&rmc_trial_pose_tasks[world];
    if (body==0) task->used=0;
    if (body<16) task->q[body]=(float)q[body];
    if (body<6) task->q[16+body]=(float)q[16+body];
    float hinge_c=1.0f,hinge_s=0.0f;
    if (body==0) {
        for (unsigned j=0;j<3;++j) trial_block_pos[0][j]=(float)q[j];
        const float a=(float)q[3], b=(float)q[4], c=(float)q[5], d=(float)q[6];
        const float aa=a*a, ab=a*b, ac=a*c, ad=a*d, bb=b*b, bc=b*c, bd=b*d, cc=c*c, cd=c*d, dd=d*d;
        trial_block_rot[0][0][0]=aa+bb-cc-dd;
        trial_block_rot[0][0][1]=2.0f*(bc-ad);
        trial_block_rot[0][0][2]=2.0f*(bd+ac);
        trial_block_rot[0][1][0]=2.0f*(bc+ad);
        trial_block_rot[0][1][1]=aa-bb+cc-dd;
        trial_block_rot[0][1][2]=2.0f*(cd-ab);
        trial_block_rot[0][2][0]=2.0f*(bd-ac);
        trial_block_rot[0][2][1]=2.0f*(cd+ab);
        trial_block_rot[0][2][2]=aa-bb-cc+dd;
    } else if (body<16) {
        const float angle=(float)q[6+body];
        const float square=angle*angle;
        float a,b;
        if (square<1e-8f) {
            a=1.0f-square/6.0f;
            b=0.5f-square/24.0f;
        } else {
            const float radius=sqrtf(square);
            a=sinf(radius)/radius;
            b=(1.0f-cosf(radius))/square;
        }
        hinge_s=a*angle;
        hinge_c=1.0f+b*(-square);
    }
    if (body>0 && body<16) {
        trial_chain_hinge_cos[body]=hinge_c;
        trial_chain_hinge_sin[body]=hinge_s;
    }
    trial_pose_barrier();
    if (body<9) {
        const unsigned chain=body/3, row=body%3;
        float position=trial_block_pos[0][row];
        float rotation[3]={trial_block_rot[0][row][0],trial_block_rot[0][row][1],trial_block_rot[0][row][2]};
        for (unsigned depth=0;depth<5;++depth) {
            const unsigned link=trial_chain_pose_links[chain][depth];
            if (!link) break;
            const unsigned joint=link-1;
            float offset=0.0f;
            for (unsigned k=0;k<3;++k)
                offset+=rotation[k]*trial_rig_1[3*joint+k];
            position=position+offset;
            trial_block_pos[link][row]=position;
            float middle[3];
            for (unsigned k=0;k<3;++k) {
                float value=0.0f;
                for (unsigned l=0;l<3;++l)
                    value+=rotation[l]*trial_rig_2[9*joint+3*l+k];
                middle[k]=value;
            }
            const float cosine=trial_chain_hinge_cos[link], sine=trial_chain_hinge_sin[link];
            if (trial_rig_3[3*joint+1]!=0.0f) {
                rotation[0]=middle[0]*cosine-middle[2]*sine;
                rotation[1]=middle[1];
                rotation[2]=middle[0]*sine+middle[2]*cosine;
            } else {
                rotation[0]=middle[0]*cosine+middle[1]*sine;
                rotation[1]=-middle[0]*sine+middle[1]*cosine;
                rotation[2]=middle[2];
            }
            for (unsigned k=0;k<3;++k)
                trial_block_rot[link][row][k]=rotation[k];
        }
    }
    trial_pose_barrier();
    float axis[3]={0.0f,0.0f,0.0f};
    if (body<16) for (unsigned j=0;j<3;++j) {
        if (!fused) {
            task->pos[3*body+j]=trial_block_pos[body][j];
            for (unsigned k=0;k<3;++k)
                task->rot[9*body+3*j+k]=trial_block_rot[body][j][k];
        }
        if (body>0) {
            float value=0.0f;
            for (unsigned k=0;k<3;++k)
                value+=trial_block_rot[body][j][k]*trial_rig_3[3*(body-1)+k];
            axis[j]=value;
            if (!fused) task->axis[3*(body-1)+j]=value;
        }
    }
    trial_pose_barrier();
    const float bias=trial_prepare_inertia(task,body,v,g,axis,fused);
    trial_pose_barrier();
    trial_prepare_free_advance(task,body,action,policy,load,mode,contacts,bias,fused);
    trial_pose_barrier();
    if (body==0) {
        task->valid_inertia=0;
        task->valid_factor[0]=0;
        task->valid_factor[1]=0;
    }
}
#endif

#ifdef RMC_CUDA_NUMERIC_LANE
static const __constant__ float trial_hinge_home[]={0x0.0p+0f,-0x1.6594b00000000p-4f,-0x1.d4e3bc0000000p-2f,-0x1.41205c0000000p-8f,0x1.cfdf3c0000000p-2f,0x1.657a780000000p-2f,0x1.657a780000000p-2f,0x0.0p+0f,0x0.0p+0f,0x0.0p+0f,0x0.0p+0f,0x1.6594b00000000p-4f,0x1.d4e3bc0000000p-2f,0x1.41205c0000000p-8f,-0x1.cfdf3c0000000p-2f};
#endif
#ifdef RMC_CUDA_NUMERIC_LANE
static __device__ float trial_actuation(unsigned i,float q,float v,float action,float policy,bool use_policy,float *damping) {
    float lo=trial_hinge_minimum[i], hi=trial_hinge_maximum[i];
    float centre=i==9 ? hi/2.0f : trial_hinge_home[i];
    float target=use_policy && i!=9 ? policy : trial_max32(lo,trial_min32(hi,
        centre+0.5f*(hi-lo)*trial_max32(-1.0f,trial_min32(1.0f,action))));
    float torque=trial_max32(-0.96f,trial_min32(0.96f,
        0.55f*(trial_max32(-10.0f,trial_min32(10.0f,target))-q)));
    float friction=(i==9 ? 0.0f : 0.0048f)*tanhf(v/0.005f)+0.053f*v;
    float stop=0.0f;
    if (q>hi) stop=-trial_max32(0.0f,100.0f*(q-hi)+0.9f*v);
    else if (q<lo) stop=trial_max32(0.0f,100.0f*(lo-q)-0.9f*v);
    if (damping) *damping=0.053f+(stop!=0.0f ? 0.9f : 0.0f);
    return (torque-friction)+stop;
}

static __device__ void trial_integrate_quaternion(float next[4],const float q[4],const float omega[3]) {
    const float h=0.005f,x=h*omega[0],y=h*omega[1],z=h*omega[2];
    const float squared=x*x+y*y+z*z;
    float b,a;
    if (squared<1e-8f) {
        b=1.0f-squared/8.0f;
        a=0.5f-squared/48.0f;
    } else {
        float theta=sqrtf(squared),half=theta/2.0f;
        b=cosf(half);
        a=sinf(half)/theta;
    }
    float p1=a*x,p2=a*y,p3=a*z;
    float r[4]={
        q[0]*b-q[1]*p1-q[2]*p2-q[3]*p3,
        q[1]*b+q[0]*p1-q[3]*p2+q[2]*p3,
        q[2]*b+q[3]*p1+q[0]*p2-q[1]*p3,
        q[3]*b-q[2]*p1+q[1]*p2+q[0]*p3,
    };
    float norm=sqrtf(r[0]*r[0]+r[1]*r[1]+r[2]*r[2]+r[3]*r[3]);
    for (unsigned i=0;i<4;++i) next[i]=norm>1e-12f ? r[i]/norm : (i==0 ? 1.0f : 0.0f);
}

#endif

