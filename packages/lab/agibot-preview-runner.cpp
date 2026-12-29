// SPDX-License-Identifier: Apache-2.0
#include "a3_deploy/a3_action_decoder.hpp"
#include "a3_deploy/a3_csv_motion_reference.hpp"
#include "a3_deploy/a3_obs_builder.hpp"
#include "a3_deploy/a3_policy_runtime.hpp"
#include "a3_policy_parameters.hpp"
#include "bindings.hpp"
#include <algorithm>
#include <array>
#include <cassert>
#include <cmath>
#include <cstdint>
#include <filesystem>
#include <fstream>
#include <limits>
#include <sstream>
#include <vector>
#include <iostream>
#include <stdexcept>

extern "C" void attachPlantWorkspace();
extern "C" const char* const AgibotPolicyPlant_y_names[];
extern "C" void AgibotPolicyPlant_load_starts_batch(double*,double*,int,int,int);
extern "C" void AgibotPolicyPlant_initialize_batch(double,double*,double*,int*,int,int,int);
extern "C" void AgibotPolicyPlant_refresh_batch(double,double*,const double*,int*,int,int,int);
extern "C" void AgibotPolicyPlant_rhs_batch(double,double*,const double*,double*,int*,int,int,int,int);
constexpr int nq=58, nv=57, ns=26;
constexpr double dt=0.0005;
// SONIC's action order mapped to the imported P1 independent coordinates.
constexpr int coords[]={6,7,8,11,12,13,14,15,16,17,28,29,30,31,32,33,34,45,46,47,48,49,50,51,52,53,54,55,56};
constexpr double limit[]={220,46,118,60,60,24,24,24,6,6,60,60,24,24,24,6,6,220,220,220,320,118.2,54.75,220,220,220,320,118.2,54.75};
using Quat=std::array<double,4>;
using Vector=std::array<double,29>;

Quat multiply(const Quat& u, const Quat& v) {
    const auto [w,x,y,z]=u;
    const auto [a,b,c,d]=v;
    return {w*a-x*b-y*c-z*d, w*b+x*a+y*d-z*c, w*c-x*d+y*a+z*b, w*d+x*c-y*b+z*a};
}

struct SupportPlane {
    std::array<double,3> normal{0,0,1};
    double offset=0;
    double distance(const double* point) const {
        return normal[0]*point[0]+normal[1]*point[1]+normal[2]*point[2]+offset;
    }
};


using Point=std::array<double,3>;
struct BodyHull {
    int body;
    std::vector<Point> vertices;
    double radius=0;

    BodyHull(int bodyIndex,const std::filesystem::path& mesh):body(bodyIndex) {
        std::ifstream input(mesh,std::ios::binary);
        input.seekg(80);
        uint32_t faces=0;
        input.read(reinterpret_cast<char*>(&faces),sizeof(faces));
        if (!input || faces==0 || faces>1000000)
            throw std::runtime_error("Invalid AgiBot collision mesh: "+mesh.string());
        vertices.reserve(3*faces);
        for (uint32_t face=0;face<faces;++face) {
            input.seekg(12,std::ios::cur);
            for (int vertex=0;vertex<3;++vertex) {
                float position[3];
                input.read(reinterpret_cast<char*>(position),sizeof(position));
                if (!input || !std::isfinite(std::hypot(position[0],position[1],position[2])))
                    throw std::runtime_error("Invalid vertex in "+mesh.string());
                vertices.push_back({position[0],position[1],position[2]});
                radius=std::max(radius,std::hypot(vertices.back()[0],vertices.back()[1],vertices.back()[2]));
            }
            input.seekg(2,std::ios::cur);
        }
        std::sort(vertices.begin(),vertices.end());
        vertices.erase(std::unique(vertices.begin(),vertices.end()),vertices.end());
    }
};

constexpr std::pair<int,const char*> hullAssets[]={
    {0,"pelvis_link.STL"}, {3,"torso_shell_Link.STL"}, {5,"ultra_head_pitch_Link.STL"},
    {9,"left_elbow_Link.STL"}, {32,"right_elbow_Link.STL"},
    {55,"left_knee_Link.STL"}, {61,"right_knee_Link.STL"},
};
constexpr int hullCount=std::size(hullAssets);

struct Plant {
    std::array<SupportPlane,ns+1> support;
    std::array<double,3*ns> centers;
    std::array<SupportPlane,hullCount> hullSupports{};
    const std::vector<BodyHull>* hulls;
    std::array<double,ny> y;
    std::array<double,np> p;
    std::array<double,nx> rates;
    double time=0;
    Quat orientation() const {return {y[3],y[4],y[5],y[6]};}

    explicit Plant(const std::vector<BodyHull>& bodyHulls):hulls(&bodyHulls) {
        assert(std::string(AgibotPolicyPlant_y_names[slot::position])=="position[1]");
        assert(std::string(AgibotPolicyPlant_y_names[slot::velocity])=="velocity[1]");
        assert(std::string(AgibotPolicyPlant_y_names[slot::bodyPosition])=="bodyPosition[1,1]");
        assert(std::string(AgibotPolicyPlant_y_names[slot::bodyRotation])=="bodyRotation[1,1,1]");
        int status=-1;
        AgibotPolicyPlant_load_starts_batch(y.data(),p.data(),ny,np,1);
        AgibotPolicyPlant_initialize_batch(time,y.data(),p.data(),&status,ny,np,1);
        if (status) throw std::runtime_error("Initialize failed");
    }

    void addContact(int row,int body,const Point& point,const SupportPlane& plane,double gap) {
        for (int axis=0;axis<3;++axis) {
            p[slot::contactPoint+3*row+axis]=point[axis];
            p[slot::contactNormal+3*row+axis]=plane.normal[axis];
        }
        p[slot::contactGap+row]=gap;
        p[slot::contactBody+row]=body+1;
    }

    Point bodyPoint(int body,const Point& local) const {
        Point point{};
        for (int i=0;i<3;++i) {
            point[i]=y[slot::bodyPosition+3*body+i];
            for (int k=0;k<3;++k) point[i]+=y[slot::bodyRotation+9*body+3*i+k]*local[k];
        }
        return point;
    }

    double witnesses(bool includeBodies=false) {
        int status=-1;
        AgibotPolicyPlant_refresh_batch(time,y.data(),p.data(),&status,ny,np,1);
        if (status) throw std::runtime_error("Refresh failed");
        int count=0;
        double lowest=1e3;
        for (int i=0;i<ns;++i) {
            const int body=static_cast<int>(p[slot::rig_sphereBody+i])-1;
            if (body<0 || body>=64) throw std::runtime_error("Invalid sphere body");
            const auto& plane=support[i];
            const double radius=p[slot::rig_sphereRadius+i];
            auto* center=centers.data()+3*i;
            Point point{};
            for (int axis=0;axis<3;++axis) {
                center[axis]=y[slot::bodyPosition+3*body+axis];
                for (int k=0;k<3;++k) center[axis]+=y[slot::bodyRotation+9*body+3*axis+k]*p[slot::rig_sphereCentre+3*i+k];
                point[axis]=center[axis]-radius*plane.normal[axis];
            }
            const double gap=plane.distance(center)-radius;
            if (gap<=.003) addContact(count++,body,point,plane,gap);
            lowest=std::min(lowest,gap);
        }
        for (size_t i=0;includeBodies && i<hulls->size();++i) {
            const auto& hull=(*hulls)[i];
            const auto& plane=hullSupports[i];
            const double* origin=y.data()+slot::bodyPosition+3*hull.body;
            double gap=plane.distance(origin)-hull.radius;
            if (gap>.04) continue;
            Point support{};
            gap=std::numeric_limits<double>::infinity();
            for (const auto& vertex:hull.vertices) {
                const auto point=bodyPoint(hull.body,vertex);
                const double candidate=plane.distance(point.data());
                if (candidate<gap) {
                    support=point;
                    gap=candidate;
                }
            }
            if (gap<=.003 && count<ns) addContact(count++,hull.body,support,plane,gap);
        }
        p[slot::activeContacts]=count;
        return lowest;
    }

    void step(const Vector& target,bool driven=true) {
        for (int joint : {9, 10}) {
            const double torque = -40.0 * y[joint+1] - 2.0 * y[nq+joint];
            p[slot::effort+joint] = driven ? std::clamp(torque, -6.0, 6.0) : 0.0;
        }
        for (int i=0;i<29;++i) {
            const int q=coords[i];
            double u=a3_024_kps[i]*(target[i]-y[q+1])-a3_024_kds[i]*y[nq+q];
            p[slot::effort+q]=driven ? std::clamp(u,-limit[i],limit[i]) : 0.0;
        }
        witnesses(true);
        int status=-1;
        AgibotPolicyPlant_rhs_batch(time,y.data(),p.data(),rates.data(),&status,ny,np,nx,1);
        if (status) throw std::runtime_error("RHS failed");
        for (int i=0;i<nv;++i) y[nq+i]+=dt*rates[nq+i];
        for (int i=0;i<3;++i) y[i]+=dt*y[nq+i];
        for (int i=6;i<nv;++i) y[i+1]+=dt*y[nq+i];
        const double speed=std::hypot(y[nq+3],y[nq+4],y[nq+5]);
        const double angle=.5*dt*speed;
        const double s=speed>0 ? std::sin(angle)/speed : .5*dt;
        const Quat q=multiply(orientation(),{std::cos(angle),s*y[nq+3],s*y[nq+4],s*y[nq+5]});
        const double norm=std::hypot(std::hypot(q[0],q[1]),std::hypot(q[2],q[3]));
        for (int i=0;i<4;++i) y[3+i]=q[i]/norm;
        time+=dt;
    }
};

int main(int argc,char** argv) {
    if (argc!=2) return 2;
    const std::filesystem::path dir=argv[1];
    a3_deploy::A3PolicyRuntimeOptions opts;
    auto policy=a3_deploy::CreateA3PolicyRuntime(opts);
    if (!policy->Initialize(dir/"a3-fast.onnx",opts) || policy->GetInputDimension()!=1570 || policy->GetActionDimension()!=29) return 3;
    a3_deploy::A3CsvMotionReferenceOptions motionOptions;
    motionOptions.csv_frame_stride=4;
    motionOptions.future_frame_skip=1;
    const std::array<std::string,5> commands={"idle","forward","backward","left","right"};
    const std::array<std::string,5> paths={"stand","remote_forward_short","remote_backward_short","remote_turn_left_45","remote_turn_right_45"};
    std::array<a3_deploy::A3CsvMotionReference,5> clips;
    for (int i=0;i<5;++i) if (!clips[i].Load(dir/(paths[i]+".csv"),motionOptions)) return 4;
    a3_deploy::A3EvalReferenceSample start;
    if (!clips[0].SampleEvalFrame(0,start)) return 5;
    const auto meshes=dir.parent_path()/"vendor/a3_ultra_p1d0/meshes";
    std::vector<BodyHull> hulls;
    for (const auto& [body,mesh]:hullAssets) hulls.emplace_back(body,meshes/mesh);
    attachPlantWorkspace();
    Plant plant(hulls);
    a3_deploy::A3ObsBuilder obs;
    int active=0, queued=0, settle=0;
    std::size_t frame=0;
    double yaw=0;
    bool fallen=false;
    const auto reset = [&] {
        plant=Plant(hulls);
        obs.Reset();
        for (int i=0;i<29;++i) plant.y[coords[i]+1]=start.q_mujoco[i];
        plant.y[2]-=plant.witnesses()-.001;
        active=queued=0;
        settle=50;
        frame=0;
        yaw=clips[0].ComputeYawOffsetRad(plant.orientation());
        fallen=false;
    };
    reset();
    std::cout.precision(8);
    for (std::string line; std::getline(std::cin,line);) {
        std::istringstream input(line);
        std::string command;
        input>>command;
        if (command=="reset") reset();
        std::array<SupportPlane,ns+1> samples;
        bool supports=true;
        for (auto& plane:samples) {
            for (double& normal:plane.normal) if (!(input>>normal)) supports=false;
            if (!(input>>plane.offset)) supports=false;
        }
        if (supports && command!="reset") {
            plant.support=samples;
            for (auto& plane:plant.hullSupports) {
                SupportPlane sample;
                bool valid=true;
                for (double& normal:sample.normal) if (!(input>>normal)) valid=false;
                if (!(input>>sample.offset) || !valid) sample=samples.back();
                plane=sample;
            }
        }
        // A tagged suffix leaves the plane-only protocol intact for recorded walks.
        input.clear();
        std::string tag;
        Point wind{};
        if (input>>tag && tag=="wind") {
            for (auto& v:wind) if (!(input>>v) || !std::isfinite(v)) v=0;
        }
        for (int i=0;i<3;++i) plant.p[slot::windENU+i]=wind[i];
        for (int i=1;i<5;++i) if (command==commands[i]) queued=i;
        if (settle==0 && active==0 && queued!=0) {
            active=queued;
            queued=0;
            frame=0;
            yaw=clips[active].ComputeYawOffsetRad(plant.orientation());
        }
        Vector target{};
        if (!fallen) {
            const Quat q=plant.orientation();
            const Quat down=multiply(multiply({q[0],-q[1],-q[2],-q[3]},{0,0,0,-1}),q);
            Vector joints,speeds;
            for (int i=0;i<29;++i) {
                joints[i]=plant.y[coords[i]+1];
                speeds[i]=plant.y[nq+coords[i]];
            }
            obs.PushProprioception({down[1],down[2],down[3]},
                {plant.y[nq+3],plant.y[nq+4],plant.y[nq+5]},joints,speeds,obs.LastAction());
            std::array<float,640> reference;
            const bool haveReference = active==0
                ? clips[0].BuildHeldTokenizerSlice(0,q,yaw,reference)
                : clips[active].BuildTokenizerSlice(frame,q,yaw,reference);
            if (!haveReference) return 6;
            std::array<float,1570> observation;
            obs.BuildObsDict(reference.data(),observation);
            std::copy(observation.begin(),observation.end(),policy->MutableInputData());
            if (!policy->Infer()) return 7;
            std::array<float,29> raw;
            std::copy_n(policy->ActionData(),29,raw.begin());
            obs.RememberAction(raw);
            a3_deploy::DecodeAction(raw,a3_024_action_scale,target);
            if (settle>0) --settle;
            if (active!=0 && ++frame==clips[active].NumTicks()) {
                active=0;
                yaw=clips[0].ComputeYawOffsetRad(plant.orientation());
            }
        }
        for (int i=0;i<static_cast<int>(0.02/dt);++i) plant.step(target,!fallen);
        plant.witnesses();
        const Quat q=plant.orientation();
        const Quat down=multiply(multiply({q[0],-q[1],-q[2],-q[3]},{0,0,0,-1}),q);
        const double height=plant.support.back().distance(plant.y.data());
        fallen=fallen || height<.55 || (height<1.05 && down[3]>-.5);
        std::cout << "@{\"time\":" << plant.time << ",\"motion\":\"" << commands[active]
                  << "\",\"fallen\":" << (fallen?"true":"false") << ",\"positions\":[";
        for (int i=0;i<192;++i) std::cout << (i?",":"") << plant.y[slot::bodyPosition+i];
        std::cout << "],\"rotations\":[";
        for (int i=0;i<576;++i) std::cout << (i?",":"") << plant.y[slot::bodyRotation+i];
        std::cout << "],\"soleCenters\":[";
        for (int i=0;i<3*ns;++i) std::cout << (i?",":"") << plant.centers[i];
        std::cout << "],\"bodyContactCenters\":[";
        for (int i=0;i<hullCount;++i) {
            const auto& hull=hulls[i];
            const auto center=plant.bodyPoint(hull.body,{0,0,0});
            for (int axis=0;axis<3;++axis) std::cout << (i||axis?",":"") << center[axis];
        }
        std::cout << "]}" << std::endl;
    }
}
