#include <btBulletDynamicsCommon.h>
#include <cstdio>
#include <cstdlib>

int main(int argc, char** argv) {
    if (argc != 7) return 2;
    const double requestedStep = std::atof(argv[1]);
    const auto dt = static_cast<btScalar>(requestedStep);
    const int steps = std::atoi(argv[2]);
    const auto radius = static_cast<btScalar>(std::atof(argv[3]));
    const auto distance = static_cast<btScalar>(std::atof(argv[4]));
    const auto mass = static_cast<btScalar>(std::atof(argv[5]));
    const bool split = std::atoi(argv[6]) != 0;

    btDefaultCollisionConfiguration configuration;
    btCollisionDispatcher dispatcher(&configuration);
    btDbvtBroadphase broadphase;
    btSequentialImpulseConstraintSolver solver;
    btDiscreteDynamicsWorld world(&dispatcher, &broadphase, &solver, &configuration);
    world.setGravity(btVector3(0,0,0));
    auto& settings = world.getSolverInfo();
    settings.m_splitImpulse = split;
    std::fprintf(stderr, "Bullet btGetVersion=%d, %zu-bit scalar, split=%d, ERP=%.9g, ERP2=%.9g, threshold=%.9g, iterations=%d\n",
        btGetVersion(), 8*sizeof(btScalar), split, double(settings.m_erp), double(settings.m_erp2),
        double(settings.m_splitImpulsePenetrationThreshold), settings.m_numIterations);

    btSphereShape shape(radius);
    btVector3 inertia(0,0,0);
    shape.calculateLocalInertia(mass, inertia);
    btRigidBody a(mass, nullptr, &shape, inertia), b(mass, nullptr, &shape, inertia);
    btRigidBody* bodies[] = {&a, &b};
    for (int index = 0; index < 2; ++index) {
        btTransform pose;
        pose.setIdentity();
        pose.setOrigin(btVector3((index == 0 ? -distance : distance)/2, 0, 0));
        auto& body = *bodies[index];
        body.setCenterOfMassTransform(pose);
        body.setLinearVelocity(btVector3(0,0,0));
        body.setAngularVelocity(btVector3(0,0,0));
        body.setFriction(0);
        body.setRestitution(0);
        body.setDamping(0,0);
        body.setActivationState(DISABLE_DEACTIVATION);
        world.addRigidBody(&body);
    }

    std::puts("time,xA[1],xA[2],xA[3],xB[1],xB[2],xB[3],vA[1],vA[2],vA[3],vB[1],vB[2],vB[3]");
    for (int step = 0; step <= steps; ++step) {
        std::printf("%.17g", step*requestedStep);
        for (auto* body : bodies)
            for (int axis = 0; axis < 3; ++axis) std::printf(",%.17g", double(body->getCenterOfMassPosition()[axis]));
        for (auto* body : bodies)
            for (int axis = 0; axis < 3; ++axis) std::printf(",%.17g", double(body->getLinearVelocity()[axis]));
        std::putchar('\n');
        if (step < steps) world.stepSimulation(dt, 0);
    }
    world.removeRigidBody(&b);
    world.removeRigidBody(&a);
}
