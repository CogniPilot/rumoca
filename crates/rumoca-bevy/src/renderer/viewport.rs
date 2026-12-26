use super::{RenderMode, geometry::MeshCache, hierarchy::{self, Item, Node}, shader, surface_source, textures::Textures};
use bevy::{
    asset::uuid_handle,
    camera::visibility::{NoFrustumCulling, RenderLayers, VisibilitySystems},
    color::ColorToComponents,
    light::{NotShadowCaster, NotShadowReceiver},
    prelude::*,
    render::{render_resource::AsBindGroup, renderer::RenderDevice, storage::ShaderBuffer},
    shader::ShaderRef,
    transform::TransformSystems,
};

const VIEW_SHADER:Handle<Shader> = uuid_handle!("6558c0f2-1d79-402f-8f5a-60641a514004");
const SKY: &str = include_str!("../../../../modelica/Rumoca/Rendering/Resources/Generated/sky.wgsl");
const TRIANGLE: &str = include_str!("../../../../modelica/Rumoca/Rendering/Resources/Generated/ray-triangle.wgsl");
const VIEW_LAYER: usize = 31;

#[derive(Asset, TypePath, AsBindGroup, Debug, Clone)]
struct Viewport {
    #[uniform(0)]
    sun: Vec4,
    #[storage(1,read_only)]
    vertices: Handle<ShaderBuffer>,
    #[storage(2,read_only)]
    faces: Handle<ShaderBuffer>,
    #[storage(3,read_only)]
    geometry: Handle<ShaderBuffer>,
    #[storage(4,read_only)]
    instances: Handle<ShaderBuffer>,
    #[storage(5,read_only)]
    tree: Handle<ShaderBuffer>,
    #[texture(6, dimension = "2d_array")]
    #[sampler(7)]
    colors: Handle<Image>,
}

impl Material for Viewport {
    fn vertex_shader() -> ShaderRef { VIEW_SHADER.clone().into() }
    fn fragment_shader() -> ShaderRef { VIEW_SHADER.clone().into() }
    fn enable_prepass() -> bool { false }
    fn enable_shadows() -> bool { false }
}

pub(super) fn install(app:&mut App) {
    let kernels = surface_source() + &SKY.replace("rumoca_","sky_") + &TRIANGLE.replace("rumoca_","triangle_");
    let source = include_str!("viewport.wesl").replace("// MODEL_KERNELS",&kernels);
    shader(app, &VIEW_SHADER, "rumoca-bevy/viewport.wesl",source);
    app.add_plugins(MaterialPlugin::<Viewport>::default())
        .add_systems(Startup, setup)
        .add_systems(PostUpdate, update.after(TransformSystems::Propagate)
            .after(VisibilitySystems::VisibilityPropagate).after(super::MaterialSync));
}

#[derive(Component)]
struct Screen(Viewport);

fn setup(mut commands:Commands, mut meshes:ResMut<Assets<Mesh>>, mut buffers:ResMut<Assets<ShaderBuffer>>,
        mut materials:ResMut<Assets<Viewport>>,mut images:ResMut<Assets<Image>>){
    let mut blank=||buffers.add(ShaderBuffer::from(vec![[0u32;4];6]));
    let view = Viewport{
        sun: Vec4::ZERO, vertices:blank(), faces:blank(), geometry:blank(), instances:blank(),
        tree:blank(), colors:images.add(Textures::default().array()),
    };
    commands.spawn((
        Screen(view.clone()),Mesh3d(meshes.add(Rectangle::new(2.,2.))),MeshMaterial3d(materials.add(view)),
        RenderLayers::layer(VIEW_LAYER), NoFrustumCulling, NotShadowCaster, NotShadowReceiver,
        Pickable::IGNORE,
    ));
}

pub(super) fn camera_layers(mode:RenderMode)->RenderLayers {
    match mode {
        RenderMode::Bevy=>RenderLayers::default(),
        RenderMode::Raster=>RenderLayers::default().with(VIEW_LAYER),
        RenderMode::Ray=>RenderLayers::layer(VIEW_LAYER),
    }
}

type Instance = [[f32;4];6];

#[derive(Default)]
struct Cache {
    meshes:MeshCache,
    textures:Textures,
    objects:Vec<Item<Instance>>,
    previous:Vec<Item<Instance>>,
    tree:Vec<Node>,
    traced:bool,
}

type Objects<'w,'s> = Query<'w,'s,(
    &'static Mesh3d, &'static MeshMaterial3d<StandardMaterial>, &'static GlobalTransform,
    &'static InheritedVisibility, Option<&'static RenderLayers>,
)>;

fn collect(cache:&mut Cache,objects:&Objects,meshes:&Assets<Mesh>,materials:&Assets<StandardMaterial>,images:&Assets<Image>){
    cache.objects.clear();
    for (mesh,key,pose,visible,layers) in objects{
        if !visible.get() || layers.is_some_and(|l| !l.intersects(&RenderLayers::default())) { continue; }
        let Some(material)=materials.get(key.id()) else{continue};
        let tint=material.base_color.to_linear().to_f32_array();
        if tint[3]<0.02 {continue;}
        let Some(local)=cache.meshes.geometry(mesh,meshes) else{continue};
        let transform=pose.to_matrix();
        if !transform.is_finite() || transform.determinant().abs()<1e-12 {continue;}
        let [a,b,c,d]=transform.inverse().to_cols_array_2d();
        let tex=cache.textures.layer(material.base_color_texture.as_ref(),images);
        let threshold=match material.alpha_mode{
            AlphaMode::Mask(value)=>value, AlphaMode::Opaque=>0., _=>-0.02,
        };
        let emission=if material.unlit{1.}else{material.emissive.red.max(material.emissive.green).max(material.emissive.blue)};
        let params=[local.root as f32, tex as f32, threshold, emission];
        cache.objects.push(Item{ bounds:local.bounds.transformed(transform),value:[a,b,c,d,tint,params] });
    }
}

fn upload_instances(cache:&mut Cache,view:&mut Viewport,buffers:&mut Assets<ShaderBuffer>){
    let resized=cache.previous.len()!=cache.objects.len();
    cache.previous.clone_from(&cache.objects);
    cache.tree.clear();
    hierarchy::append(&mut cache.objects,0,&mut cache.tree);
    if cache.objects.is_empty(){return;}
    if resized {
        view.instances=buffers.add(ShaderBuffer::from(cache.objects.iter().map(|item|item.value).collect::<Vec<_>>()));
        view.tree=buffers.add(ShaderBuffer::from(cache.tree.clone()));
    }else{
        {
        let mut objects=buffers.get_mut(&view.instances).unwrap();
        objects.clear();
        objects.extend(cache.objects.iter().map(|item|item.value));
        }
        let mut tree=buffers.get_mut(&view.tree).unwrap();
        tree.clear();
        tree.extend_from_slice(&cache.tree);
    }
}

fn largest_binding(cache:&Cache)->usize {
    let geometry=&cache.meshes;
    [
        size_of_val(geometry.vertices.as_slice()),
        size_of_val(geometry.faces.as_slice()),
        size_of_val(geometry.nodes.as_slice()),
        cache.objects.len() * size_of::<Instance>(),
    ].into_iter().max().unwrap_or(0)
}

fn update(
    mut mode:ResMut<RenderMode>, screen:Single<(&MeshMaterial3d<Viewport>,&Screen)>, device:Res<RenderDevice>,
    lights:Query<&GlobalTransform, With<DirectionalLight>>, objects:Objects, meshes:Res<Assets<Mesh>>,
    materials:Res<Assets<StandardMaterial>>, mut images:ResMut<Assets<Image>>,
    mut views:ResMut<Assets<Viewport>>,mut buffers:ResMut<Assets<ShaderBuffer>>,mut cache:Local<Cache>,
) {
    if *mode==RenderMode::Bevy && !cache.traced {return;}
    let sun=lights.iter().next().map(|light|light.back().as_vec3()).unwrap_or(Vec3::Y);
    let tracing=*mode==RenderMode::Ray;
    let (key,blank)=*screen;
    let faces=cache.meshes.faces.len();
    let textures=cache.textures.len();
    if tracing {
        collect(&mut cache,&objects,&meshes,&materials,&images);
        if largest_binding(&cache) as u64 > device.limits().max_storage_buffer_binding_size as u64 {
            warn!("Ray tracing exceeds the GPU storage limit. Switching to Modelica raster.");
            *mode=RenderMode::Raster;
            *cache=Cache::default();
            *views.get_mut(key.id()).unwrap()=blank.0.clone();
            return;
        }
    }
    let light=sun.extend(if tracing && !cache.objects.is_empty(){1.}else{0.});
    let current=views.get(key.id()).unwrap();
    if cache.traced==tracing && current.sun==light && (!tracing || cache.objects==cache.previous){return}
    let mut view=views.get_mut(key.id()).unwrap();
    if !tracing {
        if cache.traced { *cache=Cache::default(); *view=blank.0.clone(); }
        view.sun=light;
        return;
    }
    view.sun=light;
    cache.traced=true;
    if cache.meshes.faces.len()!=faces {
        view.vertices=buffers.add(ShaderBuffer::from(cache.meshes.vertices.clone()));
        view.faces=buffers.add(ShaderBuffer::from(cache.meshes.faces.clone()));
        view.geometry=buffers.add(ShaderBuffer::from(cache.meshes.nodes.clone()));
    }
    if cache.textures.len()!=textures {
        view.colors=images.add(cache.textures.array());
    }
    upload_instances(&mut cache,&mut view,&mut buffers);
}
