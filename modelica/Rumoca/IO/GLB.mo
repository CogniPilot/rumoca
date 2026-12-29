within Rumoca.IO;
package GLB "Read binary glTF 2.0 scenes, materials, textures, skins and dense mesh attributes"
  import B=Rumoca.IO.Bytes;
  import J=Rumoca.IO.JSON;
  constant Integer componentTypes[6]={5120,5121,5122,5123,5125,5126};
  constant Integer componentBytes[6]={1,1,2,2,4,4};
  constant String accessorTypes[5]={"SCALAR","VEC2","VEC3","VEC4","MAT4"};
  constant Integer accessorSizes[5]={1,2,3,4,16};
  constant String supportedExtensions[8]={"EXT_mesh_gpu_instancing","EXT_texture_webp","KHR_texture_transform",
    "KHR_materials_unlit","KHR_materials_clearcoat","KHR_materials_sheen","KHR_materials_emissive_strength","KHR_lights_punctual"};

  record AssetDocument
    J.Document json;
    Integer binaryStart,binaryLength;
  end AssetDocument;
  record Document = AssetDocument "Compatibility name for existing GLB clients";
  function parse "Read the JSON chunk and locate the embedded binary buffer"
    input Integer bytes[:];
    output AssetDocument doc;
  protected
    Integer n=size(bytes,1),p=13,length,kind,bin=0,binSize=0;
    J.Document json;
  algorithm
    assert(n>=20 and B.ascii(bytes,1,4)=="glTF" and B.number(bytes,5,4)==2 and B.number(bytes,9,4)==n,"Invalid GLB 2 header");
    while p<=n loop
      assert(p<=n-7,"Truncated GLB chunk");
      length:=B.number(bytes,p,4);
      kind:=B.number(bytes,p+4,4);
      assert(mod(length,4)==0 and length<=n-p-7,"Invalid GLB chunk length");
      if p==13 then
        assert(kind==1313821514,"Expected initial JSON chunk");
        json:=J.parse(bytes[p+8:p+7+length]);
      elseif kind==5130562 then
        assert(bin==0,"Duplicate BIN chunk");
        bin:=p+8;binSize:=length;
      end if;
      p:=p+8+length;
    end while;
    doc:=AssetDocument(json,bin,binSize);
  end parse;
  function attribute "One-based accessor for a mesh primitive semantic such as POSITION or WEIGHTS_0"
    input AssetDocument doc;
    input Integer mesh,primitive;
    input String semantic;
    output Integer accessor;
  protected
    Integer m=J.item(doc.json,J.field(doc.json,1,"meshes"),mesh);
    Integer p=J.item(doc.json,J.field(doc.json,m,"primitives"),primitive);
    Integer a=J.field(doc.json,J.field(doc.json,p,"attributes"),semantic);
  algorithm
    assert(a>0,"Missing glTF attribute "+semantic);
    accessor:=1+J.natural(doc.json,a);
  end attribute;
  impure function metadata "Index an on-disk GLB without materializing its mesh and texture bytes"
    input String path;
    output AssetDocument doc;
  protected
    Integer sizeInBytes=FileIO.fileSize(path), header[20]=FileIO.readRange(path,0,20);
    Integer jsonLength=B.number(header,13,4),p,length,kind;
    Integer chunk[8];
  algorithm
    assert(B.ascii(header,1,4)=="glTF" and B.number(header,5,4)==2 and B.number(header,9,4)==sizeInBytes,"Invalid GLB header");
    assert(B.number(header,17,4)==1313821514 and mod(jsonLength,4)==0 and jsonLength<=sizeInBytes-20,"Invalid JSON chunk");
    doc.json:=J.parse(FileIO.readRange(path,20,jsonLength));
    doc.binaryStart:=0;
    doc.binaryLength:=0;
    p:=20+jsonLength;
    while p<sizeInBytes loop
      chunk:=FileIO.readRange(path,p,8);
      length:=B.number(chunk,1,4);
      kind:=B.number(chunk,5,4);
      assert(mod(length,4)==0 and length<=sizeInBytes-p-8,"Invalid GLB chunk");
      if kind==5130562 then
        assert(doc.binaryStart==0,"Duplicate BIN chunk");
        doc.binaryStart:=p+9;
        doc.binaryLength:=length;
      end if;
      p:=p+8+length;
    end while;
  end metadata;

  record BufferView
    Integer buffer,byteOffset,byteLength,byteStride;
  end BufferView;

  function bufferViewInfo
    input J.Document json;
    input Integer row;
    output BufferView view;
  algorithm
    view.buffer:=refField(json,row,"buffer","buffers");
    view.byteOffset:=J.natural(json,J.member(json,row,"byteOffset"),0);
    view.byteLength:=J.natural(json,J.member(json,row,"byteLength"),0);
    view.byteStride:=J.natural(json,J.member(json,row,"byteStride"),0);
  end bufferViewInfo;

  record Accessor
    Integer bufferView,byteOffset,count,componentType;
    String kind;
    Boolean normalized;
  end Accessor;

  function accessorInfo
    input J.Document json;
    input Integer row;
    output Accessor accessor;
  algorithm
    accessor.bufferView:=refField(json,row,"bufferView","bufferViews");
    accessor.byteOffset:=J.natural(json,J.member(json,row,"byteOffset"),0);
    accessor.count:=J.natural(json,J.member(json,row,"count"),0);
    accessor.componentType:=J.natural(json,J.member(json,row,"componentType"),0);
    accessor.kind:=J.stringValue(json,J.member(json,row,"type"),"");
    accessor.normalized:=J.booleanValue(json,J.member(json,row,"normalized"),false);
  end accessorInfo;

  record Layout
    Integer first,rows,cols,width,stride,component;
    Boolean normalized;
  end Layout;
  function accessorLayout
    input AssetDocument doc;
    input Integer accessor;
    output Layout info;
  protected
    Integer token=entry(doc,"accessors",accessor);
    Accessor a=accessorInfo(doc.json,token);
    BufferView v=bufferViewInfo(doc.json,entry(doc,"bufferViews",a.bufferView));
    Integer cols=0,step,width=0,n;
  algorithm
    assert(J.field(doc.json,token,"sparse")==0,"Expected dense accessor with a bufferView");
    assert(doc.binaryStart>0 and v.buffer==1,"Expected embedded buffer");
    assert(v.byteOffset<=doc.binaryLength-v.byteLength,"Buffer view outside binary chunk");
    for i in 1:size(accessorTypes,1) loop
      if accessorTypes[i]==a.kind then cols:=accessorSizes[i]; end if;
    end for;
    for i in 1:size(componentTypes,1) loop
      if componentTypes[i]==a.componentType then width:=componentBytes[i]; end if;
    end for;
    assert(cols>0 and width>0,"Unsupported glTF accessor layout");
    n:=width*cols;
    step:=if v.byteStride>0 then v.byteStride else n;
    assert(step>=n and a.count>=1 and a.byteOffset<=v.byteLength-n
      and a.count-1<=div(v.byteLength-a.byteOffset-n,step),"Accessor outside buffer view");
    info:=Layout(doc.binaryStart+v.byteOffset+a.byteOffset,a.count,cols,width,step,a.componentType,a.normalized);
  end accessorLayout;

  function decode
    input Integer bytes[:];
    input Layout info;
    input Integer p;
    output Real values[info.rows,info.cols];
  protected
    Integer code,width=info.width,component=info.component,step=info.stride,rows=info.rows,cols=info.cols;
    Boolean normalized=info.normalized;
    Real value;
  algorithm
    values:=zeros(rows,cols);
    for i in 1:rows loop
      for j in 1:cols loop
        code:=p+(i-1)*step+(j-1)*width;
        value:=B.unsignedValue(bytes,code,width);
        if component==5126 then value:=B.float32(value);
        elseif component==5120 or component==5122 then
          if value>=2.0^(width*8-1) then value:=value-2.0^(width*8); end if;
          if normalized then value:=max(-1,value/(2.0^(width*8-1)-1)); end if;
        elseif normalized then
          value:=value/(2.0^(width*8)-1);
        end if;
        values[i,j]:=value;
      end for;
    end for;
  end decode;
  function readAccessor
    input Integer bytes[:];
    input AssetDocument doc;
    input Integer accessor;
    output Real values[:,:];
  protected
    Layout l=accessorLayout(doc,accessor);
  algorithm
    values:=decode(bytes,l,l.first);
  end readAccessor;

  impure function readFileAccessor "Read only the selected embedded accessor from disk"
    input String path;
    input AssetDocument doc;
    input Integer accessor;
    output Real values[:,:];
  protected
    Layout l=accessorLayout(doc,accessor);
  algorithm
    values:=decode(FileIO.readRange(path,l.first-1,(l.rows-1)*l.stride+l.cols*l.width),l,1);
  end readFileAccessor;

  function entry "One-based object index within a top-level table"
    input AssetDocument doc;
    input String table;
    input Integer index;
    output Integer row=J.item(doc.json,J.member(doc.json,1,table),index);
  end entry;

  function refField "A glTF index becomes one-based in Modelica. Zero denotes an absent member."
    input J.Document json;
    input Integer row;
    input String path,table;
    output Integer index=0;
  protected
    Integer p=J.member(json,row,path);
  algorithm
    if p<>0 then
      index:=1+J.natural(json,p);
      assert(index<=J.count(json,J.member(json,1,table)),"Invalid glTF reference to "+table);
    end if;
  end refField;

  function refArray "Ordered indices, preserving joint, root and child order"
    input J.Document json;
    input Integer row;
    input String path,table;
    output Integer indices[:];
  protected
    Integer list=J.member(json,row,path),n=J.count(json,list);
    Integer p=list+1,limit=J.count(json,J.member(json,1,table));
  algorithm
    indices:=fill(0,n);
    for i in 1:n loop
      indices[i]:=1+J.natural(json,p);
      assert(indices[i]<=limit,"Invalid glTF reference to "+table);
      p:=json.after[p];
    end for;
  end refArray;

  function vecField "Finite coordinates, factors and column-major matrices"
    input J.Document json;
    input Integer row;
    input String path;
    input Real fallback[:];
    output Real values[size(fallback,1)]=fallback;
  protected
    Integer list=J.member(json,row,path),p=list+1;
  algorithm
    if list==0 then return; end if;
    assert(J.count(json,list)==size(fallback,1),"Invalid glTF component count in "+path);
    for i in 1:size(fallback,1) loop
      values[i]:=J.realValue(json,p);
      p:=json.after[p];
    end for;
  end vecField;

  record Catalog
    Integer scene,lights;
  end Catalog;

  function catalogInfo
    input J.Document json;
    input Integer row=1;
    output Catalog catalog;
  algorithm
    catalog.scene:=refField(json,row,"scene","scenes");
    catalog.lights:=J.member(json,row,"extensions.KHR_lights_punctual.lights");
  end catalogInfo;

  record Scene
    String name;
    Integer nodes[:];
  end Scene;

  function sceneInfo
    input J.Document json;
    input Integer row;
    output Scene scene;
  algorithm
    scene.name:=J.stringValue(json,J.member(json,row,"name"),"");
    scene.nodes:=refArray(json,row,"nodes","nodes");
  end sceneInfo;

  record Node
    String name;
    Integer children[:],mesh,skin,light,instances;
    Real translation[3],rotation[4],scale[3],matrix[16];
    Boolean hasMatrix;
  end Node;

  function nodeInfo "Quaternions are xyzw. The matrix replaces TRS when present."
    input J.Document json;
    input Integer row;
    output Node node;
  algorithm
    node.name:=J.stringValue(json,J.member(json,row,"name"),"");
    node.children:=refArray(json,row,"children","nodes");
    node.mesh:=refField(json,row,"mesh","meshes");
    node.skin:=refField(json,row,"skin","skins");
    node.light:=refField(json,row,"extensions.KHR_lights_punctual.light","extensions.KHR_lights_punctual.lights");
    node.instances:=J.member(json,row,"extensions.EXT_mesh_gpu_instancing.attributes");
    node.translation:=vecField(json,row,"translation",{0,0,0});
    node.rotation:=vecField(json,row,"rotation",{0,0,0,1});
    node.scale:=vecField(json,row,"scale",{1,1,1});
    node.matrix:=vecField(json,row,"matrix",{1,0,0,0,0,1,0,0,0,0,1,0,0,0,0,1});
    node.hasMatrix:=J.member(json,row,"matrix")<>0;
  end nodeInfo;

  record Skin
    String name;
    Integer joints[:],skeleton,inverseBindMatrices;
  end Skin;

  function skinInfo
    input J.Document json;
    input Integer row;
    output Skin skin;
  algorithm
    skin.name:=J.stringValue(json,J.member(json,row,"name"),"");
    skin.joints:=refArray(json,row,"joints","nodes");
    skin.skeleton:=refField(json,row,"skeleton","nodes");
    skin.inverseBindMatrices:=refField(json,row,"inverseBindMatrices","accessors");
  end skinInfo;

  record Mesh
    String name;
    Integer primitives;
  end Mesh;

  function meshInfo
    input J.Document json;
    input Integer row;
    output Mesh mesh;
  algorithm
    mesh.name:=J.stringValue(json,J.member(json,row,"name"),"");
    mesh.primitives:=J.member(json,row,"primitives");
  end meshInfo;

  record Primitive
    Integer attributes,indices,material,mode;
  end Primitive;

  function primitiveInfo "Read attribute and index references independently for every primitive"
    input J.Document json;
    input Integer row;
    output Primitive primitive;
  algorithm
    primitive.attributes:=J.member(json,row,"attributes");
    primitive.indices:=refField(json,row,"indices","accessors");
    primitive.material:=refField(json,row,"material","materials");
    primitive.mode:=J.natural(json,J.member(json,row,"mode"),4);
  end primitiveInfo;

  record Material
    String name,alphaMode;
    Boolean doubleSided,unlit;
    Real alphaCutoff,baseColorFactor[4],metallicFactor,roughnessFactor,emissiveFactor[3],emissiveStrength;
    Real clearcoat,clearcoatRoughness,sheenColor[3],sheenRoughness;
    Integer baseColorTexture,metallicRoughnessTexture,emissiveTexture,normalTexture,occlusionTexture;
  end Material;

  function materialInfo "Texture fields retain tokens for textureInfo, including KHR_texture_transform"
    input J.Document json;
    input Integer row;
    output Material m;
  algorithm
    m.name:=J.stringValue(json,J.member(json,row,"name"),"");
    m.alphaMode:=J.stringValue(json,J.member(json,row,"alphaMode"),"OPAQUE");
    m.doubleSided:=J.booleanValue(json,J.member(json,row,"doubleSided"),false);
    m.unlit:=J.member(json,row,"extensions.KHR_materials_unlit")<>0;
    m.alphaCutoff:=J.realValue(json,J.member(json,row,"alphaCutoff"),0.5);
    m.baseColorFactor:=vecField(json,row,"pbrMetallicRoughness.baseColorFactor",{1,1,1,1});
    m.metallicFactor:=J.realValue(json,J.member(json,row,"pbrMetallicRoughness.metallicFactor"),1);
    m.roughnessFactor:=J.realValue(json,J.member(json,row,"pbrMetallicRoughness.roughnessFactor"),1);
    m.emissiveFactor:=vecField(json,row,"emissiveFactor",{0,0,0});
    m.emissiveStrength:=J.realValue(json,J.member(json,row,"extensions.KHR_materials_emissive_strength.emissiveStrength"),1);
    m.clearcoat:=J.realValue(json,J.member(json,row,"extensions.KHR_materials_clearcoat.clearcoatFactor"),0);
    m.clearcoatRoughness:=J.realValue(json,J.member(json,row,"extensions.KHR_materials_clearcoat.clearcoatRoughnessFactor"),0);
    m.sheenColor:=vecField(json,row,"extensions.KHR_materials_sheen.sheenColorFactor",{0,0,0});
    m.sheenRoughness:=J.realValue(json,J.member(json,row,"extensions.KHR_materials_sheen.sheenRoughnessFactor"),0);
    m.baseColorTexture:=J.member(json,row,"pbrMetallicRoughness.baseColorTexture");
    m.metallicRoughnessTexture:=J.member(json,row,"pbrMetallicRoughness.metallicRoughnessTexture");
    m.emissiveTexture:=J.member(json,row,"emissiveTexture");
    m.normalTexture:=J.member(json,row,"normalTexture");
    m.occlusionTexture:=J.member(json,row,"occlusionTexture");
  end materialInfo;

  record TextureInfo
    Integer index,texCoord,transformCoord;
    Real offset[2],scale[2],rotation,normalScale,strength;
  end TextureInfo;

  function textureInfo
    input J.Document json;
    input Integer row;
    output TextureInfo tex;
  algorithm
    tex.index:=refField(json,row,"index","textures");
    tex.texCoord:=J.natural(json,J.member(json,row,"texCoord"),0);
    tex.transformCoord:=J.natural(json,J.member(json,row,"extensions.KHR_texture_transform.texCoord"),tex.texCoord);
    tex.offset:=vecField(json,row,"extensions.KHR_texture_transform.offset",{0,0});
    tex.scale:=vecField(json,row,"extensions.KHR_texture_transform.scale",{1,1});
    tex.rotation:=J.realValue(json,J.member(json,row,"extensions.KHR_texture_transform.rotation"),0);
    tex.normalScale:=J.realValue(json,J.member(json,row,"scale"),1);
    tex.strength:=J.realValue(json,J.member(json,row,"strength"),1);
  end textureInfo;

  record Texture
    Integer source,webp,sampler;
  end Texture;

  function textureSourceInfo "Prefer the WebP source when the host provides that codec"
    input J.Document json;
    input Integer row;
    output Texture tex;
  algorithm
    tex.source:=refField(json,row,"source","images");
    tex.webp:=refField(json,row,"extensions.EXT_texture_webp.source","images");
    tex.sampler:=refField(json,row,"sampler","samplers");
  end textureSourceInfo;

  record Sampler
    Integer magFilter,minFilter,wrapS,wrapT;
  end Sampler;

  function samplerInfo
    input J.Document json;
    input Integer row;
    output Sampler sampler;
  algorithm
    sampler.magFilter:=J.natural(json,J.member(json,row,"magFilter"),9729);
    sampler.minFilter:=J.natural(json,J.member(json,row,"minFilter"),9987);
    sampler.wrapS:=J.natural(json,J.member(json,row,"wrapS"),10497);
    sampler.wrapT:=J.natural(json,J.member(json,row,"wrapT"),10497);
  end samplerInfo;

  record Image
    Integer bufferView;
    String uri,mimeType;
  end Image;

  function imageInfo "Keep external references separate from encoded images in the binary chunk"
    input J.Document json;
    input Integer row;
    output Image image;
  algorithm
    image.bufferView:=refField(json,row,"bufferView","bufferViews");
    image.uri:=J.stringValue(json,J.member(json,row,"uri"),"");
    image.mimeType:=J.stringValue(json,J.member(json,row,"mimeType"),"");
  end imageInfo;

  function readImage "Return a PNG, JPEG or WebP payload unchanged for the host image codec"
    input Integer bytes[:];
    input AssetDocument doc;
    input Integer index;
    output Integer encoded[:];
  protected
    Image image=imageInfo(doc.json,entry(doc,"images",index));
    BufferView v=bufferViewInfo(doc.json,entry(doc,"bufferViews",image.bufferView));
  algorithm
    assert(doc.binaryStart>0 and v.buffer==1 and v.byteLength>0 and v.byteOffset<=doc.binaryLength-v.byteLength,
      "Invalid glTF image range");
    encoded:=bytes[doc.binaryStart+v.byteOffset:doc.binaryStart+v.byteOffset+v.byteLength-1];
  end readImage;

  record Light
    String kind;
    Real color[3],intensity,range,innerConeAngle,outerConeAngle;
  end Light;

  function lightInfo "KHR_lights_punctual uses a missing range for unlimited illumination"
    input J.Document json;
    input Integer row;
    output Light light;
  algorithm
    light.kind:=J.stringValue(json,J.member(json,row,"type"),"");
    light.color:=vecField(json,row,"color",{1,1,1});
    light.intensity:=J.realValue(json,J.member(json,row,"intensity"),1);
    light.range:=J.realValue(json,J.member(json,row,"range"),0);
    light.innerConeAngle:=J.realValue(json,J.member(json,row,"spot.innerConeAngle"),0);
    light.outerConeAngle:=J.realValue(json,J.member(json,row,"spot.outerConeAngle"),0.7853981633974483);
  end lightInfo;
end GLB;
