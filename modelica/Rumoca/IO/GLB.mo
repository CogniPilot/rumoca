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

  record AssetDocument "Indexed scene metadata and binary chunk bounds"
    J.Document json;
    Integer binaryStart,binaryLength;
    annotation(Documentation(info="<html>
<p>Keep the indexed JSON chunk together with the binary chunk location and length. In a memory
buffer, <code>binaryStart</code> is a one-based position. A missing binary chunk leaves the
initial position at zero.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Pass the complete GLB byte array. The first chunk must contain JSON. The reader checks the
container length and locates the optional binary chunk. Use
<a href=\"modelica://Rumoca.IO.GLB.entry\">entry</a> to follow references into indexed
tables.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Supply one-based mesh and primitive numbers and an exact semantic such as POSITION. The
result is a one-based accessor index for
<a href=\"modelica://Rumoca.IO.GLB.readAccessor\">readAccessor</a>. A missing semantic raises
an assertion.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Use this file-backed reader when you need the JSON index and binary ranges first. Fetch a
particular dense attribute later with
<a href=\"modelica://Rumoca.IO.GLB.readFileAccessor\">readFileAccessor</a>.</p>
</html>"));
  end metadata;

  record BufferView "Byte range and stride within a glTF buffer"
    Integer buffer,byteOffset,byteLength,byteStride;
    annotation(Documentation(info="<html>
<p>The buffer reference is one-based. Offset, length and stride count bytes. A stride of zero
lets the accessor layout derive the spacing from the component size and width of each
element.</p>
</html>"));
  end BufferView;

  function bufferViewInfo "Read a view’s buffer reference and byte layout"
    input J.Document json;
    input Integer row;
    output BufferView view;
  algorithm
    view.buffer:=refField(json,row,"buffer","buffers");
    view.byteOffset:=J.natural(json,J.member(json,row,"byteOffset"),0);
    view.byteLength:=J.natural(json,J.member(json,row,"byteLength"),0);
    view.byteStride:=J.natural(json,J.member(json,row,"byteStride"),0);
    annotation(Documentation(info="<html>
<p>Pass the JSON token returned by <a href=\"modelica://Rumoca.IO.GLB.entry\">entry</a> for a
bufferViews item. Missing offset and stride fields default to zero. Use
<a href=\"modelica://Rumoca.IO.GLB.accessorLayout\">accessorLayout</a> to check the complete
byte range before decoding.</p>
</html>"));
  end bufferViewInfo;

  record Accessor "Element shape and component encoding"
    Integer bufferView,byteOffset,count,componentType;
    String kind;
    Boolean normalized;
    annotation(Documentation(info="<html>
<p>The count gives the number of elements. For a VEC3 accessor each element has three
components, so count 12 represents 36 scalars. The byte offset is relative to the selected
buffer view.</p>
</html>"));
  end Accessor;

  function accessorInfo "Read the declared format of an accessor"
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
    annotation(Documentation(info="<html>
<p>Read an accessor object token to obtain its element kind, component type and count. The
normalized flag defaults to false. This metadata step does not check whether the payload fits
in the view.</p>
</html>"));
  end accessorInfo;

  record Layout "Checked byte layout and output matrix dimensions"
    Integer first,rows,cols,width,stride,component;
    Boolean normalized;
    annotation(Documentation(info="<html>
<p>The first byte index is one-based. Rows count elements and columns count components per
element. Width is the byte count of one component and stride is the byte distance between
consecutive rows.</p>
</html>"));
  end Layout;
  function accessorLayout "Validate an embedded dense accessor before reading it"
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
    annotation(Documentation(info="<html>
<p>Use a one-based accessor number. The reader checks that a nonempty dense array fits in the
embedded buffer view. A tightly packed VEC3 of binary32 values has three columns, width 4 and
stride 12 bytes.</p>
</html>"));
  end accessorLayout;

  function decode "Convert strided component bytes to a Real matrix"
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
    annotation(Documentation(info="<html>
<p>Start at byte p of the supplied buffer. Use the layout’s first index for a whole file or 1
for a slice beginning at the first component. Each output row holds one decoded element.
Normalized integer components are scaled during conversion.</p>
</html>"));
  end decode;
  function readAccessor "Read one dense attribute from an in-memory GLB"
    input Integer bytes[:];
    input AssetDocument doc;
    input Integer accessor;
    output Real values[:,:];
  protected
    Layout l=accessorLayout(doc,accessor);
  algorithm
    values:=decode(bytes,l,l.first);
    annotation(Documentation(info="<html>
<p>Supply the complete GLB buffer and its parsed document. The result is a Real matrix with
one row per element. A position attribute stored as VEC3 gives three columns. Use
<a href=\"modelica://Rumoca.IO.GLB.attribute\">attribute</a> to find its accessor number.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Use a document indexed from the same file. The read spans the first component through the
last row, including any interleaved bytes. Only the selected components appear in the output
matrix.</p>
</html>"));
  end readFileAccessor;

  function entry "One-based object index within a top-level table"
    input AssetDocument doc;
    input String table;
    input Integer index;
    output Integer row=J.item(doc.json,J.member(doc.json,1,table),index);
    annotation(Documentation(info="<html>
<p>Convert a one-based table index into a JSON token. For example,
<code>entry(doc,&quot;nodes&quot;,1)</code> identifies the first node object. Pass that token
and <code>doc.json</code> to <a href=\"modelica://Rumoca.IO.GLB.nodeInfo\">nodeInfo</a>.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Supply an object token, field path and target table. A stored reference of 0 resolves to
the first entry, while an absent member returns 0. References beyond the table raise an
assertion.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>The input path identifies an array of references. Each is checked against the target table
and converted to a one-based index. Preserve the order when associating skin joints with their
matrices.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>The fallback vector determines the required number of components and supplies their values
when the field is missing. For a 4 by 4 matrix pass sixteen entries in column order.</p>
</html>"));
  end vecField;

  record Catalog "Default scene and punctual light table"
    Integer scene,lights;
    annotation(Documentation(info="<html>
<p>The default scene is a one-based reference. The lights field instead holds a JSON token for
the punctual-light array. Check each for zero before following it.</p>
</html>"));
  end Catalog;

  function catalogInfo "Locate scene and lighting metadata at the document root"
    input J.Document json;
    input Integer row=1;
    output Catalog catalog;
  algorithm
    catalog.scene:=refField(json,row,"scene","scenes");
    catalog.lights:=J.member(json,row,"extensions.KHR_lights_punctual.lights");
    annotation(Documentation(info="<html>
<p>By default the lookup starts at the root token. The result identifies a default scene if
one was specified and locates the optional punctual-light array. Use
<a href=\"modelica://Rumoca.IO.GLB.sceneInfo\">sceneInfo</a> to inspect the chosen scene.</p>
</html>"));
  end catalogInfo;

  record Scene "Scene label and ordered root node references"
    String name;
    Integer nodes[:];
    annotation(Documentation(info="<html>
<p>The node list contains one-based roots in source order. Follow each node’s children to
traverse the hierarchy. A missing scene name yields an empty label.</p>
</html>"));
  end Scene;

  function sceneInfo "Read the roots of a glTF scene"
    input J.Document json;
    input Integer row;
    output Scene scene;
  algorithm
    scene.name:=J.stringValue(json,J.member(json,row,"name"),"");
    scene.nodes:=refArray(json,row,"nodes","nodes");
    annotation(Documentation(info="<html>
<p>Use a scene object token from <a href=\"modelica://Rumoca.IO.GLB.entry\">entry</a>. Resolve
each returned root number against the nodes table before calling
<a href=\"modelica://Rumoca.IO.GLB.nodeInfo\">nodeInfo</a>.</p>
</html>"));
  end sceneInfo;

  record Node "Local transform and references to scene components"
    String name;
    Integer children[:],mesh,skin,light,instances;
    Real translation[3],rotation[4],scale[3],matrix[16];
    Boolean hasMatrix;
    annotation(Documentation(info="<html>
<p>Inspect <code>hasMatrix</code> before composing the local transform. The rotation field
follows glTF vector-first order {x,y,z,w}. Reorder it before passing it to a scalar-first
quaternion interface.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>If a matrix is present, use its sixteen column-major values. Otherwise, missing
translation, rotation and scale default to zero, the identity quaternion {0,0,0,1} and unit
scale respectively.</p>
</html>"));
  end nodeInfo;

  record Skin "Ordered joints and optional bind data"
    String name;
    Integer joints[:],skeleton,inverseBindMatrices;
    annotation(Documentation(info="<html>
<p>Keep joint order unchanged when pairing node references with inverse bind matrices. The
optional skeleton root points to a node. The inverse bind reference points to an accessor.</p>
</html>"));
  end Skin;

  function skinInfo "Resolve skeleton and joint references for a skin"
    input J.Document json;
    input Integer row;
    output Skin skin;
  algorithm
    skin.name:=J.stringValue(json,J.member(json,row,"name"),"");
    skin.joints:=refArray(json,row,"joints","nodes");
    skin.skeleton:=refField(json,row,"skeleton","nodes");
    skin.inverseBindMatrices:=refField(json,row,"inverseBindMatrices","accessors");
    annotation(Documentation(info="<html>
<p>Read a skin object token. A zero inverse bind reference means the field was absent. When
present, pass the one-based reference to
<a href=\"modelica://Rumoca.IO.GLB.readAccessor\">readAccessor</a> to retrieve the matrix
rows.</p>
</html>"));
  end skinInfo;

  record Mesh "Mesh label and primitive array token"
    String name;
    Integer primitives;
    annotation(Documentation(info="<html>
<p>The primitives field is the JSON token of an array. Use
<a href=\"modelica://Rumoca.IO.JSON.count\">count</a> to get the number of entries and read
them in order. The name can be empty.</p>
</html>"));
  end Mesh;

  function meshInfo "Locate the primitives belonging to one mesh"
    input J.Document json;
    input Integer row;
    output Mesh mesh;
  algorithm
    mesh.name:=J.stringValue(json,J.member(json,row,"name"),"");
    mesh.primitives:=J.member(json,row,"primitives");
    annotation(Documentation(info="<html>
<p>Supply the object token for one mesh. Use
<a href=\"modelica://Rumoca.IO.JSON.item\">item</a> with the returned primitives token and a
one-based position to select a primitive for
<a href=\"modelica://Rumoca.IO.GLB.primitiveInfo\">primitiveInfo</a>.</p>
</html>"));
  end meshInfo;

  record Primitive "Geometry, material references and drawing mode"
    Integer attributes,indices,material,mode;
    annotation(Documentation(info="<html>
<p>Attributes is a JSON object token. Indices and material are one-based references, with zero
for absence. The mode is the original glTF drawing mode and defaults to 4 for triangles.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Each primitive in a mesh may use different attributes, material and index data. Resolve
those fields for each row. An absent index reference gives zero even when the primitive has
position data.</p>
</html>"));
  end primitiveInfo;

  record Material "Surface factors, texture tokens and alpha settings"
    String name,alphaMode;
    Boolean doubleSided,unlit;
    Real alphaCutoff,baseColorFactor[4],metallicFactor,roughnessFactor,emissiveFactor[3],emissiveStrength;
    Real clearcoat,clearcoatRoughness,sheenColor[3],sheenRoughness;
    Integer baseColorTexture,metallicRoughnessTexture,emissiveTexture,normalTexture,occlusionTexture;
    annotation(Documentation(info="<html>
<p>The four base colour factors include alpha. The emissive factor has three components.
Texture fields identify JSON objects so a texture can carry its own coordinate transform.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Missing base colour factors default to four ones and emissive factors to three zeros.
Opaque is the default alpha mode. Pass nonzero texture tokens to
<a href=\"modelica://Rumoca.IO.GLB.textureInfo\">textureInfo</a> to read their coordinate
settings.</p>
</html>"));
  end materialInfo;

  record TextureInfo "Material texture binding and coordinate transform"
    Integer index,texCoord,transformCoord;
    Real offset[2],scale[2],rotation,normalScale,strength;
    annotation(Documentation(info="<html>
<p>Index identifies a texture, while texCoord selects a coordinate set. The transform can
override that set. Apply the two-component scale and offset separately from the scalar
normal-map scale.</p>
</html>"));
  end TextureInfo;

  function textureInfo "Read the coordinate mapping for a texture binding"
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
    annotation(Documentation(info="<html>
<p>Use a texture object reference from a material. Without a transform extension the
coordinate set is unchanged, the offset is zero, both scale factors are one and rotation is
zero.</p>
</html>"));
  end textureInfo;

  record Texture "Image alternatives and sampler reference"
    Integer source,webp,sampler;
    annotation(Documentation(info="<html>
<p>The primary source and optional WebP alternative refer to images. The sampler refers to a
separate table that describes filtering and wrapping. A zero reference indicates absence.</p>
</html>"));
  end Texture;

  function textureSourceInfo "Prefer the WebP source when the host provides that codec"
    input J.Document json;
    input Integer row;
    output Texture tex;
  algorithm
    tex.source:=refField(json,row,"source","images");
    tex.webp:=refField(json,row,"extensions.EXT_texture_webp.source","images");
    tex.sampler:=refField(json,row,"sampler","samplers");
    annotation(Documentation(info="<html>
<p>Inspect both image references before choosing a codec. The function returns the available
references and leaves format selection and image decoding to the host.</p>
</html>"));
  end textureSourceInfo;

  record Sampler "Numeric texture filter and wrapping settings"
    Integer magFilter,minFilter,wrapS,wrapT;
    annotation(Documentation(info="<html>
<p>Magnification and minification filters and the two coordinate wrapping modes are stored as
numeric glTF constants. Pass these codes to a renderer that interprets the corresponding
sampler settings.</p>
</html>"));
  end Sampler;

  function samplerInfo "Resolve filtering and coordinate wrapping defaults"
    input J.Document json;
    input Integer row;
    output Sampler sampler;
  algorithm
    sampler.magFilter:=J.natural(json,J.member(json,row,"magFilter"),9729);
    sampler.minFilter:=J.natural(json,J.member(json,row,"minFilter"),9987);
    sampler.wrapS:=J.natural(json,J.member(json,row,"wrapS"),10497);
    sampler.wrapT:=J.natural(json,J.member(json,row,"wrapT"),10497);
    annotation(Documentation(info="<html>
<p>Supply a sampler object token. Missing magnification and minification filters use 9729 and
9987 respectively. Each missing wrap setting uses 10497 for repeat.</p>
</html>"));
  end samplerInfo;

  record Image "Embedded image reference or external location"
    Integer bufferView;
    String uri,mimeType;
    annotation(Documentation(info="<html>
<p>A nonzero buffer view identifies embedded bytes. A URI describes a separate reference. Use
the MIME type to select a decoder when processing a payload.</p>
</html>"));
  end Image;

  function imageInfo "Keep external references separate from encoded images in the binary chunk"
    input J.Document json;
    input Integer row;
    output Image image;
  algorithm
    image.bufferView:=refField(json,row,"bufferView","bufferViews");
    image.uri:=J.stringValue(json,J.member(json,row,"uri"),"");
    image.mimeType:=J.stringValue(json,J.member(json,row,"mimeType"),"");
    annotation(Documentation(info="<html>
<p>Read the image object before requesting its bytes. An absent buffer view gives zero and a
missing URI gives an empty string. The metadata lookup does not fetch external files.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Pass a one-based image index and the complete original buffer. The returned octets cover
the embedded image view. The host still needs an image codec to turn them into pixels.</p>
</html>"));
  end readImage;

  record Light "Punctual light colour, intensity and cone settings"
    String kind;
    Real color[3],intensity,range,innerConeAngle,outerConeAngle;
    annotation(Documentation(info="<html>
<p>Use the light kind to interpret the intensity and any spot cone angles. The colour has
three components. A range of zero represents an omitted range in this record.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Read a punctual-light object token. The default colour is white, the intensity is 1 and the
default outer spot angle is π/4 radians. An absent range gives zero for the host to interpret
as unlimited.</p>
</html>"));
  end lightInfo;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.IO.GLB.parse\">parse</a> for a complete binary glTF 2.0
buffer or <a href=\"modelica://Rumoca.IO.GLB.metadata\">metadata</a> to inspect a file without
loading all mesh bytes. References are one-based with zero for absence. Dense embedded
accessors are supported. External buffers, sparse accessors and image decoding require other
tools.</p>
</html>"));
end GLB;
