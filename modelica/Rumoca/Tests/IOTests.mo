within Rumoca.Tests;
model IOTests "Byte-buffer readers, stored zlib output and DEFLATE input"
  import B=Rumoca.IO.Bytes;
  import N=Rumoca.IO.NumPy;
  import J=Rumoca.IO.JSON;
  import Rumoca.IO.Deflate.inflate;
  import Rumoca.IO.Deflate.zlibStored;
protected
  function checkHeader "Read a little-endian Fortran-order array from its bytes"
    input Integer data[:];
    output Boolean ok;
  protected
    Integer fields[:]=B.asciiOctets("{'descr': '<i2', 'fortran_order': True, 'shape': ( 2, 2 ), }");
    Integer bytes[:]=cat(1,{147,78,85,77,80,89,1,0,118,0},fields,fill(32,117-size(fields,1)),{10},data);
    N.Header h=N.info(bytes);
    Integer values[:]=N.readInteger(bytes);
  algorithm
    assert(h.first==129 and h.fortranOrder and h.count==4 and h.dtype=="<i2","Incorrect NumPy metadata");
    assert(size(h.shape,1)==2 and max(abs(h.shape-{2,2}))==0,"Incorrect NumPy shape");
    ok:=max(abs(values-{-2,300,0,1}))==0;
  end checkHeader;

  function checkGLB "Follow an instanced mesh, a skin and a material through the same JSON index"
    import G=Rumoca.IO.GLB;
    input Integer metadata[:];
    output Boolean ok;
  protected
    Integer pad=mod(4-mod(size(metadata,1),4),4),n=size(metadata,1)+pad;
    Integer bytes[:]=cat(1,{103,108,84,70,2,0,0,0,mod(n+40,256),div(n+40,256),0,0,
      mod(n,256),div(n,256),0,0,74,83,79,78},metadata,fill(32,pad),{12,0,0,0,66,73,78,0,255,0,128,64,0,0,0,0,137,80,78,71});
    G.AssetDocument doc=G.parse(bytes);
    G.Catalog catalog=G.catalogInfo(doc.json);
    G.Scene scene=G.sceneInfo(doc.json,G.entry(doc,"scenes",catalog.scene));
    G.Node node=G.nodeInfo(doc.json,G.entry(doc,"nodes",scene.nodes[1]));
    G.Skin skin=G.skinInfo(doc.json,G.entry(doc,"skins",node.skin));
    G.Mesh mesh=G.meshInfo(doc.json,G.entry(doc,"meshes",node.mesh));
    G.Primitive triangle=G.primitiveInfo(doc.json,J.item(doc.json,mesh.primitives,1));
    G.Material paint=G.materialInfo(doc.json,G.entry(doc,"materials",triangle.material));
    G.TextureInfo tex=G.textureInfo(doc.json,paint.baseColorTexture);
    G.Texture source=G.textureSourceInfo(doc.json,G.entry(doc,"textures",tex.index));
    Integer image[:]=G.readImage(bytes,doc,source.source);
    Real color[:,:]=G.readAccessor(bytes,doc,G.attribute(doc,1,1,"COLOR_0"));
  algorithm
    assert(node.name=="Test" and node.children[1]==2 and not node.hasMatrix and node.rotation[4]==1,
      "Invalid GLB hierarchy or TRS defaults");
    assert(node.translation[1]==-1.25 and node.translation[3]==20 and node.scale[2]==1,"Invalid GLB coordinates");
    assert(G.refField(doc.json,node.instances,"TRANSLATION","accessors")==1 and skin.joints[1]==2,
      "Invalid GLB instances or joints");
    assert(triangle.mode==4 and triangle.indices==0 and paint.doubleSided and paint.unlit and paint.alphaMode=="MASK",
      "Invalid GLB primitive or material");
    assert(tex.offset[1]==0.25 and tex.scale[2]==1 and tex.transformCoord==1 and paint.emissiveStrength==2,
      "Invalid GLB texture transform or emission");
    assert(size(image,1)==4 and image[1]==137 and image[4]==71,"Invalid GLB image view");
    ok:=size(color,1)==1 and abs(color[1,3]-128/255)<1e-9;
  end checkGLB;
  constant Boolean validGLB=checkGLB(B.asciiOctets(
    "{\"asset\":{\"version\":\"2.0\"},\"scene\":0,\"scenes\":[{\"nodes\":[0]}],"+
    "\"nodes\":[{\"name\":\"Test\",\"children\":[1],\"translation\":[-1.25,0,2e1],\"mesh\":0,\"skin\":0,"+
    "\"extensions\":{\"EXT_mesh_gpu_instancing\":{\"attributes\":{\"TRANSLATION\":0}}}},{}],\"skins\":[{\"joints\":[1]}],"+
    "\"meshes\":[{\"primitives\":[{\"attributes\":{\"COLOR_0\":0},\"material\":0}]}],"+
    "\"materials\":[{\"alphaMode\":\"MASK\",\"doubleSided\":true,\"extensions\":{\"KHR_materials_unlit\":{},"+
    "\"KHR_materials_emissive_strength\":{\"emissiveStrength\":2}},\"pbrMetallicRoughness\":{\"baseColorTexture\":"+
    "{\"index\":0,\"texCoord\":1,\"extensions\":{\"KHR_texture_transform\":{\"offset\":[0.25,0]}}}}}],"+
    "\"textures\":[{\"source\":0}],\"images\":[{\"mimeType\":\"image/png\",\"bufferView\":1}],"+
    "\"accessors\":[{\"bufferView\":0,\"componentType\":5121,\"count\":1,\"type\":\"VEC4\",\"normalized\":true}],"+
    "\"buffers\":[{\"byteLength\":12}],\"bufferViews\":[{\"buffer\":0,\"byteLength\":8,\"byteStride\":8},"+
    "{\"buffer\":0,\"byteOffset\":8,\"byteLength\":4}]}"));

  function checkJSON
    input Integer bytes[:];
    output Boolean ok;
  protected
    J.Document doc=J.parse(bytes);
  algorithm
    ok:=J.natural(doc,J.field(doc,1,"count"))==1024 and J.natural(doc,J.field(doc,1,"missing"),7)==7;
  end checkJSON;

  function checkBlockBoundary "A full non-final block, one final octet and a checksum over both"
    input Integer octet;
    output Boolean ok;
  protected
    Integer bytes[:]=zlibStored(fill(octet,65536));
  algorithm
    assert(size(bytes,1)==65552 and max(abs(bytes[3:7]-{0,255,255,0,0}))==0,"Incorrect full block");
    assert(max(abs(bytes[65543:65548]-{1,1,0,254,255,octet}))==0,"Incorrect final block");
    ok:=max(abs(bytes[65549:65552]-{17,103,2,44}))==0;
  end checkBlockBoundary;
  constant Boolean validJSON=checkJSON(B.asciiOctets("{\"count\": 1024}"));
  constant Boolean validHeader=checkHeader({254,255,44,1,0,0,1,0});
  constant Integer expected[96]={if mod(i,5)==0 then mod(i,37) else mod(i,7) for i in 0:95};
  constant Integer fixed[64]={99,96,100,98,102,97,101,99,96,100,226,2,81,252,32,158,8,144,
    199,44,9,18,148,3,201,41,131,148,48,131,148,112,128,148,240,130,
    148,8,129,148,136,131,148,200,128,148,40,130,148,48,130,148,176,129,
    148,112,131,148,8,128,148,136,2,0};
  constant Integer dynamic[60]={21,202,209,10,0,17,20,132,97,199,65,34,173,68,82,82,218,247,
    127,199,221,255,106,154,153,207,136,85,231,131,17,155,136,135,214,255,
    166,139,241,240,189,16,133,68,72,129,52,200,132,108,200,133,8,36,
    64,50,164,66,198,7};
initial algorithm
  assert(validGLB,"GLB accessor normalization");
  assert(validJSON,"JSON integer or fallback");
  assert(validHeader,"Incorrect NumPy integer payload");
  assert(max(abs(inflate({1,4,0,251,255,0,13,10,255},4)-{0,13,10,255}))==0,"Stored binary octets changed");
  assert(max(abs(inflate(fixed,96)-expected))==0,"Invalid fixed Huffman output");
  assert(max(abs(inflate(dynamic,96)-expected))==0,"Invalid dynamic Huffman output");
  assert(max(abs(zlibStored({0,13,10,255})-{120,1,1,4,0,251,255,0,13,10,255,1,62,1,23}))==0,
    "Invalid stored block or Adler-32 trailer");
  assert(max(abs(zlibStored(fill(0,0))-{120,1,1,0,0,255,255,0,0,0,1}))==0,"Invalid empty zlib stream");
  assert(checkBlockBoundary(37),"Incorrect checksum across stored blocks");
  annotation(Documentation(info="<html>
<p>The NumPy fixture represents a 2 by 2 little-endian integer array in Fortran order. Its
first payload byte is 129 and the expected flat values are {−2,300,0,1}. The other checks
follow indexed JSON and GLB data and exercise a DEFLATE block boundary.</p>
</html>"));
end IOTests;
