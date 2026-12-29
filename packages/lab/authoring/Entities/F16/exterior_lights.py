"""Lens geometry for the F-16's position, strobe, and ground lights."""
from math import cos, pi, sin
from airframe_mesh import material, mesh, panel, rod, section_strip


def lamp_pair(name, y, door, lens, bezel, reflector, gasket):
    """One emissive surface per pair keeps each source on its own light bus."""
    z = -1.054
    def lip(x, w, h, r):
        corners = [(w-r,h-r),(-w+r,h-r),(-w+r,-h+r),(w-r,-h+r)]
        return [(x,y+u+r*cos(a),z+v+r*sin(a)) for j,(u,v) in enumerate(corners)
                for a in ((j+k/4)*pi/2 for k in range(5))]
    section_strip(name+" frame",[lip(*s) for s in [
        (3.154,.106,.051,.015),(3.176,.116,.058,.012),(3.241,.12,.059,.012),
        (3.256,.12,.059,.012),(3.26,.115,.056,.016)]],bezel,door)
    section_strip(name+" gasket",[lip(x,.112,.053,.018) for x in (3.258,3.262)],gasket,door)
    for i in range(12):
        x = 3.154+.007*i
        section_strip("Cooling fin",[lip(t,.121,.061,.008) for t in (x,x+.003)],bezel,door,False)
    vertices, faces = [], []
    for offset in (-.054,.054):
        yc = y+offset
        def ring(x,r):
            return [(x,yc+r*cos(a),z+r*sin(a)) for a in (i*pi/16 for i in range(32))]
        section_strip("Polished reflector rim",[ring(3.26,.051),ring(3.271,.051),
                      ring(3.273,.048)],reflector,door)
        begin = len(vertices)
        for x,r in ((3.28,.047),(3.282,.042),(3.279,.03),(3.274,.019),(3.274,.009)):
            vertices.extend(ring(x,r))
        for j in range(4):
            for i in range(32):
                a = begin+j*32+i
                b = begin+j*32+(i+1)%32
                faces.append((a,b,b+32,a+32))
        rod("Lamp socket",(3.272,yc,z),(3.283,yc,z),.012,bezel,door,16)
        rod("Lamp bulb",(3.28,yc,z),(3.289,yc,z),.007,reflector,door,12)
    for dy in (-.106,0,.106):
        for dz in (-.044,.044):
            rod("Frame screw",(3.26,y+dy,z+dz),(3.265,y+dy,z+dz),.005,reflector,door,6)
    mesh(name,vertices,faces,lens,door,smooth=True)


def recognition_lens(name, sign, lens, bezel, body):
    def at(x,y,z):
        return (x,sign*y,z)
    rod(name+" mount",at(3.387,.714,-.683),at(3.387,.766,-.683),.065,bezel,body)
    rod(name,at(3.387,.766,-.683),at(3.387,.787,-.683),.042,lens,body)
    panel(name+" fairing",[at(3.421,.772,-.685),at(3.336,.775,-.629),
        at(3.083,.75,-.68),at(3.336,.774,-.726)],.018,bezel,body,(0,sign,0))


def exterior_lights(body, links):
    red = material("Red position lens", (0.52, 0.016, 0.012), roughness=0.22)
    green = material("Green position lens", (0.012, 0.43, 0.12), roughness=0.22)
    white = material("Clear lamp lens", (0.66, 0.68, 0.62), roughness=0.20)
    housing = material("Lamp housing", (0.13, 0.14, 0.16), roughness=0.65)
    recognition_lens("InletPositionLeft",1,red,housing,body)
    recognition_lens("InletPositionRight",-1,green,housing,body)
    rod("TailPosition", (-7.387, 0, .963), (-7.446, 0, .963), 0.039, white, body)
    rod("TailStrobe", (-7.15, 0, 3.63), (-7.15, 0, 3.72), 0.052, white, body)
    door = links["NoseGearDoor"]
    panel("Lamp carrier",[(3.173,-.249,-1.095),(3.221,-.249,-1.095),
          (3.221,.249,-1.095),(3.173,.249,-1.095)],.051,housing,door)
    reflector = material("Headlamp reflector",(.52,.55,.58),.78,.22)
    enamel = material("Ground light housing",(.038,.043,.051),.30,.51)
    optics = material("Ground light optics",(.28,.34,.39),.52,.128)
    gasket = material("Lamp seal",(.012,.014,.018),.01,.68)
    for name,y in (("LandingLamp",-.125),("TaxiLamp",.125)):
        lamp_pair(name,y,door,optics,enamel,reflector,gasket)
