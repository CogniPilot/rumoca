"""Gear doors and wells for the F-16 exterior."""
from mathutils import Vector

from airframe_mesh import material, mesh, panel, rod


def door(name, points, finish, interior, fittings, parent):
    # The outer skin follows the belly. A second recessed perimeter gives
    # the moving door a stiffened inner face and a softened outer edge.
    outline = [Vector(p) for p in points]
    center = sum(outline,Vector((0,0,0)))/len(outline)
    inset = [point.lerp(center,.12)+Vector((0,0,.064)) for point in outline]
    size = len(outline)
    shell = mesh(name,outline+inset,[tuple(reversed(range(size))),
        *((i,(i+1)%size,(i+1)%size+size,i+size) for i in range(size)),
        tuple(range(size,2*size))],finish,parent)
    shell.data.materials.append(interior)
    shell.data.polygons[-1].material_index = 1
    for i,a in enumerate(inset):
        b = inset[(i+1)%size]
        rod(name+" inner perimeter",a,b,.011,fittings,parent,8)
    for a,b in [(inset[1],inset[-2]),(inset[2],inset[-3])]:
        rod(name+" formed rib",a,b,.017,interior,parent,10)


def wheel_well(name, lip, ceiling, lining, fittings, parent):
    rim = [Vector(p) for p in lip]
    upper = [Vector((x,y,ceiling)) for x,y,_ in lip]
    count = len(rim)
    mesh(name+" inner shell",rim+upper,[tuple(range(count,2*count)),
        *((i,i+count,(i+1)%count+count,(i+1)%count) for i in range(count))],lining,parent)
    for i,point in enumerate(rim):
        rod(name+" gasket",point,rim[(i+1)%count],.016,fittings,parent,10)


def make_bays(body,links,skin,white,steel):
    lining = material("Wheel-well primer",(.37,.38,.34),.16,.54)
    seal = material("Door edge seal",(.10,.11,.115),.15,.71)
    nose = [(2.24,.24,-1.161),(2.12,.285,-1.169),(1.09,.285,-1.190),
            (.87,.18,-1.202),(.87,-.18,-1.202),(1.09,-.285,-1.190),
            (2.12,-.285,-1.169),(2.24,-.24,-1.161)]
    nose = [(x+.68,y,z) for x,y,z in nose]
    wheel_well("Nose wheel well",nose,-.86,lining,seal,body)
    door("Nose door",nose,skin,white,steel,links["NoseGearDoor"])
    main = [(.28,1.10,-.592),(.07,1.16,-.645),(-1.98,1.16,-.645),
            (-2.26,1.00,-.679),(-2.23,.69,-.746),(-2.02,.51,-.805),
            (-.14,.51,-.815),(.25,.67,-.746)]
    for side,label in ((1,"Left"),(-1,"Right")):
        points = [(x,side*y,z) for x,y,z in main]
        if side<0:
            points.reverse()
        wheel_well(label+" main wheel well",points,-.33,lining,seal,body)
        door(label+" main door",points,skin,white,steel,links["MainGearDoor"+label])
        for x in (-1.91,-1.25,-.54):
            rod(label+" wheel bay crossmember",(x,.54*side,-.35),(x,1.03*side,-.35),
                .032,white,body)
