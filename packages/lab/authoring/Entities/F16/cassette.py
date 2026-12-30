"""Portable stereo cassette player and wired foam headphones, in cockpit metres."""
from math import cos, sin, pi
from contextlib import contextmanager

import bpy

from airframe_mesh import material, mesh, rod, section_strip
from cockpit import box, cabin_material, conduit, label


def point(u,v,h):
    # The player lies on the starboard shelf, with its keys towards the seat.
    return (2.321-u,-.415-v,.494+h)


@contextmanager
def component(hull, name, centre=(0,0,0)):
    """One selectable object per part, preserving all its finishes and a local pivot."""
    before = set(hull[0].children)
    yield
    parts = sorted((p for p in hull[0].children if p not in before),key=lambda p:p.name)
    root = parts[0]
    if len(parts)>1:
        with bpy.context.temp_override(active_object=root,selected_editable_objects=parts):
            bpy.ops.object.join()
    root.name = "DeckTape"+name
    root["tape_origin"] = point(*centre)


def key(hull, i, x, dark, ivory, orange):
    name = ["Previous","Play","Next","Stop","Pause"][i]
    with component(hull,name,(x,-.061,.036)):
        box("Piano key",point(x,-.061,.034),(.026,.027,.018),dark,hull,radius=.0025)
        for k in (-1,0,1):
            box("Grip",point(x,-.071+k*.0017,.043),(.019,.0006,.0007),dark,hull,radius=.0003)
        def mark(u,v,w,h):
            box("Key legend",point(x+u,v-.058,.0432),(w,h,.00045),ivory,hull,radius=.0001)
        if i==3:
            mark(0,0,.009,.009)
        elif i==4:
            for offset in (-.003,.003):
                mark(offset,0,.003,.01)
        else:
            d = -1 if i==0 else 1
            for dx in ([0] if i==1 else [-.004,.004]):
                w=.0065 if i==1 else .0039
                tri=[point(x+dx+u*d,-.058+v,.0435) for u,v in [(-w,-.006),(w,0),(-w,.006)]]
                mesh("Arrow",tri,[(0,1,2) if d==1 else (0,2,1)],orange if i==1 else ivory,hull)
        if i==1:
            box("Play key stripe",point(x,-.0745,.036),(.021,.001,.003),orange,hull,radius=.0003)


def reel(hull, right, black, chrome, ivory):
    x=.031 if right else -.031
    with component(hull,"TakeUp" if right else "Supply",(x,.012,.043)):
        def disk(name,r,low,high,mat,steps=36):
            rod(name,point(x,.012,low),point(x,.012,high),r,mat,hull,steps)
        disk("Polished hub",.0207,.041,.0422,chrome,48)
        disk("Tape core",.0085,.0422,.043,black)
        disk("Spindle",.0048,.043,.0433,chrome,12)
        disk("Pivot recess",.0028,.0433,.0436,black,12)
        for i in range(6):
            a=i*pi/3
            rod("Drive tooth",point(x+.0071*cos(a),.012+.0071*sin(a),.042),
                point(x+.0071*cos(a),.012+.0071*sin(a),.0434),.0014,ivory,hull,8)
        for i in range(3):
            a=i*2*pi/3
            pts=[point(x+r*cos(a+t),.012+r*sin(a+t),.04247)
                 for r,t in [(.011,-.25),(.017,-.38),(.018,.05),(.016,.36),(.011,.27)]]
            mesh("Reel cutout",pts,[(0,1,2,3,4)],black,hull)
        box("Timing mark",point(x+.015,.0118,.0427),(.008,.001,.00032),ivory,hull,radius=.0001)


def band(hull,black,metal):
    # Spring steel headband with a rubber crown and telescoping sliders.
    def hoop(name,start,end,r,thickness,w,mat):
        rows=[]
        for i in range(33):
            a=start+(end-start)*i/32
            rows.append([point(.169+(r+dr)*sin(a),.013+(r+dr)*cos(a),.027+z)
                         for dr,z in [(-thickness,-w),(thickness,-w),(thickness,w),(-thickness,w)]])
        section_strip(name,rows,mat,hull,False)
    hoop("Headband",-1.66,1.66,.074,.0011,.005,metal)
    hoop("Crown",-1.17,1.17,.074,.0023,.006,black)
    for s in (-1,1):
        x=.169+s*.065
        box("Slider",point(.169+s*.074,.006,.027),(.007,.02,.012),black,hull,radius=.002)
        conduit("Swivel",[point(.169+s*.074,.01,.026),point(.169+s*.071,-.033,.026),
                          point(x,-.044,.026),point(x,-.044,.016)],.003,black,hull)


def headphones(hull, black, alloy):
    foam = cabin_material("Open cell earpad foam","fleece",.047,relief=1.35)
    # The orange pads are deliberately distinct from the cockpit cushions.
    color=foam.node_tree.nodes.get("Principled BSDF").inputs["Base Color"]
    foam.node_tree.links.remove(color.links[0])
    color.default_value=(1,.309,.008,1)
    band(hull,black,alloy)
    for side in (-1,1):
        x=.169+side*.054
        def profile(r,h,a):
            return point(x+side*(.57*r*sin(a)-.82*h),-.043+r*cos(a),.021+.82*r*sin(a)+.57*h)
        def disc(name,rows,mat):
            section_strip(name,[[profile(r,h,i*pi/24) for i in range(48)] for r,h in rows],mat,hull)
        disc("Driver housing",[(.006,-.015),(.018,-.01),(.021,-.006),(.023,.003)],black)
        disc("Chrome ring",[(.021,-.006),(.0215,-.0055),(.022,-.004)],alloy)
        disc("Orange foam",[(.022,-.003),(.025,0),(.0255,.007),(.024,.012),(.02,.016),(.011,.017),(.002,.016)],foam)
        conduit("Earphone wire",[point(x,-.044,.014),point(x,-.067,.005),point(.179,-.084,.004),
                 point(.122,-.087,.006),point(.089,-.071,.005)],.00145,black,hull)
    coil = [point(.112+.018*cos(i*.28),-.026+.031*sin(i*.28),.009+i*.00024) for i in range(75)]
    conduit("Audio lead",[point(.089,-.071,.005),*coil,point(.102,.005,.014),point(.1,.05,.043),
            point(.078,.077,.072),point(.054,.071,.067),point(.054,.06,.045)],.0017,black,hull)
    rod("Phones jack",point(.054,.06,.024),point(.054,.06,.043),.006,alloy,hull)
    rod("Phones plug",point(.054,.06,.035),point(.054,.06,.059),.0047,black,hull)
    for i in range(4):
        z=.05+.002*i
        rod("Cable grip",point(.054,.06,z),point(.054,.06,z+.001),.0054,black,hull,12)


def cassette(hull):
    alloy = material("Brushed silver deck",(.52,.53,.51),.52,.28)
    silver = material("Spun aluminium reels",(.71,.69,.64),.53,.24)
    dark = material("Tape door gasket",(.009,.012,.015),.12,.42)
    keys = material("Transport key caps",(.029,.034,.04),.18,.32)
    orange = material("Play marker",(.98,.32,.018),.04,.46)
    ivory = material("Transport lettering",(.8,.76,.69),.14,.44)
    glass = material("Smoked cassette window",(.12,.185,.206),.08,.136,alpha=.21)
    lamp = material("Playback light",(.095,.023,.004),.06,.32)
    with component(hull,"Radio"):
        def plate(name,x,y,h,w,l,t,finish):
            box(name,point(x,y,h),(w,l,t),finish,hull,radius=min(t*.35,.003))
        plate("Anti skid mat",0,-.006,.002,.175,.146,.006,dark)
        plate("Battery compartment",0,0,.016,.161,.126,.025,alloy)
        plate("Case seam",0,0,.028,.1613,.1263,.002,dark)
        plate("Cassette door",0,.01,.034,.162,.106,.011,alloy)
        plate("Door trim",0,.012,.039,.134,.064,.003,dark)
        plate("Tape well",0,.012,.041,.127,.059,.001,keys)
        plate("Key bed",0,-.06,.02,.153,.033,.014,dark)
        for x in (-.031,.031):
            rod("Wound tape",point(x,.012,.041),point(x,.012,.0418),.025,dark,hull,48)
        for x in (-.076,.076):
            for y in (-.035,.057):
                rod("Case screw",point(x,y,.0394),point(x,y,.0401),.0017,keys,hull,10)
        for i in range(9):
            plate("Speaker grille",-.068+i*.004,-.03,.0397,.0016,.009,.00035,keys)
        for msg,x,y,size in [("STEREO",-.041,.053,.009),("AUTO REVERSE",.024,.052,.005),
                             ("RUMOCA",.039,-.029,.013),("A",-.0,.012,.008)]:
            tag=label(msg,point(x,y,.0419),size,ivory if msg=="A" else dark,hull)
            tag.rotation_euler=(0,0,-pi/2)
        headphones(hull,dark,alloy)
    with component(hull,"Glass"):
        box("Window",point(0,.012,.0446),(.131,.061,.0011),glass,hull,radius=.0003)
    with component(hull,"Light"):
        rod("Running",point(-.008,-.03,.039),point(-.008,-.03,.04),.003,lamp,hull)
    for right in (False,True):
        reel(hull,right,dark,silver,ivory)
    for i in range(5):
        key(hull,i,(i-2)*.029,keys,ivory,orange)
