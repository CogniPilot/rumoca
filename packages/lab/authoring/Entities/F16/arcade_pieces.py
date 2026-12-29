"""Original decorative pieces for the optional arcade flight match.
Low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use.
"""
from math import cos, sin, pi

import bpy
from airframe_mesh import material, node, panel, rod, section_strip


def shell(name, stations, finish, parent, sides=16):
    rings = [[(x,r*cos(j*2*pi/sides),r*sin(j*2*pi/sides)) for j in range(sides)]
             for x,r in stations]
    section_strip(name,rings,finish,parent)


def sidewinder(white, grey, dark, amber):
    body = node("AIM9X",(0,0,0))
    shell("Case",[(-1.46,.052),(-1.43,.070),(-1.32,.079),(1.09,.079),(1.18,.076)],white,body)
    shell("Forebody",[(1.17,.077),(1.34,.070),(1.385,.060)],grey,body)
    glass=material("Smoke lens",(.035,.063,.055),.63,.16)
    shell("Nose lens",[(1.38,.059),(1.41,.053),(1.43,.031),(1.436,.006)],glass,body)
    shell("Tail ring",[(-1.478,.054),(-1.446,.072),(-1.385,.075)],grey,body)
    shell("Bell",[(-1.482,.049),(-1.46,.050)],dark,body)
    for x, width, color in [(-1.31,.018,grey),(-.59,.057,amber),(.12,.012,grey),
                            (.54,.045,amber),(1.02,.016,grey),(1.32,.018,dark)]:
        r=.072 if x>1.2 else .080
        shell("Band",[(x,r),(x+width,r)],color,body)
    for i in range(4):
        a=(i+.5)*pi/2
        sn,cs=sin(a),cos(a)
        for name,finish,points in [
            ("Swept tail",grey,[(-1.39,.07),(-1.34,.24),(-1.22,.24),(-.968,.07)]),
            ("Tail tip",white,[(-1.34,.237),(-1.33,.257),(-1.24,.257),(-1.22,.237)]),
            ("Front vane",grey,[(.91,.07),(.964,.17),(1.05,.17),(1.162,.07)])]:
            panel(name,[(x,cs*r,sn*r) for x,r in points],.009,finish,body,(0,-sn,cs))
        rod("Root fillet",(-1.404,cs*.075,sn*.075),(-.959,cs*.075,sn*.075),.013,white,body,8)
    return body


def rail(grey, dark):
    base=node("Pylon",(0,0,0))
    panel("Shoe",[(-.78,0,.077),(.81,0,.077),(.68,0,.14),(-.68,0,.14)],
          .12,dark,base,(0,1,0))
    # The saddle sits aft of the leading edge flap at either station.
    panel("Wing fitting",[(-.71,0,.13),(.31,0,.13),(-.405,0,.335),(-.755,0,.335)],
          .084,grey,base,(0,1,0))
    for sign in (-1,1):
        rod("Side runner",(-.665,.053*sign,.10),(.69,.053*sign,.10),.013,grey,base,10)
        for x in (-.62,-.44,-.26):
            rod("Side stud",(x,.042*sign,.193),(x,.049*sign,.193),.014,dark,base,10)
    return base


def gun(grey,dark):
    port=node("Cannon",(0,0,0))
    shell("Shroud",[(-.16,.041),(-.042,.042),(-.018,.040),(-.012,.038)],dark,port,32)
    shell("Mouth",[(-.016,.039),(-.011,.037)],grey,port,32)
    shell("Recess",[(-.013,.036),(-.010,.0355)],dark,port,32)
    for i in range(6):
        a=i*pi/3
        y,z=.024*cos(a),.024*sin(a)
        rod("Lip",(-.012,y,z),(0,y,z),.010,grey,port,16)
        rod("Port",(-.002,y,z),(.0005,y,z),.007,dark,port,16)
    return port


def cannon_round(dark, trail):
    """Stylised projectile shared by the game and the library card."""
    body = node("CannonRound", (0, 0, 0))
    copper = material("Copper jacket", (.76, .295, .108), .82, .28)
    brass = material("Gold trim", (.90, .55, .19), .79, .26)
    steel = material("Burnished steel", (.25, .33, .41), .86, .27)
    red = material("Vermilion enamel", (.75, .049, .014), .24, .31)

    def profile(name, finish, *points):
        shell(name, [(x*.001, r*.001) for x, r in points], finish, body, 32)

    profile("Jacket", copper, (-49.8, 7.4), (-49.7, 7.9), (-48, 8.8), (-45, 9),
            (-10, 9), (7, 9), (12, 8.95), (16, 8.8), (21, 8.48), (24, 8.16))
    profile("Heel", steel, (-50, 7.0), (-49.9, 7.65), (-49, 8.46), (-46.5, 9.02),
            (-45, 9.08), (-44.8, 8.86))
    profile("Tracer recess", dark, (-50.08, 5.85), (-50.02, 6.0))
    profile("Tracer core", trail, (-50.15, 3.45), (-50.12, 3.6))
    profile("Belt", steel, (-42, 8.96), (-41.75, 9.23), (-41.4, 9.32),
            (-26, 9.32), (-25.65, 9.23), (-25.4, 8.96))
    for x, width in [(-40.7, 1.3), (-38.4, 7.2), (-30.2, 1.3), (-28, 1.3)]:
        profile("Raised trim", brass, (x, 9.29), (x+.2, 9.63), (x+width-.2, 9.63),
                (x+width, 9.29))
    profile("Painted band", red, (7, 8.96), (7.18, 9.08), (13.82, 9), (14, 8.86))
    profile("Rim", brass, (14, 8.88), (14.2, 9), (15.6, 8.94), (15.8, 8.79))
    profile("Seam", dark, (23, 8.10), (23.2, 8.32), (24.32, 8.23), (24.52, 8.05))
    profile("Cap", steel, (24.45, 8.1), (24.65, 8.21), (26.2, 8.03),
            (30, 7.52), (35, 6.68), (41, 5.4), (47, 3.79), (52.55, 2.03),
            (53.84, 1.47), (54.45, .95), (54.7, .46), (54.74, .16))
    return body


def export_pieces(path):
    bpy.ops.object.select_all(action="SELECT")
    bpy.ops.object.delete(use_global=False)
    white=material("Porcelain grey",(.70,.726,.70),.14,.42)
    grey=material("Dark nickel",(.21,.235,.23),.61,.44)
    dark=material("Carbon",(.012,.014,.014),.12,.68)
    amber=material("Safety stripe",(.89,.47,.035),.12,.55)
    trail=material("Tracer light",(1,.49,.089),emission=5)
    round_body=cannon_round(dark, trail)
    streak=node("Tracer",(0,0,0))
    shell("Streak",[(-4.5,.002),(-.22,.034),(.02,.014)],trail,streak,8)
    for root,_ in [sidewinder(white,grey,dark,amber),rail(grey,dark),gun(grey,dark),
                   round_body,streak]:
        parts=list(root.children)
        if len(parts)>1:
            with bpy.context.temp_override(active_object=parts[0],selected_editable_objects=parts):
                bpy.ops.object.join()
        parts[0].name=root.name+"Mesh"
        root["notice"]=__doc__.strip().splitlines()[-1]
    bpy.ops.export_scene.gltf(filepath=str(path),export_format="GLB",export_yup=True,export_extras=True)
