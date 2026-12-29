"""Fixed booms, split speed brakes and the base of the swept fin."""
from math import cos, sin, pi

from airframe_mesh import blend_sections, material, rod, section_strip


def rounded(x, radius, floor, crest):
    fillet = min(radius*.52,(crest-floor)*.25)
    corners = [(radius-fillet,crest-fillet),(-radius+fillet,crest-fillet),
               (-radius+fillet,floor+fillet),(radius-fillet,floor+fillet)]
    return [(x,y+fillet*cos(a),z+fillet*sin(a)) for i,(y,z) in enumerate(corners)
            for a in ((i+j/4)*pi/2 for j in range(5))]


def fin_fairing(body, coat, dark):
    outline = [(-7.391,.104,.654,.978),(-7.345,.138,.62,1.132),(-7.27,.155,.611,1.142),
               (-6.89,.172,.626,1.148),(-6.71,.179,.551,1.152),(-6.49,.189,.407,1.155),
               (-5.23,.204,.446,1.18),(-4.23,.186,.627,1.188),(-3.8,.165,.722,1.117),
               (-2.55,.075,.80,.91)]
    section_strip("Tail root and aft equipment fairing",
                  [rounded(*v) for v in blend_sections(outline,3)],coat,body)
    section_strip("Tail position bezel",[rounded(-7.408,.1,.663,.985),
                  rounded(-7.381,.108,.651,1.002)],dark,body)
    for side in (1,-1):
        rod("Rear aerial",(-7.321,side*.12,.963),(-6.879,side*.161,.955),.034,coat,body,12)
        rod("Aerial tip",(-7.337,side*.12,.963),(-7.287,side*.123,.962),.028,dark,body,12)
        for x in (-6.321,-6.19,-6.059):
            rod("Fairing vent",(x,side*.191,1.014),(x-.031,side*.191,.939),.009,dark,body,8)


def boom(side, body, coat, slope):
    # Upper surface follows the engine housing and rolls into the narrow
    # vertical wall alongside the all-moving tail. The last section is the
    # bearing face for the two clamshells.
    rows = []
    stations = [(-5.941,.505,1.117,.224,.164,-.126,-.063),
                (-5.49,.48,1.117,.313,.174,-.173,-.062),
                (-4.76,.469,1.117,.402,.192,-.221,-.06),
                (-4.44,.509,1.128,.46,.236,-.171,-.019),
                (-3.82,.573,1.146,.508,.268,-.068,.074),
                (-3.21,.651,1.151,.478,.261,.053,.101)]
    for x,inner,outer,high,top,low,bottom in blend_sections(stations):
        row = []
        def p(t,z):
            width = inner+(outer-inner)*t
            rise = slope*(outer-width)*min(1,max(0,(-x-3.22)/1.39))
            row.append((x,side*width,z+rise))
        for j in range(16):
            t = .966*j/15
            p(t,top+(high-top)*(1-t)**2)
        p(.991,top-.005)
        p(1,top-.018)
        p(1,bottom+.018)
        p(.991,bottom+.005)
        for j in range(15,-1,-1):
            t = .966*j/15
            p(t,bottom+(low-bottom)*(1-t)**2)
        rows.append(row)
    section_strip("Stabilator root fairing",rows,coat,body)


def leaf(side, s, part, coat, alloy, dark, slope):
    # The two flat inner faces almost touch when shut. The outer skins
    # converge at the trailing edge and fair into the fixed boom forward.
    def point(t,w,h):
        return -5.942-t,side*w,.056+(1.117-w)*slope+s*h
    rows = []
    for t,inner,outer,height in [(0,.589,1.116,.112),(.019,.592,1.116,.112),
                                  (.32,.603,1.11,.096),(.934,.629,1.056,.039),
                                  (1.113,.649,1.022,.021),(1.156,.677,.978,.015)]:
        def p(u,h):
            return point(t,inner+(outer-inner)*u,h)
        row = [p(.002,.003),p(.995,.003),p(1,.006),p(1,height*.88)]
        row += [p(u,height*(1+.39*(1-u)**2)) for u in (.98,.85,.69,.53,.37,.21,.05,.019)]
        rows.append(row)
    shape = section_strip("Split brake skin",rows,coat,part)
    shape.data.materials.append(alloy)
    for face in shape.data.polygons:
        if face.index>=2 and (face.index-2)%len(rows[0])==0:
            face.material_index=1
            face.use_smooth=False
    rod("Clamshell pivot",point(0,.622,.047),point(0,1.076,.047),.034,alloy,part)
    # Stamped interior lands and dark reliefs are on the inner face only.
    for w in (.677,.815,.967):
        rod("Pressed web",point(.063,w,.003),point(1.055,w,.003),.0055,alloy,part,8)
    for w in (.741,.895):
        for t in (.129,.278,.447,.619,.814,.989):
            radius=.035 if t<.8 else .026
            rod("Brake web recess",point(t,w,.0031),point(t,w,.0019),radius,dark,part,16)
    for t in (.081,.378,.728,1.064):
        rod("Brake rib",point(t,.663,.003),point(t,.995,.003),.005,alloy,part,10)
        for w in (.673,.816,.978):
            rod("Web rivet",point(t,w,.002),point(t,w,-.002),.011,dark,part,8)


def tail_hardware(body, links, upper, lower, dark, slope):
    alloy = material("Anodized brake web",(.184,.194,.19),.48,.47)
    fin_fairing(body,upper,dark)
    for side in (1,-1):
        suffix = "" if side > 0 else "Right"
        boom(side,body,upper,slope)
        leaf(side,1,links["SpeedBrakeUpper"+suffix],upper,alloy,dark,slope)
        leaf(side,-1,links["SpeedBrakeLower"+suffix],lower,alloy,dark,slope)
        # The thin canted ventral fins grow directly out of the belly.
        rows = []
        for y,z,fore,aft,width in [(.424,-.340,-2.45,-4.29,.058),(.511,-.49,-2.75,-4.311,.051),
                                    (.754,-.922,-3.605,-4.489,.024),(.782,-.967,-3.668,-4.467,.013)]:
            rows.append([(fore+(aft-fore)*t,side*(y+width*j),z) for t,j in
                         [(0,0),(.06, .56),(.34,1),(.98,.23),(1,0),(.98,-.23),(.34,-1),(.06,-.56)]])
        section_strip("Ventral fin",rows,lower,body)
