"""Controls stay individually addressable after the static panels have been batched."""
from math import cos, pi, sin
from airframe_mesh import material, panel, rod
from cockpit import box, conduit, display_surface, label


def key_name(number):
    return f"DeckKey{number:03d}"


def legend(number, text, position, size, ink, hull):
    tag = label(text, position, size, ink, hull)
    tag.name = f"DeckLegend{number:03d}"
    return tag


def screw(x, y, z, trim, dark, hull):
    rod("Captured screw", (x+.003,y,z), (x,y,z), .0034, trim, hull, 12)
    rod("Recess", (x-.0002,y-.0019,z-.0011), (x-.0002,y+.0019,z+.0011), .00055, dark, hull, 6)


def option(hull, number, y, z, horizontal, frame, key, marks):
    b, c = (.020,.018) if horizontal else (.017,.020)
    box("OSB pocket", (3.050,y,z), (.012,b+.005,c+.005), frame, hull, radius=.004)
    box(key_name(number), (3.041,y,z), (.014,b,c), key, hull, radius=.0032)
    # Fine translucent insert around the cap, driven by the same lamp as the key.
    rows = []
    for a in (0,1):
        dy, dz = b*.31-a*.0013,c*.31-a*.0013
        rows.append([(3.0337,y+u*dy,z+v*dz) for u,v in [(1,1),(-1,1),(-1,-1),(1,-1)]])
    from airframe_mesh import mesh
    mesh(f"DeckLegend{number:03d}", rows[0]+rows[1],
         [(i,(i+1)%4,4+(i+1)%4,4+i) for i in range(4)], marks, hull)


def multifunction_display(hull, name, y, housing, glass, key, trim, marks):
    box(name+" casting", (3.105,y,.780), (.092,.281,.284), housing, hull, radius=.019)
    box(name+" inset screen surround", (3.060,y,.780), (.010,.233,.235), trim, hull, radius=.010)
    vertices = [(3.051,y+side*.106,.780+height*.108) for side,height in
                [(1,-1),(1,1),(-1,1),(-1,-1)]]
    display_surface(name,vertices,[(0,0),(0,1),(1,1),(1,0)],glass,hull)
    # Twenty option select buttons, numbered clockwise from the upper left.
    start = 1 if y>0 else 21
    for i in range(5):
        off = (i-2)*.039
        for edge,(l,h) in enumerate([(-off,.126),(-.126,-off),(off,-.126),(.126,off)]):
            option(hull,start+edge*5+i,y+l,.780+h,edge%2==0,housing,key,marks)
    for side in (-1,1):
        for edge in (-1,1):
            screw(3.045,y+side*.125,.780+edge*.128,trim,housing,hull)
        for z, caption in [(.683,"CON" if side<0 else "BRT"),(.878,"SYM" if side<0 else "GAIN")]:
            label(caption,(3.047,y+side*.125,z),.006,marks,hull)


def integrated_panel(hull, housing, key, marks, trim, glass):
    box("Integrated control panel flange",(3.095,0,.927),(.086,.311,.191),trim,hull,radius=.023)
    box("Integrated control panel face",(3.050,0,.928),(.032,.305,.179),housing,hull,radius=.016)
    for col, caption in enumerate(("COM1","COM2","IFF","LIST","A-A","A-G")):
        y, z = .110-col*.044,.990
        rod("Selector collar",(3.037,y,z),(3.025,y,z),.020,trim,hull)
        rod(key_name(41+col),(3.026,y,z),(3.015,y,z),.0165,key,hull,24)
        legend(41+col,caption,(3.014,y,z),.008,marks,hull)
    captions = ["1","2","3","RCL","4","5","6","ENTR","7","8","9","0"]
    for i,text in enumerate(captions):
        y,z = .084-i%4*.056,.951-i//4*.034
        box("Key well",(3.032,y,z),(.009,.049,.031),trim,hull,radius=.004)
        box(key_name(47+i),(3.021,y,z),(.023,.042,.025),key,hull,radius=.005)
        legend(47+i,text,(3.009,y,z),.014 if len(text)==1 else .0095,marks,hull)
    for i,caption in enumerate(("SYM","BRT","GAIN","CONT")):
        y,z = (.130 if i<2 else -.130),.944-(i%2)*.065
        rod(key_name(59+i),(3.023,y,z-.019),(3.023,y,z+.019),.013,trim,hull,18)
        for k in range(8):
            box("Wheel serration",(3.010,y,z+.005*k-.0175),(.004,.017,.0019),key,hull,radius=.0006)
        label(caption,(3.032,y,z-.026),.0064,marks,hull)
    for i,text in enumerate(("WARN RESET","SEQ")):
        y = .053 if i==0 else -.053
        box(key_name(63+i),(3.024,y,.853),(.025,.078,.017),key,hull,radius=.004)
        legend(63+i,text,(3.011,y,.853),.008,marks,hull)
    for side in (-1,1):
        for height in (.851,1.003):
            screw(3.030,side*.142,height,trim,housing,hull)
    box("Data display housing",(3.087,-.294,.967),(.050,.188,.065),trim,hull,radius=.010)
    box("Data display recessed glass",(3.058,-.294,.968),(.010,.174,.054),glass,hull,radius=.006)
    display_surface("DataDisplay",[(3.052,-.294+u*.082,.968+v*.023)
                    for u,v in [(1,-1),(1,1),(-1,1),(-1,-1)]],
                    [(0,0),(0,1),(1,1),(1,0)],glass,hull)
    box("Caution annunciator housing",(3.092,.343,.967),(.055,.166,.060),housing,hull,radius=.008)
    for i,caption in enumerate(("MASTER","FUEL","GEAR")):
        y=.392-.049*i
        box(f"DeckLamp{i:03d}",(3.062,y,.967),(.008,.045,.029),glass,hull,radius=.004)
        label(caption,(3.057,y,.967),.0085,marks,hull)
    box("Receiver bezel",(3.085,.206,.967),(.055,.089,.081),housing,hull,radius=.008)
    rod("Receiver scope mask",(3.059,.206,.967),(3.053,.206,.967),.038,trim,hull,36)
    rod("Receiver phosphor",(3.054,.206,.967),(3.051,.206,.967),.033,glass,hull,36)
    for i in range(8):
        a=i*pi/4
        rod("Receiver tick",(3.05,.206+.027*sin(a),.967+.027*cos(a)),
            (3.05,.206+.032*sin(a),.967+.032*cos(a)),.00062,marks,hull,6)

def console_bank(hull, side, housing, trim, key, marks, yellow):
    cx,cy = (2.946,.416) if side>0 else (2.860,-.418)
    box("Console instrument tray",(cx,cy,.504),(.219,.176,.022),trim,hull,radius=.007)
    captions = ("GEAR","BRAKE","FLAPS","CAN","ENG","SAS","HDG","ALT") if side>0 else (
        "VHF","UHF","LIST","NAV","HOLD","HUD","TEST","DIM")
    for i,caption in enumerate(captions):
        px,py = cx+.074-i//2*.049,cy+.039-(i%2)*.078
        number=77+i+(0 if side>0 else 8)
        trim_color = yellow if side>0 and i in (0,4) else trim
        box("Console engraving plate",(px,py,.516),(.047,.076,.004),housing,hull,radius=.002)
        rod("Switch ring",(px-.006,py,.518),(px-.006,py,.521),.014,trim_color,hull,16)
        rod(key_name(number),(px-.006,py,.520),(px-.006,py,.543),.011,key,hull,16)
        tag=legend(number,caption,(px+.013,py,.519),.010,marks,hull)
        tag.rotation_euler=(0,0,pi/2)
        for offset in (-.032,.032):
            rod("Switch board fastener",(px,py+offset,.518),(px,py+offset,.521),.0026,trim,hull,8)
    if side>0:
        for py in (.492,.486):
            conduit("Gear switch guard",[(2.967,py,.513),(2.967,py,.575),
                (2.919,py,.576),(2.906,py,.531)],.004,yellow,hull)


def pedestal(hull, links, housing, key, marks, trim, glass, pointer):
    # Backing strips for the auxiliary instruments around the recessed ADI.
    for side,text in [(1,"AOA"),(-1,"VVI")]:
        y=side*.111
        box(text+" body",(3.077,y,.602),(.071,.053,.161),housing,hull,radius=.008)
        box(text+" glass",(3.039,y,.600),(.010,.035,.117),glass,hull,radius=.006)
        label(text,(3.037,y,.671),.009,marks,hull)
        count = 16 if side>0 else 12
        for k in range(count+1):
            z = .551 + .098*k/count
            major = k%2==0
            box("Scale index",(3.033,y+side*(.011 if major else .013),z),
                (.001,.010 if major else .006,.0012),marks,hull,radius=.0003)
            if major:
                value = int(2.5*k-5) if side>0 else k-6
                label(str(value),(3.032,y-side*.006,z),.0068,marks,hull)
        carriage = links["IncidencePointer" if side>0 else "ClimbPointer"]
        panel(text+" index",[(3.032,y+side*a,.600+b) for a,b in
              ((.004,0),(.016,.004),(.020,.004),(.020,-.004),(.016,-.004))],
              .0018,pointer,carriage,(1,0,0))
        for i in range(2):
            z=.409+i*.057
            rod("Encoder skirt",(3.056,y,z),(3.045,y,z),.022,trim,hull,20)
            rod(key_name(93+i+(0 if side>0 else 2)),(3.046,y,z),(3.02,y,z),.015,key,hull,20)
            label((("HDG","MODE") if side>0 else ("QTY","CRS"))[i],(3.019,y,z),.0083,marks,hull)
    for y in (-.143,-.01,.01,.143):
        for z in (.695,.834):
            screw(3.037,y,z,trim,housing,hull)
