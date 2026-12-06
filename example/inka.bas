10 rem"       ***inka***
20 rem"      (c) by bcspc
30 rem"          1985
31 rem"designed by pile & zombie
32 rem"  programmed  by zombie
33 rem"
34 rem"      thilo mahnig
35 rem"  a.d. stephansberg 56
36 rem"    5309 meckenheim
37 rem"   tel.:  02225/4721
38 rem"-------------------------
45 :
46 :
47 :
48 :
49 restore:r=rnd(-ti)
50 data 76,24,1,177,251,145,251,200,208,249,230,252,202,208,244,96,120,160,0,169
52 data 160,132,251,133,252,162,32,32,11,1,169,224,132,251,133,252,162,32,32,11
54 data 1,169,53,133,1,88,96:fori=264to310:readx:pokei,x:next:sys264
56 fori=710to730:readx:pokei,x:next
58 data 208,3,76,29,168,32,192,2,32,19,166,56,165,95,233,1,164,96,76,36,168
60 poke40996,197:poke40997,2:poke1,54
62 fori=43168to43170:readx:pokei,x:next
64 fori=704to709:readx:pokei,x:next
66 data 32,192,2,32,138,173,76,247,183
70 :
71 :
72 :
100 poke53280,7:poke53281,7
110 print"{clr}{blk}{dish}"chr$(142):rem h:ctrl+h
120 print
130 goto 2000
499 rem input
500 print:gosub 700
510 q=0:fori=1tolen(ii$):ifmid$(ii$,i,1)=" "thenq=i:i=len(ii$)
520 next:ifq=0thenv$=ii$:n$="":goto540
530 v$=left$(ii$,q-1):n$=mid$(ii$,q+1)
532 q1=0:fori=1tolen(n$):ifmid$(n$,i,1)=" "thenq1=i
534 next:ifq1=0theno$="":o=0:goto540
536 o$=mid$(n$,q1+1):n$=left$(n$,q1-1)
540 l=len(v$):v=0:fori=1to54:ifv$=left$(v$(i),l)thenv=i:i=54
550 next:ifv=0thenprint"Ich verstehe dein verb nicht!":goto500
560 ifright$(v$(v),1)="*"thenv=v-1:goto560
570 ifq=0thenn=0:return
580 l=len(n$):n=0:fori=1tomx:ifn$=left$(n$(i),l)thenn=i:i=mx
590 next:ifn=0thenprint"Ich verstehe dein Nomen nicht!":goto500
600 ifo$=""thenreturn
610 l=len(o$):o=0:fori=1tomx:ifo$=left$(n$(i),l)theno=i:i=mx
620 next:ifo=0thenprint"Ich verstehe dein Objekt nicht!":goto500
630 return
700 print:print"Was nun ? ";:i1$=ii$:ii$=""
710 print"<{left}";
720 getin$:ifin$=""then710
730 ifin$=chr$(20)andii$>""then770
740 ifin$=chr$(13)then780
750 if(in$<"@"orin$>"z")andin$<>" "orlen(ii$)>27then720
755 ifin$="@"then795
760 ii$=ii$+in$:printin$;:goto710
770 ii$=left$(ii$,len(ii$)-1):printin$;:goto710
780 :
785 ifii$=""then720
790 print:return
795 ii$=i1$:printchr$(141)"{up}{rght}{rght}{rght}{rght}{rght}{rght}{rght}{rght}{rght}{rght}"ii$;:goto710
999 rem sieh
1000 print"Herumliegende Gegenstaende:":f=0
1010 fori=1to23:ifn(i)=pandnf(i)<>pthenf=1:print"-";n$(i)
1020 next:iff=0thenprint"keine"
1030 ifn(46)=pandp<>14thenprint"Der Affe ist hier."
1050 print:print"Ausgaenge:";:restore 4900+p*100:x=.
1060 readx,e:printv$(abs(x))" ";:e(abs(x))=e:ifx>0then1060
1065 ifx=.thenprint"keine";
1070 print:return
1500 print"{down}{down}{down}"
1510 printtab(17)"{rvon}{rght}+"
1520 printtab(17)"{rvon}RIP"
1530 printtab(17)"{rvon}{rght} "
1540 printtab(17)"{rvon}{rght} "
1550 print"{down}{down}{down}Willst du nochmal spielen ?"
1560 getin$:ifin$=""then1560
1570 ifin$="j"thenprint"{clr}":run3000
1580 ifin$<>"n"then1560
1590 print"{clr}":end
1999 end
2000 print"{clr}";:poke53265,peek(53265)and239
2002 print"black croco software programming crew     presents: {down}    inka"
2003 fori=54272to54296:pokei,0:next
2005 print"   {CBM-P}{CBM-P}{CBM-P}{CBM-P} OL {CBM-P} {CBM-P}{CBM-P}{CBM-P}{CBM-P}{CBM-P}
2010 print"   l {cbm-p} m{cbm-g}{cbm-n}nnn{cbm-p} {cbm-p}{cbm-p}n
2020 print"   {CBM-N}{CBM-N}{CBM-N}{CBM-N}M   {CBM-G}{CBM-G}{CBM-G}{CBM-G}{CBM-G}
2030 print"   {cbm-n}{cbm-n}{shift-@}{cbm-n} {cbm-g}{cbm-n}mm{cbm-g}{cbm-y} {cbm-g}
2040 print"N{CBM-Y}{CBM-Y}{CBM-Y}  {CBM-N} {CBM-G}{CBM-N} M O{CBM-G}{CBM-G}
2050 print"{cbm-y}{cbm-y}{cbm-y}{cbm-y}{cbm-y}p{shift-@} {cbm-y}{cbm-y}  {cbm-y} {cbm-y}
2055 rem +++++++++-+++++++++-+++++++++-
2060 print"{down}{down}{down}    UI":print"    JK"
2065 restore30000:fori=0to62:readx:poke832+i,x:next:v=53248:pokev+39,0
2066 pokev+40,0:pokev+41,0:pokev+2,100:pokev+3,80:poke2041,15:poke2042,14
2067 pokev+16,2
2068 fori=0to62:readx:poke896+i,x:next:fori=0to62:readx:poke960+i,x:next
2070 poke2040,13:pokev,200:pokev+1,65:pokev+29,3:pokev+21,3:pokev+23,2
2080 si=54272:pokesi+24,15:pokesi+5,0:pokesi+6,240:pokesi+1,10
2100 printtab(10)"       {CBM-P}NM{CBM-P}
2110 printtab(10)"      nn nn{cbm-g}
2120 printtab(10)"     NN NNNM{CBM-P}
2130 print"{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}nnmnnn nnl{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}{cbm-p}"
2140 printtab(10)"   nozzpn nnnm
2150 printtab(10)"  NN    MNNN N
2160 printtab(10)"  o  op  pn n
2170 printtab(10)" N  O{CBM-D}{CBM-F}P  MN
2180 printtab(10)" {cbm-t}{cbm-t}{cbm-t}{cbm-t}{cbm-t}{cbm-t}{cbm-t}{cbm-t}{cbm-t}{cbm-t}
2190 poke53265,peek(53265)or16
2200 z=0:fori=90to0step-1:pokev+2,i:poke975+z,255:poke976-z,0:z=1-z
2210 pokesi+4,128+z:forn=1to20:nextn,i
2220 pokev+4,255:pokev+5,100:pokev+21,7
2230 fori=100to200:poke975+z,255:poke976-z,0:z=1-z:pokev+5,i:pokesi+4,128+z
2240 forn=1to20:nextn,i
2250 fori=80to0step-1:poke975+z,255:poke976-z,0:pokesi+4,128+z:z=1-z
2260 pokev+3,i:ifi<32thenpokesi+24,i/2
2265 forn=1to20:nextn,i
2270 pokesi+4,0:pokev+21,0
2280 print"{clr}{swlc}{down}{down}{down}{down}{down}{down}{down}{down}{down}Von Wenzel Borucki & Thilo Mahnig"
2290 poke198,0:wait198,1
2300 print"{clr}{swlc}{down}Das Spiel:":rem n:ctrl+n
2310 print"{CBM-Y}{CBM-Y}{CBM-Y}{CBM-Y}{CBM-Y}{CBM-Y}{CBM-Y}{CBM-Y}{CBM-Y}{CBM-Y}"
2320 print"{down}Du bist Anthony Wolf.
2330 print"{down}du wurdest mit dem fallschirm ueber dem"
2340 print"regenwald des amazonas abgeworfen."
2350 print"{down}finde{$a0}den{$a0}schatz{$a0}der{$a0}inka{$a0}!"
2360 print"{down}bringe ein zeichen des forschers, der"
2370 print"seine station irgendwo dort unten hat!"
2380 print"{down}hast du beide aufgaben erfuellt, so"
2390 print"mache ein weithin sichtbares signal, und";
2400 print"der hubschrauber wird dich wieder abho- len!"
2410 print"{down}druecke eine taste."
2420 poke198,0:wait198,1:geta$
3000 fl=22:dimfl%(fl):restore 3020
3005 print"{clr}{swlc}"
3010 dimv$(54):fori=1to54:readv$(i):next
3020 data n,s,o,w,no,nw,so,sw,nimm,gib,lege,schwimme,stuelpe,wirf,springe
3030 data schlage,toete*,schau,sieh*,betrachte*,gucke*,halte,inventur,liste*
3040 data ziehe,druecke*,gehe,stelle,krieche,krabble*,grabe,buddle*,schliesse
3050 data oeffne,binde,befestige*,klettere,hangle,wasche,schmiere,klebe*
3060 data bestreiche*,beschmiere*,save,load,quit,ende*,stop*,mache,entzuende*
3070 data warte,trage,*anziehe,ja
3100 mx=51:dimn$(mx),n(mx),nf(mx):fori=1tomx:readn$(i),n(i):nf(i)=n(i):next
3110 data machete,0,uhr,43,stein,-1,eimer,5,bananen,46,brille,38,topf,8
3120 data liane,-1,taschentuch,38,eier,42,gold,-1,schluessel,39,alles,-1
3130 data deckel,-1,tierkadaver,39,figur,50,schatz,-1,schaufel,26
3140 data fallschirm,0,stange,41,truhe,-1,geld,0,teller,30
3200 data baum,,bienen,11,inka,,toter,,hebel,,mestize,,wasserfall,
3210 data fluss,,steine,,indianer,,feuer,
3220 data skorpion,,honig,,einsiedler,,nest,,ast,,tempelportal,,spalt,
3230 data brunnen,,hoehle,,fels,,gebuesch,,affe,14,nische,,bruecke,
3240 data zelt,,staude,,seil,
3300 restore 3310:fori=1toint(rnd(1)*8)+1:readp:next:n(19)=p
3310 data 26,29,7,3,12,24,17,40
3320 kn$="kann ich nicht.":wd$="was denn ?":hn$="hab ich nicht."
3330 sn$="seh ich nicht.":ok$="ok."
4000 iffl%(18)=.orp=p1then4050
4010 print"der affe kommt dir nach.":p1=p:n(46)=p:fl%(18)=.
4050 fori=1to8:e(i)=.:next:print:goto4900+p*100:print
4100 gosub1000
4110 gosub4300:ifdthen1500
4120 gosub500:goto19900+100*v
4300 d=0
4310 ifnot(p>9andp<23andp<>18andn(12)=0andfl%(3)=0)then4322
4320 print:print"eine diebische elster stiehlt dir deinenschluessel.":n(12)=43
4322 ifnot(p>9andp<23andp<>18andn(2)=0andfl%(3)=0)then4330
4325 print:print"die elster stiehlt dir die uhr.":n(2)=43
4330 iffl%(2)=.then4340
4332 fl%(2)=fl%(2)-1
4335 iffl%(2)=.andp=9andn(3)thenprint"er setzt sich wieder hin.":n(3)=-1
4340 iffl%(4)=.then4350
4342 fl%(4)=fl%(4)-1:iffl%(4)>1thenprint"dir bleibt nicht viel zeit...":goto4350
4343 ifn(19)>-1then4348
4344 print"du wirst hinuntergeworfen.durch den"
4345 print"fallschirm wirst du gerettet:die india-"
4346 print"ner koennen nur fassungslos starren...":p=41:fl%(4)=0:fl%(22)=1:return
4348 print"die indianer werfen dich in den abgrund.":d=1
4350 if(p<10orp>23)andp<>43thenfl%(15)=0:goto4380
4355 iffl%(15)=-1then4380
4360 fl%(15)=fl%(15)-1:iffl%(15)=1thenprint"du hoerst ein geraeusch..."
4370 iffl%(15)then4380
4375 print"ein indianer stuerzt herbei und ueber-  waeltigt dich!":d=1
4380 iffl%(18)=.orfl%(19)=.then4400
4385 fl%(18)=fl%(18)-1
4400 ifp<>42then4420
4405 ifn(46)<>pandn(46)<>-1thenprint"der adler toetet dich.":d=1:return
4408 iffl%(20)then4420
4410 print"der adler toetet den affen.":fl%(20)=1:n(46)=-1
4420 iffl%(19)=.thenn(5)=46
4430 iffl%(21)thenfl%(21)=fl%(21)-1
4435 return
5000 data -1,3
5010 print"du stehst am flussufer, nahe bei einem  tosenden wasserfall."
5020 print"ein schmaler uferpfad fuehrt nordwaerts.";:goto4100
5100 data -4,1
5110 print"du bist in einer hoehle hinter dem was- serfall."
5120 iffl%(0)=0thenprint"ein indianer starrt dich boesartig an!"
5130 iffl%(0)thenprint"zwischen den felsen ist ein hebel."
5140 goto4100
5200 data 2,1,-5,4
5210 print"du stehst am flussufer. der uferpfad"
5220 print"weist den weg nach nordosten und sueden.";:goto4100
5300 data 8,3,-6,5
5310 print"du bist am flussufer. der fluss hat"
5320 print"einige steine herangespuelt.":goto4100
5400 data 7,4,-1,6
5410 print"vor dir steht ein brunnen. ein breit"
5420 print"grinsender mestize haelt dir ein schild vor die nase:"
5430 print">fuer abenteurer $10.-<":goto4100
5500 data 2,5,-1,7
5510 print"du bist im trockenen unterholz.":goto4100
5600 data 4,8,1,9,-2,6
5610 print"dein weg hat dich in die berge gefuehrt.";
5620 print"westlich ist ein hoehleneingang.":goto4100
5700 data -3,7
5710 print"du hast eine enge hoehle betreten."
5720 iffl%(1)thenprint"der eimer ist ueber dem skorpion.":goto5750
5730 print"vor deinen fuessen hockt ein etwa faust-";
5740 print"grosser skorpion,der im halbdunkel der  hoehle blaeulich schimmert."
5750 print"in einer nische entdeckst du einen topf honig."
5760 goto4100
5800 data 2,7,-1,12
5810 print"hier ist ein einsiedler."
5820 ifn(3)=-1thenprint"er sitzt auf einem stein."
5830 goto4100
5900 data -3,11
5910 print"du stehst im undurchsichtigen gestruepp"
5920 print"des lianenbewachsenen dschungels.":goto4100
6000 data 4,10,3,12,-1,15
6010 ifn(25)<>11then5910
6020 print"ein surrender bienenschwarm umschwaermt dich."
6030 ifn(36)=.thenprint"die bienen stuerzen sich auf den honig."
6040 goto4100
6100 data 2,9,4,11,-3,13
6110 goto5910
6200 data 1,17,5,18,6,16,-4,12
6210 goto5910
6300 data 2,10,-5,20
6310 ifn(46)<>14then5910
6320 print"ein affe gafft dich hungrig an...":goto4100
6400 data 2,11,-5,21
6410 goto5910
6500 data 1,21,-7,13
6503 iffl%(3)then6520
6505 print"eine elster sitzt auf einem ast eines"
6508 print"baumes.als sie dich sieht, fliegt sie   davon."
6510 goto5910
6520 print"die elster klebt mit ihren krallen am   ast fest.":goto5910
6600 data 2,13,6,21,-5,23
6610 goto5910
6700 data 8,13,1,23,-5,24
6710 print"du hast ein kleines dorf mit inkahuettenbetreten.":goto4100
6800 data 2,14,-3,20
6810 goto5910
6900 data 4,19,8,14,-3,21
6910 goto5910
7000 data 4,20,3,22,8,15,-7,17
7010 goto5910
7100 data 4,21,-3,23
7110 goto5910
7200 data 2,18,8,17,-3,24
7210 goto5910
7300 data 8,18,4,23,-7,25
7310 print"du stehst auf einem seicht bewaldeten"
7320 print"huegel.westlich ist dschungel,suedwest-"
7330 print"lich erblickst du ein inkadorf,suedoest-";
7340 print"lich ist eine wackelige haengebruecke.":goto4100
7400 data 6,24,-7,26
7410 print"du stehst auf einer schwankenden haenge-";
7415 print"bruecke. unter dir zuengeln die zischen-";
7420 print"den fluten des flusses dahin, der fuer"
7430 print"seinen goldgehalt beruehmt ist.":goto4100
7500 data 6,25,1,27,-2,29
7510 print"du bist am ufer des flusses.nordwestlich";
7520 print"ist eine bruecke.";:ifn(18)<>26thenprint:goto4100
7530 print"in den sand ist nach-","laessig eine schaufel gesteckt.":goto4100
7600 data -2,26
7610 print"hier, oberhalb der bruecke ist das was- ser seicht und klar.":goto4100
7700 data 0,0
7710 print"du stehst bis zur huefte im wasser.":goto4100
7800 data 1,26,8,31,-4,30
7810 print"du bist auf einem pfad vor einem zelt."
7820 print"das muss die behausung des forschers    sein!":goto4100
7900 data -3,29
7910 print"du bist in dem zelt des forschers.es ist";
7920 print"niemand hier.";:ifn(23)<>30thenprint:goto4100
7930 print"ein teller mit essen steht auf dem boden.":goto4100
8000 data -5,29
8010 print"du stehst auf einer felsigen hoehe vor"
8020 print"einem abgrund.tief unten siehst du den"
8030 print"tempel.in der felswand ist ein adler-   nest.":goto4100
8100 data -7,34
8110 print"du stehst an einer tiefen schlucht,an"
8120 print"deren boden du den inkatempel zu erken-"
8130 print"nen glaubst.":goto4100
8200 data 6,29,-2,34
8210 print"ein fast unsichtbarer pfad windet sich"
8220 print"durch das gestruepp.ich glaube nicht,"
8230 print"dass ich ihn wiederfinden wuerde.er "
8240 print"setzt sich nach norden und sueden fort.":goto4100
8300 data 1,33,-6,32
8310 print"du stehst vor einem tiefen abgrund."
8320 print"unten liegen skelette von opfern."
8325 iffl%(4)=.thenprint"bewaffnete inkas stehen um dich herum."
8340 goto4100
8400 data -4,36
8410 print"du bist am fuss des abgrunds.westlich   ist der tempel.":goto4100
8500 data -3,35
8510 print"vor dir ist das portal das tempels."
8520 print"davor liegt der tote forscher,auf seinem";
8530 print"gesicht ein schmerzverzerrter ausdruck.":iffl%(14)=.then4110
8540 print"der tempelportal ist offen.":goto4110
8600 data -6,4
8610 print"du stehst auf einem stein im fluss."
8620 iffl%(5)=.thenprint"der naechste stein ist ein gutes stueck entfernt."
8630 goto4100
8700 data 5,40,-3,39
8710 print"du bist am oestlichen flussufer."
8720 ifn(6)<>38andn(9)<>38then4100
8730 ifn(6)=38thenprint"eine zerschlagene brille ":ifn(9)=38thenprint"und ein"
8740 ifn(6)<>38thenprint"ein ";
8750 ifn(9)=38thenprint"blutiges taschentuch mit initialen"
8760 print"liegt auf dem boden.":
8770 goto4100
8800 data 0,0
8810 print"du bist in eine fallgrube geraten!"
8820 print"mit dir hier ist ein tierkadaver.";
8825 ifn(12)=39thenprint"{left} und","ein schluessel."
8827 ifn(12)<>39thenprint
8830 print"vom oberen rand starren dich einige hy- aenen an.":goto4100
8900 data -8,38
8910 iffl%(6)=.thenprint"du bist in voellig undurchdringlichem   gebuesch."
8920 iffl%(6)thenprint"du stehst im gestraeuch."
8930 goto4100
9000 data -8,40
9010 print"du bist unter einem abgrund.gerippe"
9020 print"liegen herum.":ifn(20)<>41then4100
9030 print"eine holzstange liegt zwischen den kno- chen.":goto4100
9100 data 0,0
9110 print"du haengst am seil an der felswand.":ifn(10)<>42then4100
9120 print"im horst sitzt ein adler, einige eier   ausbruetend.":goto4100
9200 data ,
9210 print"du sitzt auf dem baum.neben dir ist das"
9220 print"nest der elster.":ifn(2)=43thenprint"darin liegt eine uhr."
9230 iffl%(15)=-1thengoto4100
9240 print"ein indianer taucht unter dir auf, sieht";
9250 print"um sich und verschwindet wieder.":fl%(15)=-1:goto4100
9300 data ,
9310 print"du stehst in dem dreckigen wasser des   brunnens.":goto4100
9400 data ,
9410 print"du bist auf einer kleinen insel."
9420 print"die blaetter einer staude spenden dir   angenehmen schatten."
9425 ifn(5)=.thenfl%(19)=9
9430 ifn(21)<>45then4100
9440 print"die truhe steckt halb im sand.":goto4100
9500 data 0,0
9510 print"du sitzt in der spitze der staude."
9520 ifn(5)=46thenprint"ein busch bananen haengt zum greifen    nahe."
9530 goto4100
9600 data -2,48
9610 print"du bist im schatzraum des tempels!!!"
9620 iffl%(13)thenprint"durch einen spalt scheint licht herein."
9625 iffl%(13)thenprint"vor dem spalt ist eine nische."
9630 ifn(16)>-1then4100
9640 print"das licht wird durch die figur gebrochen";
9650 print"und strahlt auf eine bestimmte stelle.":goto4100
9700 data 1,54,-2,52
9710 iffl%(11)thenprint"die schlangen essen noch.":goto4100
9720 print"zwei koenigskobras verwehren dir den    weg.":goto4100
9800 data 1,52,-3,53
9810 iffl%(12)then9820
9815 print"die tuer schliesst sich hinter dir":fl%(12)=1
9820 print"du hast einen finsteren tempelraum be-"
9830 print"treten.der boden des nach norden fuehr-"
9835 print"enden ganges ist halb eingestuerzt und"
9837 print"wird nur noch durch ein paar lose plan- ken gehalten."
9840 print"oestlich ist eine feines seil gespannt.":goto4100
9900 data -4,53
9910 print"du bist in einem dunklen raum.":ifn(16)<>50then4100
9920 print"eine glaeserne figur schimmert geheim-  nisvoll.":goto4100
10000 data -7,38
10010 goto8610
10100 print"der gang stuerzt unter dir zusammen.":goto1500
10200 print"das seil zerreisst, ein stein loest sich";
10210 print"aus dem gewoelbe und begraebt dich untersich.":goto1500
10300 ifn(10)=48thenp=47:goto4000
10310 print"das haettest du nicht du nicht sollen!"
10320 print"blitzschnell stoesst eine der schlangen"
10330 print"vor und schlaegt ihre giftzaehne in deinfleisch.":goto1500
20000 :
20100 :
20200 :
20300 :
20400 :
20500 :
20600 :
20700 ife(v)=0thenprint"du kannst nicht in diese richtung!":goto4110
20701 ifnthenprintkn$:goto4110
20702 ifn(19)=-1andfl%(22)=.thenprintkn$:goto4110
20703 ifn(19)=-1andfl%(21)>-1thenprint"mit fallschirm ?":e=e(v):fl%(21)=2:goto4110
20705 ifp<10orp>23orfl%(16)<>e(v)orfl%(15)=-1orp=18then20710
20707 print"mit einem mal steht dir ein indianer ge-";
20708 print"genueber. er greift dich an und ueber-  waeltigt dich.":goto1500
20710 iffl%(15)<>-1thenfl%(15)=3
20715 fl%(16)=p:ifp<>18thenp=e(v):goto4000
20720 print"von allen seiten kommen indianer herbei.";
20725 print"sie schleppen dich weg..."
20730 fori=1to2000:next:fl%(4)=5:p=34:goto4000
20800 ifn=0thenprintwd$:goto4110
20802 ifn(n)<>pthenprintsn$:goto4110
20805 ifothen20850
20810 gosub20860:ifdthen1500
20815 goto4110
20850 print"   "n$(n)" oder "n$(o)" ?":goto4110
20860 d=0:ifn>23thenprintkn$:return
20861 ifn=7andp=8andfl%(1)=.thenprint"der skorpion sticht dich!":d=1:return
20862 ifn=4andfl%(1)=1thenfl%(1)=.
20863 ifn=3andp=9thenprint"unter dem stein lag ein deckel.":n(14)=9
20864 ifn=7andp=8thenn(36)=.
20866 ifn=3andp=37thenfl%(5)=.
20870 z=.:fori=1to23:ifn(i)=.thenz=z+1
20875 next:ifz>5thenprint"du traegst zuviel!!":return
20880 n(n)=.:printok$:return
20900 ifn=.thenprintwd$:goto4110
20905 ifo<>.thengoto20920
20907 ifn>23thenprintkn$:goto4110
20910 goto21000
20915 ifn=22andp=5ando=29then21012
20920 ifnot(n=11andp=34ando=33andn(11)=.andfl%(4)<>.)then20930
20925 print"sie lassen dich in frieden und gehen.":n(11)=-1:fl%(4)=0:goto4110
20930 ifnot(n=46ando=5andn(46)=p)then20950
20935 ifn(5)thenprinthn$:goto4110
20937 print"der affe stuerzt sich auf die banane.":fl%(18)=4:fl%(19)=fl%(19)-1
20940 goto4110
20950 ifnot((n=33orn=46orn=37)ando<24)thenprintkn$:goto4110
20960 print"der ";n$(n);" schaut darauf,":print"und wirft es hin.":n(o)=p:goto4110
21000 ifn=13then21050
21007 ifn=19andn(n)<.thenn(n)=.
21010 ifn(n)<>.thenprinthn$:goto4110
21011 ifnot(n=22andp=5andn(4)=5)then21013
21012 print"er sagt:<halt dich am eimer fest!>":fl%(7)=1:n(22)=-1:goto4100
21013 ifnot(n=2andp=9)then21015
21014 print"der einsiedler stuerzt sich auf die uhr.":fl%(2)=3:n(2)=-1:n(3)=9:goto4110
21015 ifnot(n=3and(p=37orp=51))then21017
21016 print"du kannst jetzt ueber den fluss.":fl%(5)=1:n(3)=37:goto4110
21017 ifp=34andn=11theno=33:goto20920
21018 ifp=n(46)andn=5then20935
21020 ifnot(n=16ando=47andp=47andfl%(13)=1)then21029
21022 print"die figur passt sich in die nische ein.":n(16)=-1
21023 print"ein lichtstrahl weist auf eine stelle   des bodens.":goto4110
21029 ifothen20850
21030 n(n)=p:printok$:goto4110
21050 fori=1to23:ifn(i)=.thenn(i)=p:printok$
21060 next:goto4110
21100 ifnthenprintkn$:goto4110
21105 ifp=28thenp=45:goto4000
21106 ifp<>38then21110
21107 fori=1to23:ifn(i)=.thenn(i)=-2
21108 next:p=3:goto4000
21110 ifp<>45then21120
21115 iffl%(5)thenprint"du zerschellst an einem stein im fluss.":goto1500
21118 p=3:goto4000
21120 ifp<>3thenprintkn$:goto4110
21125 print"du wirst den wasserfall hinunter ge-    schwemmt.":goto1500
21200 ifn=4and(o=.oro=35)then21220
21210 printkn$:goto4110
21220 ifn(4)thenprinthn$:goto4110
21225 print"der skorpion ist gefangen."
21230 n(4)=8:fl%(1)=1:goto4110
21300 ifothen20850
21305 ifn=.thenprintwd$:goto4110
21310 ifn<>15orp<>39orn(15)<>pthenprintkn$:goto4110
21315 n(15)=-1
21316 iffl%(8)+fl%(9)=2then21320
21317 print"der kadaver wird von den hyaenen sofort"
21318 print"weggeschleppt und gefressen.":goto4110
21320 print"die hyaenen stuerzen sich gierig auf den";
21330 print"kadaver und zerren dich daran aus der   grube.":p=38:goto4000
21400 if(n=.orn=31ando=.)andp=25thenp=28:goto4000
21410 ifnthenprintkn$:goto4110
21412 ifp=43thenp=16:goto4000
21415 ifp=46thenp=45:goto4000
21417 ifnot(p=5orp=34orp=31orp=32)thenprintkn$:goto4110
21418 ifn(19)>-1thenprint"du zerschellst...":goto1500
21419 ifp=31thenprint"dein fallschirm bleibt haengen und zer- reisst...":goto1500
21420 ifp=34thenprint"es geht abwaerts...":p=41:fl%(22)=1:goto4000
21421 ifp=32thenprint"du schwebst sanft herab!":p=35:fl%(22)=1:goto4000
21425 print"du faellst in den brunnen...":goto1500
21500 ifn<>8orp<10orp>23orp=18then21530
21510 ifn(1)thenprintkn$:goto4110
21520 n(8)=p:n=8:goto20810
21530 ifn<>45orp<>40thenprintkn$:goto4110
21540 ifn(1)thenprintkn$:goto4110
21550 print"du hast das gebuesch wegbar gemacht.":fl%(6)=1:goto4110
21700 goto 4000
22100 ifothen20850
22105 ifn=.thenprintwd$:goto4110
22110 if(n=4and(p=44orp=5)andn(4)=5)or(n=8andp=39andn(15)>.)then22130
22120 printkn$:goto4110
22130 ifn=8thenfl%(8)=1:printok$:goto4110
22140 iffl%(7)=.thenprint"du musst ihn bezahlen!":goto4110
22150 print"er kurbelt kraeftig an der winde.":p=49-p:goto4000
22200 z=.:print"du hast:":fori=1to23:ifn(i)=.thenprint"-"n$(i):z=1
22210 next:ifz=.thenprint"nichts"
22220 goto4110
22400 ifn=.thenprintwd$:goto4110
22410 ifnot(n=28andp=2andfl%(.)=1)thenprintkn$:goto4110
22420 print"du hoerst ein seltsames,schnarrendes ge-raeusch.":fl%(13)=1
22430 goto4110
22600 ifothen20850
22610 ifn=43andp=7thenp=8:goto4000
22615 ifn=30andp=1thenp=2:goto4000
22620 ifn=31andp=3thenprint"du wirst den wasserfall hinabgespuelt...":goto1500
22625 ifnot(n=32and(p=4orp=38orp=37orp=51))then22630
22626 ifp=4orp=38thenp=-37*(p=4)-51*(p=38):goto4000
22627 iffl%(5)=.thenprint"du wirst weggespuelt...":goto1500
22628 p=88-p:goto4000
22630 ifn=40andp=36andfl%(14)=1thenp=49:goto4000
22635 ifn=41andp=47andfl%(13)=1thenp=2:goto4000
22640 ifn=48and(p=26orp=24)thenp=25:goto4000
22645 ifn=49andp=29thenp=30:goto4000
22650 ifn=45andp=40andfl%(6)=1thenp=41:goto4000
22660 printkn$:goto4110
22700 ifn=16ando=47andp=47andfl%(13)=1then21022
22710 printkn$:goto4110
22800 ifothen20850
22820 if(p<>49andp<>50)orn<>51thenprintkn$:goto4110
22830 p=99-p:goto4000
23000 ifnthenprintkn$:goto4110
23010 ifn(18)thenprint"ich habe keine schaufel...":goto4110
23015 ifp<>45then23030
23020 print"du siehst eine truhe, noch halb im sand.";:n(21)=45:goto4110
23030 ifp<>47thenprintkn$:goto4110
23040 ifn(16)<>-1thenprint"wo soll ich denn graben ???":goto4110
23050 print"du graebst den inkaschatz aus!":n(16)=-2:n(17)=47:goto4110
23200 ifn=.thenprintwd$:goto4110
23202 ifothen20850
23204 ifnot(p=11andn=7andfl%(10)=.andn(36)=.)then23210
23205 ifn(14)thenprint"ohne deckel ?":goto4110
23206 ifn(7)thenprinthn$:goto4110
23207 fl%(10)=1:n(14)=-1:n(36)=-1:print"die bienen sind gefangen.":goto4110
23210 ifn=7thenprint"das kann ich jetzt nicht.":goto4110
23215 ifn=40andp=36thenprintok$:fl%(14)=.:goto4110
23220 printkn$:goto4110
23300 ifn=.thenprintwd$:goto4110
23310 ifnot(n=7andfl%(10)=1)orothen23330
23312 ifn(7)thenprinthn$:goto4110
23315 n(14)=.:ifp<>2thenprint"die bienen fliegen davon.":fl%(10)=.:goto4110
23320 print"die bienen verjagen den indianer.":fl%(.)=1:goto4110
23330 ifnot(n=40andp=36)then23340
23331 ifn(20)thenprinthn$:goto4110
23332 ifo=20then23336
23333 print"als du das portal aufdrueckst, sticht"
23334 print"dich etwas in die hand.dir wird schwin-"
23335 print"delig und augenblicke spaeter kippst du tot um.":goto1500
23336 ifn(12)thenprint"dir fehlt der passende schluessel.":goto4110
23337 print"das grosse portal schwingt sanft auf...":fl%(14)=1:goto4110
23340 ifn<>21thenprintkn$:goto4110
23350 ifn(12)thenprint"ich habe keinen schluessel...":goto4110
23360 print"die truhe ist leer.":goto4110
23400 ifo=.thenprintwd$:goto4110
23410 ifnot(n=8andp=39ando=15andn(15)>.)then23450
23430 ifn(8)thenprinthn$:goto4110
23440 printok$:fl%(9)=1:n(8)=-1:goto4110
23450 ifnot(n=8ando=44andp=31)then23470
23455 ifn(8)thenprinthn$:goto4110
23460 printok$:fl%(17)=1:n(8)=31:goto4110
23470 printkn$:goto4110
23600 ifothen20850
23605 ifn=.and(p=49orp=48)thenp=97-p:goto4000
23608 ifn=.thenprintwd$:goto4110
23610 ifn=24andp=16thenp=43:goto4000
23615 ifn=50andp=45thenp=46:goto4000
23618 ifn=8and(p=31orp=42)andfl%(17)=1thenp=73-p:goto4000
23620 printkn$:goto4110
23700 ifnthenprintkn$:goto4110
23710 ifp=49orp=48then23605
23720 printkn$:goto4110
23800 ifn<>11orp<>27thenprintkn$:goto4110
23802 ifothen20850
23805 ifn(23)thenprint"mir fehlt die ausruestung.":goto4110
23810 print"du kannst tatsaechlich gold waschen!":n(11)=27:goto4110
23900 if(n=39and(o=.oro=36))or(n=36and(o=.oro=39))then23930
23920 printkn$:goto4110
23930 ifn(36)thenprinthn$:goto4110
23935 print"der ast wird klebrig.neugierig setzt si-";
23940 print"ch die elster auf ihn und klebt fest!":fl%(3)=1:goto4110
24300 input "{down}filename ";fi$
24310 print"{rvon}d{rvof}isk oder {rvon}t{rvof}ape ?"
24315 getin$:ifin$=""then24315
24320 ifin$="d"thenopen1,8,2,fi$+",s,w":goto24330
24325 ifin$="t"thenopen1,1,1,fi$:goto24330
24328 goto24315
24330 print#1,p:fori=1tomx:print#1,n(i):next
24340 fori=0tofl:print#1,fl%(i):next
24350 close1:printok$:goto4110
24400 input "{down}filename ";fi$
24410 print"{rvon}d{rvof}isk oder {rvon}t{rvof}ape ?"
24415 getin$:ifin$=""then24415
24420 ifin$="d"thenopen1,8,2,fi$+",s,r":goto24430
24425 ifin$="t"thenopen1,1,0,fi$:goto24430
24428 goto24415
24430 input#1,p:fori=1tomx:input#1,n(i):next
24440 fori=0tofl:input#1,fl%(i):next
24450 close1:printok$:goto4000
24500 print"{down}{down}wirklich ?"
24510 getin$:ifin$=""then24510
24520 ifin$="j"thenprint"{clr}goto4000:[zum weitermachen]":poke631,141:end
24530 ifin$="n"thenpoke198,0:goto4110
24540 goto24510
24800 ifp<>6orn<>34thenprintkn$:goto4110
24810 ifo=.thenprint"womit denn ?":goto4110
24820 ifo<>6thenprintkn$:goto4110
24825 ifn(6)thenprinthn$:goto4110
24830 print"ein feuer kommt auf.jetzt heisst es war-";
24840 print"ten.":fori=1to2000:next
24850 print"ein hubschrauber kommt und laesst eine"
24855 print"strickleiter herunter, an der du hochkl-";
24860 print"etterst."
24870 fori=1to2000:next:goto40000
25000 ifnthenprintkn$:goto4110
25010 printok$:goto4110
25100 ifn<>19orn(19)thenprintkn$:goto4110
25110 n(19)=-1:printok$:goto4110
25300 ifnthenprintkn$:goto4110
25310 iffl%(21)thenprint"okay, war nur 'ne frage...":p=e:fl%(21)=-1:goto4000
25320 print"Was soll das denn ?":goto4110
30000 data0,0,0,0,0,0,0,0,2,0,0,15
30010 data2,217,255,15,255,190,31,255
30020 data252,63,255,248,127,255,252
30030 data127,255,254,125,255,255,63
30040 data127,199,15,188,224,3,206
30050 data112,0,0,0,0,0,0,0,0,0,0,0
30060 data0,0,0,0,0,0,0,0,0,0
30100 data0,255,0,7,255,224,31,255
30101 data248,127,255,254,127,255,254
30102 data255,255,255,255,255,255,255
30103 data129,255,240,129,15,200,66
30104 data19,132,36,33,194,0,67,49
30105 data60,140,12,60,48,3,24,192
30106 data0,126,0,0,189,0,0,60,0,0
30107 data60,0,0,36,0,0,102,0
30110 data0,0,0,0,0,0,0,0,0,0,0,0,0
30111 data0,0,255,255,0,1,128,0,15
30112 data240,0,51,248,0,71,248,3,143
30113 data252,7,255,255,255,255,255
30114 data255,127,248,0,16,32,0,127
30115 data248,0,0,0,0,0,0,0,0,0,0,0
30116 data0,0,0,0,0
40000 fori=1to1000:next
40010 print"{clr}":print"Du bist wieder im sicheren Hubschrauber!";
40020 ifn(17)=.thenprint"{down}Du hast den Schatz gefunden !"
40030 ifn(9)=.thenprint"{down}Du hast ein Zeichen des Forschers ge-   bracht !"
40035 ifn(17)thenprint"{down}Aber wo ist der Schatz ?"
40038 ifn(9)thenprint"{down}Und wo ist ein Zeichen des Forschers ?"
40040 ifn(17)orn(9)thenprint"{down}{down}{down}{rvon}Mission nicht erfuellt !!!":goto40100
40050 print"{down}{down}Mission erfuellt !!!{down}"
40060 r=18:fori=1to500:printchr$(r)"WIR{$a0}GRATULIEREN!!{up}":r=164-r:next
40100 print"{down}{down}Aufhoeren ?":goto24510
