DECLARE SUB nf01image ()
DECLARE SUB nf01mvraster ()
DECLARE SUB nf01raster ()
DECLARE SUB nf01display ()
DECLARE FUNCTION RAMACangle! (d!, h1!, X!)
DECLARE SUB ramacmenu01 ()
DECLARE SUB ramacdisplay (yz%(), iss!, ie!)
DECLARE SUB ramacdisplay02 ()
DECLARE SUB ramacpattern (yz%(), ids!, ide!, pattern())
DECLARE SUB ramacpatterndisp (pattern!(), d, h1)
DECLARE SUB ramacpatternplot (pattern!(), d, h1)
DECLARE SUB gpibread01 (DFN$, comm$(), aa!(), kaisu!)
DECLARE SUB gpibread02 (ifile!, dfna$(), yz1%(), yz2%(), comm$(), ids!, ide!, aa!())
DECLARE SUB ramacimage (yz2%(), ids!, ide!)
DECLARE SUB ramaclocus ()
DECLARE SUB ramacplot (yz%(), iss!, ie!)
DECLARE SUB ramaclocusplot ()
DECLARE SUB ramacread01 (DFN$, comm$(), aa!(), kaisu)
DECLARE SUB ramacread02 (ifile, dfna$(), yz1%(), yz2%(), comm$(), ids, ide, aa())
DECLARE SUB ramacsubtract (ifile, dfna$(), yz%(), yz1%(), yz2%(), comm$(), ids, ide)
DECLARE SUB ramacbias (comm$(), aa!())
DECLARE SUB ramacpr01 (comm$(), aa!())
DECLARE SUB acquitdata ()
DECLARE SUB tektronix7854 (P$(), W())
DECLARE SUB chknumfile (DFD$, DFN$, nrfile!)
DECLARE SUB readnewform01 (DFD$, DFN$, DFND$, header$(), num)
DECLARE SUB readnewform02 (ifile, dfna$(), yz1%(), yz2%(), comm$(), ids, ide, aa())
 '
 '*************************************************************************
 '
 '         PROGRAM NAME ***** RAMAC02.BAS *****
 '
 '         Written        by M.Sato                      Dec.  11,1990
 '         First Edited   by T.Ohkubo
 '
 '  For reading and processing RAMAC,GPIB,Newformat data
 '
 '*************************************************************************
 '
     COMMON /fdata/ ifile, dfna$(), yz%(), yz1%(), yz2%(), comm$(), ids, ide, aa()
 REM  DIM y(512, 11)
     DIM yz%(512, 40), yz1%(512, 40), yz2%(512, 40)
     DIM comm$(11), aa(512), dfna$(2)
     DIM pattern(10, 39)
 '      yz%(),aa(): data under process: aa() is normally created from yz%()
 '      yz1%(), yz2%() : data storage No.1 and No.2
 '      comm$(): waveform preamble
 '      dfna$(): file name of yz1%() and yz2%()
 '      ids, ide: start and stop data No. in yz%()

 DO
        CLS
        PRINT "    Function List"
        PRINT
        PRINT "    1  : data read"
        PRINT "    2  : data display"
        PRINT "    3  : data plot"
        PRINT "    4  : subtract dataNo.1-dataNo.2"
        PRINT "    5  : data image plot"
        PRINT "    6  : radiation pattern       "
        PRINT
        PRINT "    (newformat-01 only)"
        PRINT "    7  : data acquisition "
        PRINT "    8  : data display "
        PRINT "    9  : imge plot    "
        PRINT "    10 : waveforms >> rastercorder "
        PRINT "    11 : averaged waveforms >> rastercorder "
        PRINT
        PRINT "    20 : end"
        PRINT
        PRINT "         ids, ide="; ids, ide
        PRINT
       
  INPUT "   Choose Function = "; ifunc
  IF ifunc >= 1 AND ifunc <= 6 THEN
   ON ifunc GOSUB datread, datdisp, datplt, datsub, datimage, pattern
  END IF
  IF ifunc = 7 THEN CALL acquitdata
  IF ifunc = 8 THEN CALL nf01display
  IF ifunc = 9 THEN CALL nf01image
  IF ifunc = 10 THEN CALL nf01raster
  IF ifunc = 11 THEN CALL nf01mvraster
 
  IF ifunc = 20 THEN END
 LOOP

datread:
 CALL ramacmenu01: RETURN

datdisp:
 CALL ramacmenu01
 CALL ramacdisplay02: RETURN

datplt:
 CALL ramacmenu01
 CALL ramacplot(yz%(), ids, ide): RETURN

datsub:
 CALL ramacsubtract(ifile, dfna$(), yz%(), yz1%(), yz2%(), comm$(), ids, ide)
 RETURN

datimage:
 CALL ramacmenu01
 CALL ramacimage(yz%(), ids, ide): RETURN

pattern:
 CALL ramacmenu01
 CALL ramacpattern(yz%(), ids, ide, pattern()): RETURN

END

SUB acquitdata
 ' Written by T.Ohkubo       July.1  1992
 num = 512    ' number of points
 DIM header$(20), P$(10), W(num), X(num)
 DIM Ps$(10), Ws(num)
 TXcon = 310:  DXcon = 2               '  initial condition
 TYcon = 40:   DYcon = 100              '  for waveforms-display
 range = 4:  ssp = 5:  wavecolor = 7   '  TYcon= [-range,+range] … ≈∂ﬁª
 SCREEN , , 1, 1
 CLS : VIEW PRINT 1 TO 24

 INPUT "  Omit input of \HEADER (y/n) "; OK$
 IF OK$ = "Y" OR OK$ = "y" THEN
  CALL readnewform01(DFD$, DFN$, DFND$, header$(), num)
  Ds = VAL(header$(6)):   De = VAL(header$(7))
  Dint = VAL(header$(8)): obs = (De - Ds) / Dint + 1
  GOTO depthinput
 END IF

headerinput:
 CLS 0:
 INPUT "  Input Data File Drive "; DFD$
 IF NOT RIGHT$(DFD$, 1) = ":" THEN GOTO headerinput
 INPUT "  Input Data File Name (∂›ø∏“≤) \"; DFN$: PRINT
 LINE INPUT "  Date      "; header$(10)
 INPUT "  Test Site "; header$(1)
 INPUT "  Borehole(Transmitter-in) "; header$(2)
 INPUT "  Borehole(Receiver-in)    "; header$(3)
 INPUT "  Transmitting Antenna "; header$(4)
 INPUT "  Receiving Antenna    "; header$(5)
 INPUT "  Depth(start) (x10cm) "; header$(6)
 INPUT "  Depth(end)   (x10cm) "; header$(7)
 INPUT "  interval     (x10cm) "; header$(8)
 LINE INPUT "  Comment 1 "; header$(15)
 LINE INPUT "  Comment 2 "; header$(16)
 Ds = VAL(header$(6)):   De = VAL(header$(7))
 Dint = VAL(header$(8)): obs = (De - Ds) / Dint + 1
 IF NOT obs = INT(obs) THEN GOTO headerinput
 IF (De - Ds) * Dint < 0 THEN GOTO headerinput
 PRINT :  INPUT "  All Right (y/n)"; OK$: CLS 2
 IF OK$ = "Y" OR OK$ = "y" THEN
  MKDIR DFD$ + "\" + DFN$
  OPEN DFD$ + "\" + DFN$ + "\HEADER" FOR OUTPUT AS #1
   FOR ii = 1 TO 20: PRINT #1, header$(ii): NEXT ii
  CLOSE
 ELSE GOTO headerinput
 END IF

depthinput:
 SCREEN , , 0, 0
 PRINT "  Data files recorded in the passed "
 FILES DFD$ + "\" + DFN$ + "\"
 INPUT "  Input Depth (x10cm) "; DFND$
 flg = 0
 FOR dpth = Ds TO De STEP Dint
  IF VAL(DFND$) = dpth THEN flg = 1:
 NEXT dpth
 IF flg = 0 THEN GOTO depthinput
 CLS
 
 CALL tektronix7854(P$(), W())
 CLS :  SCREEN , , 1, 1
 color2 = wavecolor: GOSUB noadjust

 SCREEN , , 0, 0
 GOSUB monitor

 FOR i = 1 TO 10: PRINT P$(i) + " "; : NEXT i: PRINT
 PRINT "  Write on File  " + DFD$ + " \" + DFN$ + " \" + DFND$;
 INPUT " (y/n) "; OK1$:   CLS
 SCREEN , , 1, 1
 IF OK1$ = "Y" OR OK1$ = "y" THEN
  OPEN DFD$ + "\" + DFN$ + "\" + DFND$ FOR OUTPUT AS #1
   FOR i = 1 TO 10: PRINT #1, P$(i): NEXT i
   FOR i = 1 TO num: PRINT #1, W(i): NEXT i
  CLOSE
 ELSE
   color2 = 0:   GOSUB noadjust
 END IF

ask:
 PRINT "  1:  Adjust waveforms display           "
 PRINT "  2:  Exit from the data-acquisition     "
 PRINT "      Otherwise restart from depth-input "
 PRINT
 INPUT "      Input your option "; op
 CLS 2
 IF op = 1 THEN GOSUB yesadjust: IF op = 1 THEN GOTO ask
 IF op = 2 THEN GOTO endcheck
 GOTO depthinput

yesadjust:
 PRINT "  Range (latest) ["; -1 * range; ","; range; "]"
 INPUT "  Input range (set positive number) "; range
 PRINT
 PRINT "  Number of waveforms on side (present)   "; DYcon
 INPUT "  Input number of waveforms on side (>2) "; DYcon
 CALL chknumfile(DFD$, DFN$, nrfile)
 IF nrfile = 0 THEN RETURN
 CLS
 LINE (5, 5)-(5, 5 + TYcon), 5      ' range… “‘Ω
 FOR m = 1 TO nrfile
  DFNDP$ = STR$(Ds + (m - 1) * Dint): MID$(DFNDP$, 1) = "\"
  OPEN DFD$ + "\" + DFN$ + DFNDP$ FOR INPUT AS #1
   FOR ii = 1 TO 10: INPUT #1, Ps$(ii): NEXT ii
   FOR ii = 1 TO num: INPUT #1, Ws(ii): NEXT ii
  CLOSE #1
  FOR i = 1 TO num: X(i) = Ws(i): NEXT i
  GOSUB calJXJY
  color2 = wavecolor:  GOSUB curve
 NEXT m
 INPUT mb$
 RETURN

noadjust:
 LINE (5, 5)-(5, 5 + TYcon), 5      ' range… “‘Ω
 m = (VAL(DFND$) - Ds) / Dint + 1
 FOR i = 1 TO num: X(i) = W(i): NEXT i
 GOSUB calJXJY
 GOSUB curve
 INPUT mb$
 RETURN
 
calJXJY:
 TX = TXcon:  DX = DXcon
 TY = TYcon:  DY = DYcon
 ymin = -1 * range: ymax = range
 sp = (400 - (DY * TY + 2 * ssp)) / (DY - 1)
 JX = 10: IF m > DY THEN JX = JX + TX + 5
 nm = m: IF nm > DY THEN nm = m - DY
 JY = ssp + (nm - 1) * TY + (nm - 1) * sp
 RETURN

monitor:
 TX = 600:  TY = 350    ' length of axis
 DX = 10:   DY = 8      ' division of axis
 xmin = 0:   xmax = 10
 ymin = -4:  ymax = 4
 JX = 20: JY = 35   ' coordinate of upper-left corner of the graph
 color1 = 2: color2 = 7
 FOR i = 1 TO num: X(i) = W(i): NEXT i
 GOSUB axis:
 GOSUB curve:
 RETURN

axis:
 FOR i = 0 TO DX
  LINE (i * TX / DX + JX, JY)-(i * TX / DX + JX, JY + TY), color1
 NEXT i
 FOR i = 0 TO DY
  LINE (JX, i * TY / DY + JY)-(JX + TX, i * TY / DY + JY), color1
 NEXT i
 RETURN

curve:
 os = TY * ymax / (ymax - ymin)
 amp = TY / (ymax - ymin) * -1
  PSET (JX, amp * X(1) + os + JY), color2
 FOR i = 1 TO num
  LINE -((i - 1) * TX / (num - 1) + JX, amp * X(i) + os + JY), color2
 NEXT i
 RETURN


endcheck:
 CALL chknumfile(DFD$, DFN$, nrfile)
 IF obs = nrfile THEN SCREEN , , 0, 0: EXIT SUB
 SCREEN , , 0, 0
 FILES DFD$ + "\" + DFN$ + "\"
 PRINT "  ÷√≤…  file… ∂Ωﬁ "; obs
 PRINT "  ∑€∏º¿ file… ∂Ωﬁ "; nrfile
 PRINT "  ÷√≤… file… ∂Ωﬁƒ ±≤œæ› "
 INPUT "  Exit (y/n) "; OK$
 IF OK$ = "Y" OR OK$ = "y" THEN EXIT SUB
 SCREEN , , 1, 1:  GOTO depthinput

END SUB

SUB chknumfile (DFD$, DFN$, nrfile)
 ' Count the number of files under \DFN$ whose file name begin with number.
 SHELL "DIR " + DFD$ + "\" + DFN$ + " > " + DFD$ + "\temp.text"
 OPEN DFD$ + "\temp.text" FOR INPUT AS #1
 nrfile = 0
 WHILE (NOT EOF(1))
  DO: LINE INPUT #1, v$: LOOP UNTIL LEN(v$) > 0
  v = ASC(LEFT$(v$, 1))
  IF v >= 48 AND v <= 57 THEN nrfile = nrfile + 1
 WEND
 CLOSE #1
 SHELL "DEL " + DFD$ + "\temp.text"
END SUB

SUB nf01display
 ' Written by T.Ohkubo
 num = 512    ' number of points
 DIM header$(20), P$(10), W(num), X(num)
 DIM Ps$(10), Ws(num)
 TXcon = 310:  DXcon = 2               '  initial condition
 TYcon = 40:  DYcon = 100              '  for waveforms-display
 range = 1:  ssp = 5:  wavecolor = 7   '  TYcon= [-range,+range] … ≈∂ﬁª

 CLS : VIEW PRINT 1 TO 24
 CALL readnewform01(DFD$, DFN$, DFND$, header$(), num)
sdk:
 SCREEN , , 0, 0
 PRINT
 PRINT "  1:  Waveforms display           "
 PRINT "  2:  End     "
 PRINT
 INPUT "      Input your option "; op
 IF op = 1 THEN GOSUB ad1: IF op = 1 THEN GOTO sdk
 EXIT SUB

ad1:
 PRINT "  Start depth  (latest) "; Dds
 INPUT "  Input start depth  (x10cm) "; Dds
 PRINT
 PRINT "  Stop  depth  (latest) "; Dde
 INPUT "  Input stop  depth  (x10cm) "; Dde
 PRINT
 PRINT "  Range (latest) ["; -1 * range; ","; range; "]"
 INPUT "  Input range (set positive number) "; range
 PRINT
 PRINT "  Number of waveforms on side (present)   "; DYcon
 INPUT "  Input number of waveforms on side (>2) "; DYcon

 SCREEN , , 1, 1: CLS
 LINE (5, 5)-(5, 5 + TYcon), 5      ' range… “‘Ω

 Dint = VAL(header$(8)): IF (Dde - Dds) * Dint < 0 THEN Dint = -1 * Dint
 obs = (Dde - Dds) / Dint + 1
 FOR m = 1 TO obs
  DFNDP$ = STR$(Dds + (m - 1) * Dint): MID$(DFNDP$, 1) = "\"
  OPEN DFD$ + "\" + DFN$ + DFNDP$ FOR INPUT AS #1
   FOR ii = 1 TO 10: INPUT #1, Ps$(ii): NEXT ii
   FOR ii = 1 TO num: INPUT #1, X(ii): NEXT ii
  CLOSE #1
  GOSUB calJXJY01
  color2 = wavecolor:  GOSUB curve01
 NEXT m
 INPUT mb$
 RETURN


calJXJY01:
 TX = TXcon:  DX = DXcon
 TY = TYcon:  DY = DYcon
 ymin = -1 * range: ymax = range
 sp = (400 - (DY * TY + 2 * ssp)) / (DY - 1)
 JX = 10: IF m > DY THEN JX = JX + TX + 5
 nm = m: IF nm > DY THEN nm = m - DY
 JY = ssp + (nm - 1) * TY + (nm - 1) * sp
 RETURN

curve01:
 os = TY * ymax / (ymax - ymin)
 amp = TY / (ymax - ymin) * -1
  PSET (JX, amp * X(1) + os + JY), color2
 FOR i = 1 TO num
  LINE -((i - 1) * TX / (num - 1) + JX, amp * X(i) + os + JY), color2
 NEXT i
 RETURN

END SUB

SUB nf01image
 ' Written by T.Ohkubo
 num = 512    ' number of points
 DIM header$(20), P$(10), X(num)
 TX = 310: DY = 100              '  initial condition for
 ssp = 5: sgx = 5: cb = 5        '  image display

 CLS : VIEW PRINT 1 TO 24
 CALL readnewform01(DFD$, DFN$, DFND$, header$(), num)
rsk:
 SCREEN , , 0, 0
 PRINT
 PRINT "  1:  Waveforms display           "
 PRINT "  2:  End     "
 PRINT
 INPUT "      Input your option "; op
 IF op = 1 THEN GOSUB imagepaint: IF op = 1 THEN GOTO rsk
 EXIT SUB

imagepaint:
 PRINT "  Start depth  (latest) "; Dds
 INPUT "  Input start depth  (x10cm) "; Dds
 PRINT
 PRINT "  Stop  depth  (latest) "; Dde
 INPUT "  Input stop  depth  (x10cm) "; Dde
 PRINT
 PRINT "  Number of waveforms on side (present)   "; DY
 INPUT "  Input number of waveforms on side (>2) "; DY

 SCREEN , , 1, 1: CLS
 Dint = VAL(header$(8)): IF (Dde - Dds) * Dint < 0 THEN Dint = -1 * Dint
 obs = (Dde - Dds) / Dint + 1

 FOR m = 1 TO obs
  txm = TX / num: spd = (400 - 2 * ssp) / DY
  DFNDP$ = STR$(Dds + (m - 1) * Dint): MID$(DFNDP$, 1) = "\"
  OPEN DFD$ + "\" + DFN$ + DFNDP$ FOR INPUT AS #1
   FOR ii = 1 TO 10: INPUT #1, P$(ii): NEXT ii
   FOR ii = 1 TO num: INPUT #1, X(ii): NEXT ii
  CLOSE #1

  GOSUB imagebias

  IF m > DY THEN
   nm = m - DY: dd = cb + TX
  ELSE
   nm = m: dd = 0
  END IF

  stepnum = 3
  FOR i = 1 TO num - stepnum + 1 STEP stepnum
   GOSUB colorch
   LINE (sgx + (i - 1) * txm + dd, ssp + (nm - 1) * spd)-(sgx + (i - 1 + stepnum) * txm + dd, ssp + nm * spd), color1, BF
  NEXT i

 NEXT m

 LOCATE 25, 50: INPUT mb$
 RETURN

imagebias:
  avrg = 0
  FOR ii = 1 TO 10: avrg = avrg + X(ii): NEXT ii
  avrg = avrg / 10
  FOR ii = 1 TO num: X(ii) = X(ii) - avrg: NEXT ii
RETURN

colorch:
  color1 = 5.2 * EXP(X(i) - avrg)  ' 92090901
' color1 = 5 * EXP(X(i)- avrg)
' color1 = 6 * LOG(ABS(X(i) + 2))
RETURN


END SUB

SUB nf01mvraster
 ' moving averaged waveforms >> rastercorder(MS8626) [fully automatic]
 ' paper-size(A3)  data-format(newformt01)
 ' Written by T.Ohkubo
 num = 512    ' number of points
 DIM header$(20), P$(10), W(num), X(num), Xbias(num), Xc(num)
 DIM Ps$(10), Ws(num), nam$(20)
 nam$(1) = "93012601"
 nam$(2) = "93012602"
 nam$(3) = "93012603"
 nam$(4) = "93012604"
 nam$(5) = "93012701"
 nam$(6) = "93012702"
 nam$(7) = "93012703"
 nam$(8) = "93012704"
 nam$(9) = "93012801"
 nam$(10) = "92090803"
 nam$(11) = "92091001"
 nam$(12) = "92091002"

FOR ij = 10 TO 12
 DFD$ = "c:"    ' data drive
 DFN$ = nam$(ij)
 PRINT : PRINT "  Reading Data File "; "\" + DFN$
 OPEN DFD$ + "\" + DFN$ + "\HEADER" FOR INPUT AS #1
  FOR ii = 1 TO 20: INPUT #1, header$(ii): NEXT ii
 CLOSE #1

adjust:
 Dds = VAL(header$(7)): Dde = VAL(header$(6))
 Dint = VAL(header$(8)): obs = ABS((Dde - Dds) / Dint) + 1
 IF (Dde - Dds) * Dint < 0 THEN Dint = -1 * Dint
 JX = 300: JY = 0
 TX = 2000:  DX = DXcon
 TY = 300:   DY = DYcon
 ymin = -3: ymax = 3
 gap = 10
 LPRINT "J2,"
 PRINT "  Live me alone! "
 mvk = 2
 FOR m = 1 + mvk TO obs - mvk

  FOR ib = 1 TO num: Xbias(ib) = 0: NEXT ib
  FOR ic = -mvk TO mvk STEP 1
   DFNDP$ = STR$(Dde + (1 - m + ic) * Dint): MID$(DFNDP$, 1) = "\"
   OPEN DFD$ + "\" + DFN$ + DFNDP$ FOR INPUT AS #1
    FOR ii = 1 TO 10: INPUT #1, Ps$(ii): NEXT ii
    FOR ii = 1 TO num: INPUT #1, Xc(ii): NEXT ii
   CLOSE #1
  FOR it = 1 TO num: Xbias(it) = Xbias(it) + Xc(it) / (2 * mvk + 1): NEXT it
  NEXT ic

  DFNDP$ = STR$(Dde + (1 - m) * Dint): MID$(DFNDP$, 1) = "\"
  OPEN DFD$ + "\" + DFN$ + DFNDP$ FOR INPUT AS #1
   FOR ii = 1 TO 10: INPUT #1, Ps$(ii): NEXT ii
   FOR ii = 1 TO num: INPUT #1, X(ii): NEXT ii
  CLOSE #1

  FOR i = 1 TO num: X(i) = X(i) - Xbias(i): NEXT i

  os = TY * ymin / (ymin - ymax)
  amp = TY / (ymax - ymin)
  LPRINT "M"; amp * X(1) + os + JY; 2800 - JX; ","
  FOR i = 1 TO (num - 1) + 1
   LPRINT "AS50,30,"
   LPRINT "D"; amp * X(i) + os + JY + gap * m; 2800 - (i - 1) * TX / (num - 1) - JX; CHR$(3)
  NEXT i
  LPRINT "M"; 50; 20; ","
  LPRINT "AS20,Q20,"
  LPRINT "P"; nam$(ij); CHR$(3)
 NEXT m
 LPRINT "F1,": LPRINT "F2,"
NEXT ij

END SUB

SUB nf01raster
 ' waveforms >> rastercorder(MS8626) [fully automatic]
 ' paper-size(A3)  data-format(newformt01)
 num = 512    ' number of points
 DIM header$(20), P$(10), W(num), X(num)
 DIM Ps$(10), Ws(num), nam$(20)
 DFD$ = "c:"   ' data file drive  '  change here
 nam$(1) = "93012601"
 nam$(2) = "93012602"
 nam$(3) = "93012603"
 nam$(4) = "93012604"
 nam$(5) = "93012701"
 nam$(6) = "93012702"
 nam$(7) = "93012703"
 nam$(8) = "93012704"
 nam$(9) = "93012801"

FOR ij = 8 TO 8
 DFN$ = nam$(ij): PRINT
 PRINT "  Now Processing Data File "; "\" + DFN$
 PRINT "  Do not disturb! "
 OPEN DFD$ + "\" + DFN$ + "\HEADER" FOR INPUT AS #1
  FOR ii = 1 TO 20: INPUT #1, header$(ii): NEXT ii
 CLOSE #1

 Dds = VAL(header$(7)): Dde = VAL(header$(6))
 Dint = VAL(header$(8)): obs = ABS((Dde - Dds) / Dint) + 1
 IF (Dde - Dds) * Dint < 0 THEN Dint = -1 * Dint
 JX = 300: JY = 0
 TX = 2000:  DX = DXcon
 TY = 300:   DY = DYcon
 ymin = -1 * 6: ymax = 1 * 6
 gap = 10: LPRINT "J2,"
 FOR m = 1 TO obs
  DFNDP$ = STR$(Dde + (1 - m) * Dint): MID$(DFNDP$, 1) = "\"
  OPEN DFD$ + "\" + DFN$ + DFNDP$ FOR INPUT AS #1
   FOR ii = 1 TO 10: INPUT #1, Ps$(ii): NEXT ii
   FOR ii = 1 TO num: INPUT #1, X(ii): NEXT ii
  CLOSE #1

  os = TY * ymin / (ymin - ymax)
  amp = TY / (ymax - ymin)
  LPRINT "M"; amp * X(1) + os + JY; 2800 - JX; ","
  FOR i = 1 TO num
   LPRINT "AS50,30,"
   LPRINT "D"; amp * X(i) + os + JY + gap * m; 2800 - JX - (i - 1) * TX / (num - 1); CHR$(3)
  NEXT i
 NEXT m
  LPRINT "M"; 50; 20; ","
  LPRINT "AS20,Q20,"
  LPRINT "P"; nam$(ij); CHR$(3)
  LPRINT "F1,": LPRINT "F2,"
NEXT ij

END SUB

FUNCTION RAMACangle (d, h1, X)
 pi = 4 * ATN(1)
 IF X = h1 THEN
    theta = pi * .5
 ELSE
    theta = ATN(d / (X - h1))
    IF theta < 0 THEN theta = pi + theta
 END IF
 RAMACangle = theta * 180 / pi
END FUNCTION

SUB ramacbias (comm$(), aa())
 bias = 0
 FOR i = 1 TO 10
  bias = bias + aa(i)
 NEXT i
 bias = bias / 10
 FOR i = 1 TO 512: aa(i) = aa(i) - bias: NEXT i
END SUB

SUB ramacdisplay (yz%(), iss, ie)
    DIM Y(512, 10)
'
    iee = ie
    IF ie >= 10 THEN iee = 10
    FOR i = iss TO ie
    FOR jj = 1 TO 512
    Y(jj, i) = yz%(jj, i) / 10000
    NEXT jj
    NEXT i
    CLS 2
    PSET (0, Y(1, 1))
        NN = 1
        CLS
      FOR j = 1 TO 10
        IF j <> 1 THEN ya = Y(1, j)
        PSET (0, ya)
          FOR i = 1 TO 512 STEP 4
             X = i
             Y = (40 * NN * j) - 40 * Y(i, j)
            LINE -(X, Y)
          NEXT i
    NEXT j
'
'        IF KAISU < 10 THEN GOTO 1180
'          FOR I = 1 TO 512 STEP 4
'            Y(I, 1) = Y(I, 2): Y(I, 2) = Y(I, 3)
'            Y(I, 3) = Y(I, 4): Y(I, 4) = Y(I, 5)
'            Y(I, 5) = Y(I, 6): Y(I, 6) = Y(I, 7)
'            Y(I, 7) = Y(I, 8): Y(I, 8) = Y(I, 9)
'            Y(I, 9) = yuko(I)
'          NEXT I
'
'
END SUB

SUB ramacdisplay02
SHARED ifile, dfna$(), yz%(), yz1%(), yz2%(), comm$(), ids, ide, aa()
kaisumax = ide - ids + 1
    PRINT
    INPUT "Choose function  1:Linear Plot   2:Log Plot"; iplot

    CLS
      FOR j = 1 TO kaisumax
        x0 = 10
        IF j >= 21 THEN x0 = 270
        y0 = 18 * j
        IF j >= 21 THEN y0 = 18 * (j - 20)
        ya = yz%(1, j) / 10000
        PSET (x0, y0 + ya)
        FOR i = 1 TO 512
         IF iplot = 2 THEN
            sgnyy = 1!
            IF yz%(i, j) < 0 THEN sgnyy = -1
            yyx = ABS(yz%(i, j)) / 10
            IF yyx <= 2.718282 THEN
               yy = 0
             ELSE
               yy = sgnyy * LOG(yyx) * 1000
             END IF
         ELSE
            yy = yz%(i, j)
         END IF
         X = x0 + i / 2
         Y = y0 - 20 * yy / 10000
         LINE -(X, Y)
        NEXT i
      NEXT j
 LOCATE 25, 1
 INPUT "Hit any key to continue"; A$
END SUB

SUB ramacimage (yz2%(), ids, ide)
    kaisumax = ide - ids + 1
    PRINT
    INPUT "Choose function  1:Linear Plot   2:Log Plot"; iplot

start:

    CLS

    GOSUB legend

FOR j = 1 TO kaisumax
        x0 = 10
        y0 = 8 * j

          FOR i = 1 TO 512
         IF iplot = 2 THEN
               sgnyy = 1!
               IF yz2%(i, j) < 0 THEN sgnyy = -1
                 yyx = ABS(yz2%(i, j)) / 10
                 IF yyx <= 2.718282 THEN
                 yy = 0
                 ELSE
                 yy = sgnyy * LOG(yyx) * 1000
                 END IF
              ELSE
               yy = yz2%(i, j)
            END IF

             X = x0 + i
             GOSUB colorch1

             LINE (X, y0)-(X + 1, y0 + 8), INT(cl), BF

                 IF iyn$ = "y" OR iyn$ = "Y" THEN
                     tstep = .823188: REM   time step in (ns)
                     WRITE #1, i * tstep, -j, (3.75 - cl) * 8 / 3.75
         REM  cl conversion   8,7,6,5,4,3,2,1,-1,-2,-3,-4,-5,-6,-7,-8

END IF

          NEXT i
    NEXT j

    LOCATE 25, 1
    IF iyn$ = "y" OR iyn$ = "Y" THEN CLOSE #1

    INPUT "Locus Plot (y/n)"; iyn$
        IF iyn$ = "y" OR iyn$ = "Y" THEN CALL ramaclocus
   
    INPUT "Wave Data Write to File (y/n) "; iyn$
        IF iyn$ = "y" OR iyn$ = "Y" THEN
            DO
             INPUT "File Drive"; DFD$: IF RIGHT$(DFD$, 1) = ":" THEN EXIT DO
            LOOP
            INPUT "File Name to be written"; DFN$
            OPEN DFD$ + DFN$ FOR OUTPUT AS #1
            GOTO start
        END IF

    INPUT "Hit any key to continue"; A$
EXIT SUB


colorch1:
    IF yy >= 2500 THEN cl = 0
    IF 2000 > yy AND yy >= 1000 THEN cl = .5
    IF 1000 > yy AND yy >= 500 THEN cl = 1
    IF 500 > yy AND yy >= 250 THEN cl = 1.5
    IF 250 > yy AND yy >= 100 THEN cl = 2
    IF 100 > yy AND yy >= 50 THEN cl = 2.5
    IF 50 > yy AND yy >= 25 THEN cl = 3
    IF 25 > yy AND yy >= 0 THEN cl = 3.5
    IF 0 > yy AND yy >= -25 THEN cl = 4
    IF -25 > yy AND yy >= -50 THEN cl = 4.5
    IF -50 > yy AND yy >= -100 THEN cl = 5
    IF -100 > yy AND yy >= -250 THEN cl = 5.5
    IF -250 > yy AND yy >= -500 THEN cl = 6
    IF -500 > yy AND yy >= -1000 THEN cl = 6.5
    IF -1000 > yy AND yy >= -2000 THEN cl = 7
    IF -2500 > yy THEN cl = 7.5
RETURN

legend:
    x0 = 10
    y0 = 350
    FOR i = 0 TO 8
        X = x0 + i * 50
        LINE (X, y0)-(X + 50, y0 + 8), i, BF
    NEXT i
RETURN

END SUB

SUB ramaclocus
    DIM locus%(5, 40)
    d = 17.2:   REM            (m)
    v = .154869:   REM         (m/ns)
    vg = .1:   REM             (m/ns)
    tstep = .823188:   REM     (ns)
    t0 = 59: REM  First Arrival(ns)
    it0 = CINT((t0 - d / v) / tstep): REM time base
   
    INPUT "Transmitter Depth"; h1
    
    FOR i = 1 TO 39
        tr = SQR((h1 + i) * (h1 + i) + d * d) / v: REM (ns)
        td = SQR((h1 - i) * (h1 - i) + d * d) / v: REM (ns)
        tg = SQR(h1 * h1 + d * d) / v + i / vg: REM (ns)
        locus%(2, i) = CINT(tr / tstep)
        locus%(1, i) = CINT(td / tstep)
        locus%(3, i) = CINT(tg / tstep)
        NEXT i

    PRINT "Choose   Locus"
    INPUT "1: Direct   2: Reflection 3:Direct+Reflection+Induction"; iltype
   
    IF iltype = 1 OR iltype = 3 THEN
    x0 = 10
    PSET (x0 + it0 + locus%(1, 1), 12)
   
    FOR j = 2 TO 39
        y0 = 8 * j
        LINE -(x0 + it0 + locus%(1, j), y0 + 4)
        NEXT j
        END IF
   
    IF iltype = 2 OR iltype = 3 THEN
        x0 = 10
        PSET (x0 + it0 + locus%(2, 1), 12)
       
        FOR j = 2 TO 39
        y0 = 8 * j
        LINE -(x0 + it0 + locus%(2, j), y0 + 4)
        NEXT j
        END IF

    IF iltype = 3 THEN
        x0 = 10
        PSET (x0 + it0 + locus%(3, 1), 12)
      
        FOR j = 2 TO 39
        y0 = 8 * j
        LINE -(x0 + it0 + locus%(3, j), y0 + 4)
        NEXT j
        END IF

   INPUT "Locus Data output to file (y/n)"; iyn$

   IF iyn$ = "y" OR iyn$ = "Y" THEN
        DO
         INPUT "File Drive"; DFD$: IF RIGHT$(DFD$, 1) = ":" THEN EXIT DO
        LOOP
        INPUT "File name"; dfnlocus$
        OPEN DFD$ + dfnlocus$ FOR OUTPUT AS #1
            FOR j = 1 TO 39
                WRITE #1, -j, locus%(1, j), locus%(2, j), locus%(3, j)
            NEXT j
        CLOSE #1
   END IF

        END SUB

SUB ramaclocusplot

    E$ = CHR$(3)
    y00 = 200
    x00 = 300

 DIM locus%(5, 40)
    d = 17.2: REM            (m)
    v = .154869: REM         (m/ns)
    tstep = .823188: REM     (ns)
    t0 = 59: REM Firstest Arrival(ns)
    it0 = CINT((t0 - d / v) / tstep): REM time base
  
    INPUT "Transmitter Depth"; h1
   
    FOR i = 1 TO 39
        tr = SQR((h1 + i) * (h1 + i) + d * d) / v: REM (ns)
        td = SQR((h1 - i) * (h1 - i) + d * d) / v: REM (ns)
        locus%(2, i) = CINT(tr / tstep)
        locus%(1, i) = CINT(td / tstep)
    NEXT i

    PRINT "Choose   Locus"
    INPUT "1: Direct   2: Reflection 3:Direct+Reflection"; iltype
  
    IF iltype = 1 OR iltype = 3 THEN
        X = x00 + (x0 + it0 + locus%(1, 1) - 1) * 1500 / 512
        y0 = 2700 - 250
        LPRINT "M"; X; y0
  
    FOR j = 2 TO 39
        y0 = 2700 - 250 - (j - 1) * 50
        X = x00 + (x0 + it0 + locus%(1, j) - 1) * 1500 / 512
        LPRINT "D"; X; y0
        NEXT j
        END IF
  
    IF iltype = 2 OR iltype = 3 THEN
        X = x00 + (x0 + it0 + locus%(2, 1) - 1) * 1500 / 512
        y0 = 2700 - 250
        LPRINT "M"; X; y0

        FOR j = 2 TO 39
        y0 = 2700 - 250 - (j - 1) * 50
        X = x00 + (x0 + it0 + locus%(2, j) - 1) * 1500 / 512
        LPRINT "D"; X; y0
        NEXT j
        END IF


END SUB

SUB ramacmenu01
SHARED ifile, dfna$(), yz%(), yz1%(), yz2%(), comm$(), ids, ide, aa()
PRINT
PRINT "DATA file No.1="; dfna$(1)
PRINT "DATA file No.2="; dfna$(2)
PRINT
INPUT "Do you read new data file (y/n)"; yn$
IF yn$ = "y" OR yn$ = "Y" THEN
    INPUT "Data File No.(1/2)"; ifile
    INPUT "Data Format Type  1:RAMAC  2:GPIB 3:New format "; iformat
        IF iformat = 1 THEN
            CALL ramacread02(ifile, dfna$(), yz1%(), yz2%(), comm$(), ids, ide, aa())
        END IF
        IF iformat = 2 THEN
         CALL gpibread02(ifile, dfna$(), yz1%(), yz2%(), comm$(), ids, ide, aa())
        END IF
        IF iformat = 3 THEN
         CALL readnewform02(ifile, dfna$(), yz1%(), yz2%(), comm$(), ids, ide, aa())
        END IF
END IF

INPUT "Object File to be Plotted/Displayed (1, 2, 3:Unchanged)"; ii
kaisumax = ide - ids + 1
IF ii = 1 THEN
FOR j = 1 TO kaisumax: FOR i = 1 TO 512: yz%(i, j) = yz1%(i, j): NEXT i: NEXT j
END IF
IF ii = 2 THEN
FOR j = 1 TO kaisumax: FOR i = 1 TO 512: yz%(i, j) = yz2%(i, j): NEXT i: NEXT j
END IF

END SUB

SUB ramacpattern (yz%(), ids, ide, pattern())
'**********************************************************************
'*                                                                    *
'*          Radiation pattern analysis                                *
'*                                                                    *
'*               written by   M.Sato       Jan. 31, 1991              *
'*                                                                    *
'*                                                                    *
'**********************************************************************
'
    DIM patternnorm(10, 512)
    d = 17.2: ' Borehole separation
    h1 = 20!: '  Transmitting antenna depth
    


    kaisumax = ide - ids + 1
    INPUT "Data storage No. (1-10)"; k

    FOR j = 1 TO kaisumax
        min = 0
        max = 0
            FOR i = 20 TO 450
                IF yz%(i, j) < min THEN min = yz%(i, j)
                IF yz%(i, j) > max THEN max = yz%(i, j)
            NEXT i
        pattern(k, j) = max - min
    PRINT k, j, max, min, pattern(k, j)
    NEXT j
       
    max = .00001
        FOR j = 1 TO 10
            FOR i = 1 TO 39
                IF pattern(j, i) > max THEN max = pattern(j, i)
            NEXT i
PRINT max, j
INPUT "Hit key to continue"; idummy
NEXT j
       
INPUT "Pattern Normalization (y/n)"; iyn$

    IF iyn$ = "y" OR iyn$ = "Y" THEN
        FOR j = 1 TO 10
            FOR i = 1 TO 39
                patternnorm(j, i) = pattern(j, i) / max
            NEXT i
        NEXT j
    END IF

        CALL ramacpatterndisp(patternnorm(), d, h1)
        INPUT "Pattern Plot Data to File (y/n)"; iyn$
        IF iyn$ = "y" OR iyn$ = "Y" THEN GOSUB outdata:
        INPUT "Hit any key to continue"; idummy
        

     EXIT SUB

outdata:

    INPUT "Choose Data Set No.(1-10)   Input 20 to EXIT"; k
    IF k <= 10 THEN
        INPUT "Data File name"; DFN$
        OPEN DFN$ FOR OUTPUT AS #3

        FOR i = 1 TO 39
            angle = RAMACangle(d, h1, i)
            WRITE #3, angle, pattern(k, i)
        NEXT i
        CLOSE #3
        GOTO outdata:
    END IF
        
    RETURN

END SUB

SUB ramacpatterndisp (pattern(), d, h1)
    CLS
    WINDOW (30, 0)-(150, 1)
    VIEW (50, 10)-(600, 350)

    LINE (30, 0)-(150, 1), , B
    
    FOR k = 1 TO 10

        X = RAMACangle(d, h1, 1)
        Y = pattern(k, 1)
        PSET (X, Y)

            FOR i = 1 TO 39
            X = RAMACangle(d, h1, i)
            Y = pattern(k, i)
            LINE -(X, Y)
            NEXT i
    NEXT k

    INPUT "Plotter out (y/n)"; iyn$
   
    IF iyn$ = "Y" OR iyn$ = "y" THEN CALL ramacpatternplot(pattern(), d, h1)

END SUB

SUB ramacpatternplot (pattern(), d, h1)
    INPUT "Plotter Type   1:Rastercoder  2:Miplot III"; plottype
  


    E$ = CHR$(3)
    y00 = 200
    x00 = 300
    LPRINT "L0,"
    LPRINT "J4,"
    LPRINT "M"; x00; y00
    LPRINT "D300,1200,1800,1200,1800,200,300,200"
    
    FOR k = 1 TO 10
            LPRINT "L"; STR$((k - 1) * 2); ",": 'Set Line Type
            LPRINT "B 30,"'Set Dot Pitch
            LPRINT "J7,"

            X = x00 + (RAMACangle(d, h1, 1) - 30) * 1500 / 120
            Y = y00 + pattern(k, 1) * 1000
            LPRINT "M"; X, Y

            FOR i = 1 TO 39
            X = x00 + (RAMACangle(d, h1, i) - 30) * 1500 / 120
            Y = y00 + pattern(k, i) * 1000
            LPRINT "D"; X; Y
            
            NEXT i
    NEXT k

    IF plottype = 1 THEN
    LPRINT "F1,": REM                Plotter Paper Feed
    INPUT "Hit any key to finish plotting"; idummy
    LPRINT "F2,": REM                 Plotter Interface Clear
    END IF

END SUB

SUB ramacplot (yz%(), ids, ide)
'
PRINT
INPUT "Plotter Type    1:Rastercoder   2:Miplot III"; plottype
INPUT "Choose function  1:Linear Plot   2:Log Plot"; iplot
    INPUT "Locus Plot (y/n)"; iyn$
    IF iyn$ = "y" OR iyn$ = "Y" THEN CALL ramaclocusplot
'
' plot axis
E$ = CHR$(3)
y00 = 200
x00 = 300
LPRINT "M"; x00; y00
LPRINT "D300,2700,1800,2700,1800,200,300,200"
'
'plot data
inum = ide - ids + 1
FOR i = 1 TO inum
PRINT "Transforming Data Set No."; i
y0 = 2700 - 250 - (i - 1) * 50
LPRINT "M"; x00; y0
FOR j = 1 TO 512
X = x00 + (j - 1) * 1500 / 512
         IF iplot = 2 THEN
               sgnyy = 1!
               IF yz%(j, i) < 0 THEN sgnyy = -1
                 yyx = ABS(yz%(j, i)) / 10
                 IF yyx <= 2.718282 THEN
                 yy = 0
                 ELSE
                 yy = sgnyy * LOG(yyx) * 1000
                 END IF
              ELSE
               yy = yz%(j, i)
            END IF
Y = y0 + yy / 100
LPRINT "D"; X; Y
NEXT j
NEXT i


    IF plottype = 1 THEN
    LPRINT "F1,": REM                Plotter Paper Feed
    INPUT "Hit any key to finish plotting"; idummy
    LPRINT "F2,": REM                 Plotter Interface Clear
    END IF

END SUB

SUB ramacpr02 (comm$(), aa())

abias = 0
FOR i = 11 TO 32: abias = abias + aa(i): NEXT i
abias = abias / 22
FOR ii = 0 TO 79 STEP 16
'FOR ii = 0 TO 496 STEP 16
FOR i = 1 TO 8: PRINT aa(ii + i) - abias; : NEXT i: PRINT
FOR i = 9 TO 16: PRINT aa(ii + i) - abias; : NEXT i: PRINT
NEXT ii

END SUB

SUB ramacread02 (ifile, dfna$(), yz1%(), yz2%(), comm$(), ids, ide, aa())
'   data read
'

100     PRINT "directory a:\ramacdat\"
        FILES "a:\ramacdat\*.hex"
        INPUT "data file name"; DFN$
        dfna$(ifile) = DFN$
        DFN$ = "a:\ramacdat\" + DFN$
        INPUT "Start Data Set No."; ids
        INPUT "Stop  Data Set No."; ide
        PRINT
        INPUT "Data multiplication factor   (input 1.0 for unchange)"; dmf
        PRINT
        kaisumax = ide - ids + 1
        FOR kaisu = 1 TO ide
        PRINT "Reading Data File Set No."; kaisu
         CALL ramacread01(DFN$, comm$(), aa(), kaisu)
         CALL ramacbias(comm$(), aa())
          IF kaisu >= ids THEN
           IF ifile = 1 THEN
            FOR i = 1 TO 512: yz1%(i, kaisu - ids + 1) = CINT(aa(i) * dmf): NEXT i
           ELSE
            FOR i = 1 TO 512: yz2%(i, kaisu - ids + 1) = CINT(aa(i) * dmf): NEXT i
           END IF
          END IF
        NEXT kaisu
     CLOSE #1
  
END SUB

SUB ramacsubtract (ifile, dfna$(), yz%(), yz1%(), yz2%(), comm$(), ids, ide)
      
       PRINT
       PRINT "Calculate Data N0.1 - Data No.2"
       PRINT "Time shift points"
       PRINT "Input Positive Number to Shift No.2 Later"
       PRINT
       INPUT "Shift Points (Integer)"; idl
       PRINT
       PRINT "Calculating"
       idla = ABS(idl)
       istart = idla
       iend = 512 - idla
       kaisumax = ide - ids + 1
        FOR j = 1 TO kaisumax
         FOR i = istart TO iend
            yzz1 = yz1%(i, j): yzz2 = yz2%(i - idl, j)
            yz%(i, j) = CINT(yzz1 - yzz2)
         NEXT i
         FOR i = 1 TO istart - 1: yz%(i, j) = 0: NEXT i
         FOR i = iend + 1 TO 512: yz%(i, j) = 0: : NEXT i
        NEXT j

END SUB

SUB readnewform01 (DFD$, DFN$, DFND$, header$(), num)
 INPUT "  Input Data File Drive "; DFD$
 FILES DFD$ + "\"
 INPUT "  Input Data File Name (∂›ø∏“≤)"; DFN$
 PRINT : PRINT "  Reading Data File "; "\" + DFN$ + " \HEADER"
 OPEN DFD$ + "\" + DFN$ + "\HEADER" FOR INPUT AS #1
  FOR ii = 1 TO 20: INPUT #1, header$(ii): NEXT ii
 CLOSE #1

 PRINT "  Date       "; header$(10)
 PRINT "  Test Site  "; header$(1)
 PRINT "  Borehole(Transmitter-in) "; header$(2)
 PRINT "  Borehole(Receiver-in)    "; header$(3)
 PRINT "  Transmitting Antenna "; header$(4)
 PRINT "  Receiving Antenna    "; header$(5)
 PRINT "  Depth(start) (x10cm) "; header$(6)
 PRINT "  Depth(end)   (x10cm) "; header$(7)
 PRINT "  interval     (x10cm) "; header$(8)
 PRINT "  Comment 1 "; header$(15)
 PRINT "  Comment 2 "; header$(16)

END SUB

SUB readnewform02 (ifile, dfna$(), yz1%(), yz2%(), comm$(), ids, ide, aa())
 ' Read data file type \∂›ø∏“≤ -(\header,\depth)
 ' Written by T.Ohkubo     July.1  1992
 num = 512
 DIM header$(20)
 CALL readnewform01(DFD$, DFN$, DFND$, header$(), num)
 dfna$(ifile) = "\" + DFN$
 FILES DFD$ + "\" + DFN$ + "\"
 INPUT "  Start depth  (x10cm) "; Dds
 INPUT "  Stop  depth  (x10cm) "; Dde
 INPUT "  Data multiplication factor  (input 1.0 if unchanged)"; dmf
 Dint = VAL(header$(8)): pp = 1
 IF (Dde - Dds) * Dint < 0 THEN Dint = -1 * Dint
 PRINT "  Reading Data Files "
 FOR sindo = Dds TO Dde STEP Dint
  DFND$ = STR$(sindo): MID$(DFND$, 1) = "\"
  PRINT " " + DFND$;
  OPEN DFD$ + "\" + DFN$ + DFND$ FOR INPUT AS #1
   FOR ii = 1 TO 10: INPUT #1, comm$(ii): NEXT ii
   FOR ii = 1 TO num: INPUT #1, aa(ii): NEXT ii
  CLOSE #1
  CALL ramacbias(comm$(), aa())
  IF ifile = 1 THEN
   FOR ii = 1 TO num: yz1%(ii, pp) = CINT(aa(ii) * dmf): NEXT ii
  END IF
  IF ifile = 2 THEN
   FOR ii = 1 TO num: yz2%(ii, pp) = CINT(aa(ii) * dmf): NEXT ii
  END IF
  pp = pp + 1
 NEXT sindo
 ids = 1: ide = ids + pp - 2
 PRINT : PRINT "  ids="; ids; "  ide="; ide
END SUB

