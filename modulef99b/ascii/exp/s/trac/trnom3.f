      SUBROUTINE TRNOM3(IOPTRA,ANGLEH,ANGLEV)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DEFINIR LES CONDITIONS D'OBSERVATION
C  ---    ==> OBS , PVU , ALPHA , BETA
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1986
C  ...................................................................
      INTEGER PILE
      DIMENSION O(3),PV(3),EXTRG(3),EXTRP(3),IOPTRA(8)
      DIMENSION AXE(3,3),POIN3(3,3),ONEW(3),PVUNEW(3),EXTRGN(3),
     &          POIEXT(3,8),POINEW(3,8)
C     COMMONS DE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     &                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     &                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     &                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
      COMMON/ COMTGZ /IEZOOM,CUBE(2,3),PVUZOO(3),ALFZOO,BETZOO
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     &                PILE(10),IDEP
C
      IF ( IDEP .EQ. 0 ) THEN
         IDEP = 1
         RETURN
      END IF
C
      PI = 3.1415926
      IMA1 = PILE(NUMBER)
      PILE(NUMBER) = PILE(NUMBER) + 1
      IF ( PILE(NUMBER) .GE. 6 ) THEN
         PILE(NUMBER) = 1
      END IF
C     --- CONDITION D'OBSERVATION :
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
      IMA = PILE(NUMBER)
C     ---   PASSAGE STANDARD :
      IF ( IEZOOM .EQ. 0 ) THEN
C        ------   CAS STANDARD-
         IF ( IOPTRA(1) .NE. 0  .OR.  IOPTRA(2) .NE. 0 ) THEN
            IF ( IOPTVU(NUMBER,IMA) .EQ. 0 ) THEN
C              ---   DONNEES : ANGLES ==> CALCUL POBS ET PVU
               CUBE(1,1) = XMIO(NUMBER)
               CUBE(1,2) = YMIO(NUMBER)
               CUBE(1,3) = ZMIO(NUMBER)
               CUBE(2,1) = XMAO(NUMBER)
               CUBE(2,2) = YMAO(NUMBER)
               CUBE(2,3) = ZMAO(NUMBER)
               VISEE = ANGVI(NUMBER,IMA)
               ELEVA = ANGEL(NUMBER,IMA)
               ALFA  = ALPHA(NUMBER,IMA)
               CALL DEOBPV(CUBE,VISEE,ELEVA,ALFA,BET,IVERT)
               BETA(NUMBER,IMA) = BET
               IOPTVU(NUMBER,IMA)=1
            ELSE IF ( IOPTVU(NUMBER,IMA) .EQ. 1 ) THEN
C              ---   DONNEES : POBS ET PVU
               O(1) = OBS(NUMBER,IMA,1)
               O(2) = OBS(NUMBER,IMA,2)
               O(3) = OBS(NUMBER,IMA,3)
               PV(1) = PVU(NUMBER,IMA,1)
               PV(2) = PVU(NUMBER,IMA,2)
               PV(3) = PVU(NUMBER,IMA,3)
C                 CALCUL DE L'OUVERTURE ALPHA :
               EXTRG(1) = XMAO(NUMBER)
               EXTRG(2) = YMAO(NUMBER)
               EXTRG(3) = ZMAO(NUMBER)
               EXTRP(1) = XMIO(NUMBER)
               EXTRP(2) = YMIO(NUMBER)
               EXTRP(3) = ZMIO(NUMBER)
C                 CUBE ENVELLOPANT :
               POIEXT(1,1) = EXTRP(1)
               POIEXT(2,1) = EXTRP(2)
               POIEXT(3,1) = EXTRP(3)
               POIEXT(1,2) = EXTRG(1)
               POIEXT(2,2) = EXTRP(2)
               POIEXT(3,2) = EXTRP(3)
               POIEXT(1,3) = EXTRG(1)
               POIEXT(2,3) = EXTRG(2)
               POIEXT(3,3) = EXTRP(3)
               POIEXT(1,4) = EXTRP(1)
               POIEXT(2,4) = EXTRG(2)
               POIEXT(3,4) = EXTRP(3)
               POIEXT(1,5) = EXTRP(1)
               POIEXT(2,5) = EXTRP(2)
               POIEXT(3,5) = EXTRG(3)
               POIEXT(1,6) = EXTRG(1)
               POIEXT(2,6) = EXTRP(2)
               POIEXT(3,6) = EXTRG(3)
               POIEXT(1,7) = EXTRG(1)
               POIEXT(2,7) = EXTRG(2)
               POIEXT(3,7) = EXTRG(3)
               POIEXT(1,8) = EXTRP(1)
               POIEXT(2,8) = EXTRG(2)
               POIEXT(3,8) = EXTRG(3)
C
               DO 3 I=1,3
                  POIN3(I,1) = PV(I)
                  POIN3(I,2) = O(I)
                  POIN3(I,3) = PV(I)
    3          CONTINUE
               XLONG = 0.
               DO 31 I=1,3
                  XLONG =  XLONG + ( PV(I) - O(I) )**2
   31          CONTINUE
               XLONG = SQRT ( XLONG )
               POIN3(3,3) = PV(3) + XLONG
               CALL P3AXE3(POIN3,AXE)
               CALL AB0R(3,3,1,AXE,POIEXT(1,1),POINEW(1,1))
               CALL AB0R(3,3,1,AXE,POIEXT(1,2),POINEW(1,2))
               CALL AB0R(3,3,1,AXE,POIEXT(1,3),POINEW(1,3))
               CALL AB0R(3,3,1,AXE,POIEXT(1,4),POINEW(1,4))
               CALL AB0R(3,3,1,AXE,POIEXT(1,5),POINEW(1,5))
               CALL AB0R(3,3,1,AXE,POIEXT(1,6),POINEW(1,6))
               CALL AB0R(3,3,1,AXE,POIEXT(1,7),POINEW(1,7))
               CALL AB0R(3,3,1,AXE,POIEXT(1,8),POINEW(1,8))
            EXTRG(1) = POINEW(1,1)
            EXTRG(2) = POINEW(2,1)
            EXTRG(3) = POINEW(3,1)
            EXTRP(1) = POINEW(1,1)
            EXTRP(2) = POINEW(2,1)
            EXTRP(3) = POINEW(3,1)
            KSUP = 1
            KINF = 1
            DO 4 I=1,7
               IF ( EXTRP(1) .LT. POINEW(1,I) ) KSUP = I
               IF ( EXTRP(1) .GT. POINEW(1,I) ) KINF = I
    4       CONTINUE
            EXTRG(1) = POIEXT(1,KSUP)
            EXTRP(1) = POIEXT(1,KINF)
            KSUP = 1
            KINF = 1
            DO 43 I=1,7
               IF ( EXTRP(3) .LT. POINEW(3,I) ) KSUP = I
               IF ( EXTRP(3) .GT. POINEW(3,I) ) KINF = I
   43       CONTINUE
            EXTRG(3) = POIEXT(3,KSUP)
            EXTRP(3) = POIEXT(3,KINF)
            KSUP = 1
            KINF = 1
            DO 44 I=1,7
               IF ( EXTRP(2) .LT. POINEW(2,I) ) KSUP = I
               IF ( EXTRP(2) .GT. POINEW(2,I) ) KINF = I
   44       CONTINUE
            EXTRG(2) = POIEXT(2,KSUP)
            EXTRP(2) = POIEXT(2,KINF)
C
            DO 1 I=1,3
               POIN3(I,1) =  0.
               POIN3(I,2) =  PV(I)    - O(I)
               POIN3(I,3) =  EXTRG(I) - O(I)
    1       CONTINUE
               CALL P3AXE3(POIN3,AXE)
               CALL AB0R(3,3,1,AXE,O,ONEW)
               CALL AB0R(3,3,1,AXE,PV,PVUNEW)
               CALL AB0R(3,3,1,AXE,EXTRG,EXTRGN)
               DXP = PVUNEW(1) - ONEW(1)
               DYP = PVUNEW(2) - ONEW(2)
               DXG = EXTRGN(1) - ONEW(1)
               DYG = EXTRGN(2) - ONEW(2)
               PS = DXP * DXG + DYP * DYG
               XLONG = DXP * DXP + DYP * DYP
               XLONG = XLONG * ( DXG * DXG + DYG * DYG )
               XLONG = SQRT ( XLONG )
               ALFA = ACOS( PS / XLONG )
               DO 2 I=1,3
                  POIN3(I,1) =  0.
                  POIN3(I,2) =  EXTRP(I) - O(I)
                  POIN3(I,3) =  PV(I)    - O(I)
    2          CONTINUE
               CALL P3AXE3(POIN3,AXE)
               CALL AB0R(3,3,1,AXE,O,ONEW)
               CALL AB0R(3,3,1,AXE,PV,PVUNEW)
               CALL AB0R(3,3,1,AXE,EXTRP,EXTRGN)
               DXP = PVUNEW(1) - ONEW(1)
               DYP = PVUNEW(2) - ONEW(2)
               DXG = EXTRGN(1) - ONEW(1)
               DYG = EXTRGN(2) - ONEW(2)
               PS = DXP * DXG + DYP * DYG
               XLONG =  DXP * DXP + DYP * DYP
               XLONG = XLONG * ( DXG * DXG + DYG * DYG )
               XLONG = SQRT ( XLONG )
               ALFA = MAX( ALFA , ACOS( PS / XLONG ) )
C
               ALPHA(NUMBER,IMA) = ALFA
               CALL DEFVIS(O,PV,IVERT,ALFA,BET)
               BETA(NUMBER,IMA) = BET
            ELSE
               PRINT *,' STOP TRNOM3 '
               STOP
            END IF
         END IF
      ELSE IF ( IEZOOM .EQ. 1 ) THEN
C        ------   ZOOM + -----------
         IOPTVU(NUMBER,IMA) = 1
         OBS(NUMBER,IMA,1) = BETZOO * COS ( ANGEL(NUMBER,IMA1) ) *
     &                       COS ( ANGVI(NUMBER,IMA1) ) + PVUZOO(1)
         OBS(NUMBER,IMA,2) = BETZOO * COS ( ANGEL(NUMBER,IMA1) ) *
     &                       SIN ( ANGVI(NUMBER,IMA1) ) + PVUZOO(2)
         OBS(NUMBER,IMA,3) = BETZOO * SIN ( ANGEL(NUMBER,IMA1) )
     &                       + PVUZOO(3)
         PVU(NUMBER,IMA,1) = PVUZOO(1)
         PVU(NUMBER,IMA,2) = PVUZOO(2)
         PVU(NUMBER,IMA,3) = PVUZOO(3)
         ALPHA(NUMBER,IMA) = ALFZOO
         BETA(NUMBER,IMA)  = ALFZOO
         O(1) = OBS(NUMBER,IMA,1)
         O(2) = OBS(NUMBER,IMA,2)
         O(3) = OBS(NUMBER,IMA,3)
         CALL DEFVIS(O,PVUZOO,IVERT,
     &               ALPHA(NUMBER,IMA),BETA(NUMBER,IMA))
      ELSE IF ( IEZOOM .EQ. 2 ) THEN
C        ------   SECTION ----------
         IOPTVU(NUMBER,IMA) = 1
         OBS(NUMBER,IMA,1) = OBS(NUMBER,IMA1,1)
         OBS(NUMBER,IMA,2) = OBS(NUMBER,IMA1,2)
         OBS(NUMBER,IMA,3) = OBS(NUMBER,IMA1,3)
         PVU(NUMBER,IMA,1) = PVU(NUMBER,IMA1,1)
         PVU(NUMBER,IMA,2) = PVU(NUMBER,IMA1,2)
         PVU(NUMBER,IMA,3) = PVU(NUMBER,IMA1,3)
         ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMA1)
         BETA(NUMBER,IMA)  = BETA(NUMBER,IMA1)
         O(1) = OBS(NUMBER,IMA,1)
         O(2) = OBS(NUMBER,IMA,2)
         O(3) = OBS(NUMBER,IMA,3)
         PV(1) = PVU(NUMBER,IMA,1)
         PV(2) = PVU(NUMBER,IMA,2)
         PV(3) = PVU(NUMBER,IMA,3)
         CALL DEFVIS(O,PV,IVERT,
     &               ALPHA(NUMBER,IMA),BETA(NUMBER,IMA))
      ELSE IF ( IEZOOM .GE. 3  .AND.  IEZOOM .LE. 8 ) THEN
C        ------  DEPLACEMENTS  ---------------------------
         ANGHB  = 0.
         ANGDG  = 0.
         RAPORT = 1.
         IF ( IEZOOM .EQ. 3 ) THEN
            ANGDG = ANGLEH * PI / 180.
         ELSE IF ( IEZOOM .EQ. 4 ) THEN
            ANGDG = - ANGLEH * PI / 180.
         ELSE IF ( IEZOOM .EQ. 5 ) THEN
            ANGHB = ANGLEV * PI / 180.
         ELSE IF ( IEZOOM .EQ. 6 ) THEN
            ANGHB = - ANGLEV * PI / 180.
         ELSE IF ( IEZOOM .EQ. 7 ) THEN
            RAPORT = .5
         ELSE IF ( IEZOOM .EQ. 8 ) THEN
            RAPORT = 2.
         END IF
C          OBS ET PVU CARTESIEN :
         O(1) = OBS(NUMBER,IMA1,1)
         O(2) = OBS(NUMBER,IMA1,2)
         O(3) = OBS(NUMBER,IMA1,3)
         PV(1) = PVU(NUMBER,IMA1,1)
         PV(2) = PVU(NUMBER,IMA1,2)
         PV(3) = PVU(NUMBER,IMA1,3)
         DX = O(1) - PV(1)
         DY = O(2) - PV(2)
         DZ = O(3) - PV(3)
C
C        VISEE ENTRE 0 ... 2*PI
         VISEE = ATANG( DY , DX ) + ANGDG
         XLONG = ( DX*DX + DY*DY )
         DIST  = RAPORT * SQRT( XLONG + DZ*DZ )
         XLONG = SQRT( XLONG )
C          ELEVATION ENTRE 0 ... 2*PI
         ELEVA = ATANG( DZ , XLONG ) + ANGHB
         IF(ELEVA.GT.PI)THEN
           ELEVA=ELEVA-2.*PI
         ENDIF
C          ELEVATION ENTRE +PI  -PI
         IF ( ELEVA .GT. PI/2. ) THEN
            ELEVA = PI - ELEVA
            VISEE = VISEE + PI
         END IF
         IF ( ELEVA .LT. -PI/2. ) THEN
            ELEVA = - PI - ELEVA
            VISEE = VISEE + PI
         END IF
         IF ( VISEE .GT. 2.*PI ) THEN
            VISEE = VISEE - 2. * PI
         END IF
         IF ( VISEE .LT. - 2.*PI ) THEN
            VISEE = - VISEE - 2. * PI
         END IF
C           ????
C         IF ( IROT .EQ. 1 ) THEN
C            IMA = IMA - 1
C            IF ( IMA .EQ. 0 ) IMA = 5
C            PILE(NUMBER) = IMA
C         ENDIF
C
         OBS(NUMBER,IMA,1) = DIST * COS( ELEVA ) * COS( VISEE ) + PV(1)
         OBS(NUMBER,IMA,2) = DIST * COS( ELEVA ) * SIN( VISEE ) + PV(2)
         OBS(NUMBER,IMA,3) = DIST * SIN( ELEVA ) + PV(3)
         PVU(NUMBER,IMA,1) = PV(1)
         PVU(NUMBER,IMA,2) = PV(2)
         PVU(NUMBER,IMA,3) = PV(3)
         ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMA1)
         BETA(NUMBER,IMA) = BETA(NUMBER,IMA1)
C
      ELSEIF(IEZOOM.EQ.10)THEN
C        SOFT COPY
         O(1)=OBS(NUMBER,IMA,1)
         O(2)=OBS(NUMBER,IMA,2)
         O(3)=OBS(NUMBER,IMA,3)
         PV(1)=PVU(NUMBER,IMA,1)
         PV(2)=PVU(NUMBER,IMA,2)
         PV(3)=PVU(NUMBER,IMA,3)
         ALFA=ALPHA(NUMBER,IMA)
         CALL DEFVIS(O,PV,IVERT,ALFA,BET)
         BETA(NUMBER,IMA) = BET
      ELSE
      END IF
      END
