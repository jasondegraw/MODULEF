      SUBROUTINE TRMCST(IOPTRA,ISTRES,STRESS,COOR4,DIRMAX,TREMAX,VMIMAX,
     +                  NBCROI,NBNUM,COL,VALEUR,MAXISO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : TRACE  DES CONTRAINTES  EN BIDIMENSIONNEL
C   ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  PL. GEORGE   INRIA  1987
C  .....................................................................
      INTEGER MAXISO
      INTEGER COL(MAXISO)
      REAL VALEUR(MAXISO)
      CHARACTER*4 CHAR4,CHAR72*72
      INTEGER IOPTRA(8),PILE,ISTRES(*),COL1,COL2,COULRF
      DIMENSION STRESS(*),COOR4(*)
      DIMENSION CX(4),CY(4)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XYZ(60)
      COMMON /COMCHA/ IELEM,LINDIC,IEQUI,NV,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,CMFLEC,VMIN,VMAX
      REAL VALMIN,VALMAX
C     V92 : SEUILP, FRICTI, COHES ET XNU SONT REMPLIS DANS  TRSTRW 
      COMMON/ COMSNU /SEUILP(5),COHES(5),FRICTI(5),XNU(3,10),NEPLAS
C     MODIFS SALTEL POUR AJOUT DES COULEURS
      INTEGER SPECTR,ITEST
      INTEGER COLIMP(0:10)
      REAL VALIMP(10)
      REAL SOL,CX1(3),CY1(3),FACCM
      CHARACTER*16 TXT
C

      NUMMA = PILE(NUMBER)
      X1 = XMIM(NUMBER,NUMMA)
      X2 = XMAM(NUMBER,NUMMA)
      Y1 = YMIM(NUMBER,NUMMA)
      Y2 = YMAM(NUMBER,NUMMA)
      CALL MASQU2(X1,X2,Y1,Y2) 
      CALL INQFNT(CX(1),CX(2),CX(3),CX(4)) 
C       CONVERSION EN CM. POUR LES HACHURES DANS LA LEGENDE
      FACCM = ( CX(2) - CX(1) ) / ( X2 - X1 )
      CALL INBCOL(NBCOL)
C
      IF ( IOPTRA(2) .EQ. 1 ) THEN
         VALMAX = DIRMAX
         CMAX   = VALMAX
      ELSE IF ( IOPTRA(2) .EQ. 2 ) THEN
         VALMAX = TREMAX
         CMAX   = VALMAX
      ELSE IF ( IOPTRA(2) .EQ. 3 ) THEN
         VALMAX = VMIMAX
         CMAX   = VALMAX
      ELSE IF ( IOPTRA(2) .EQ. 4 ) THEN 
C         VALMAX NON CONNU : SI COULEUR FAIRE SIMULATION
         CMAX = 1.
         DIRMAX = 1.
      ELSE IF ( IOPTRA(2) .EQ. 5 ) THEN
C         VALMAX NON CONNU : SI COULEUR FAIRE SIMULATION
         CMAX = 1.
         DIRMAX = 1.
      END IF
C      
C     NOMBRE D'ISOVALEURS = MAXISO A PRIORI
      NV = MAXISO
C     SPECTRE THERMIQUE  CHOISI A PRIORI   
      SPECTR = 3 
      IOPTRA(8) = 2 
C      VALMIN=0.
      VDIFF = ( VALMAX - VALMIN ) / (NV - 1)
      DO 1 J = 1 , NV-1
         VALEUR(J) = VALMIN + VDIFF * ( J - 1 )
 1    CONTINUE 
C     ------------------------------------------
C             SIMULATION PLASTICITE
C     ------------------------------------------  
      IF ( IOPTRA(2) .GE. 4 .AND. NBCOL .GT. 8 ) THEN
         VMI  =   1.E+30
         VMA  = - 1.E+30
         LST2 = 2 * NBCROI
         LST4 = 4 * NBCROI
         LST3 = 3 * NBCROI
         IAC1  = 1
         IAC2 = IAC1
         IAC3 = IAC1
         IAC4 = IAC1
         IPOIN = 0
         NBPOI = 10000
         DTOT  = 0.
         DO 221 J=1,NBCROI
            IF ( IPOIN .EQ. NBPOI ) GO TO 219
            IPOIN = IPOIN + 1
            D1   = STRESS( IAC2 + LST2     )
            D2   = STRESS( IAC2 + LST2 + 1 )
            D3   = STRESS( IAC2 + LST2 + 2 )
            IAC2 = IAC2 + 3
            IF ( IOPTRA(2) .EQ. 4 ) THEN
C              ---   TRACE ZONE PLASTIQUE : VON-MISES   ---
               DTOT = D1*D1 + D2*D2 - D1*D2 + 3.*D3*D3 + DTOT
               RTEST = SEUILP(1) * SEUILP(1)
            ELSE IF ( IOPTRA(2) .EQ. 5 ) THEN
C              ---   TRACE ZONE PLASTIQUE : DRUCKER-PRAGER    ---
               ALFA  = 2.*SIN(FRICTI(1)) / ( 3. - SIN(FRICTI(1) ))
               RTEST = 6.*COHES(1)*COS(FRICTI(1))/( 3.-SIN(FRICTI(1)))
               DTOT = SQRT( D1*D1 + D2*D2 - D1*D2 + 3.*D3*D3  )
     +              + ALFA*(D1+D2) + DTOT
            END IF
C
            IF ( IPOIN .NE. 1 ) GO TO 219
            LST234 = LST2 + LST3
            NBPOI = ISTRES(IAC4 + LST234 )
  219       CONTINUE
            IF ( IPOIN .NE. NBPOI ) GO TO 220
            ANG = 0.
            DTOT = DTOT / NBPOI  
            SOL  = DTOT 
            VMI  = MIN(VMI,SOL)
            VMA  = MAX(VMA,SOL) 
            IPOIN = 0
            DTOT  = 0.
  220       CONTINUE
  221    CONTINUE 
         VALMAX = VMA
         VALMIN = VMI
      END IF
C     ------------------------------------------  
C             FIN SIMULATION
C     ------------------------------------------  
      VALEUR(NV) = VALMAX
      CALL INIISO(COL,SPECTR,COLIMP,VALIMP,VALEUR,ITEST)
      PRINT*,'VALMIN = ',VALMIN,' VALMAX = ',VALMAX
      VMI =  1.E+30
      VMA = -1.E+30
C
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      DIFF = MIN( YMAF(IFEN) - YMIF(IFEN) , XMAF(IFEN) - XMIF(IFEN) )
      DISMIN = DIFF /  400.
      DISMIN = DISMIN / RAPORT
      ECHELC = ( X2 - X1 ) * CMFLEC /
     +             ( (XMAF(IFEN) - XMIF(IFEN) ) * DIRMAX )
      EPS = .001 
      IF ( IFLEC .EQ. 1  .OR. IFLEC .EQ. - 1 ) THEN
         DISTF  = ( X2 - X1 ) * EPS      /
     +            ( (XMAF(IFEN) - XMIF(IFEN) ) ) 
      ELSE 
         DISTF = VMIN
      END IF
C
C     ------   LE TRACE   ------
C
      EPS  = ABS(VALMAX-VALMIN)/(MAXISO*10.)
      LST2 = 2 * NBCROI
      LST4 = 4 * NBCROI
      LST3 = 3 * NBCROI
      IAC1  = 1
      IAC2 = IAC1
      IAC3 = IAC1
      IAC4 = IAC1
      IPOIN = 0
      NBPOI = 10000
      DTOT  = 0.
      NEPLAS = 0    
      ITRAIT = IOPTRA(6)
      CALL DRAW3(ITRAIT)
      IF (NBCOL.LE. 8) THEN
C              PAS LA COULEUR DU FOND POUR LES FACES
        COL1 = COULRF(-1)
C              COULEUR DU FOND POUR LES ARETES
        COL2 = 0
        DO 321 I=1,NV
          COL(I)=-32000
321     CONTINUE
      ELSE
C              COULEUR FACE
        COL1 = COULRF(10)
C              COULEUR D'ARETE  ...............????
        COL2 = COULRF(15)
      END IF
      DO 21 J=1,NBCROI
         IF ( IPOIN .EQ. NBPOI ) GO TO 19
         IPOIN = IPOIN + 1
         IF ( IOPTRA(2) .LT. 4 ) THEN
            D1   = STRESS( IAC2 + LST2     ) * ECHELC
            D2   = STRESS( IAC2 + LST2 + 1 ) * ECHELC
            D4   = STRESS( IAC2 + LST2 + 2 )
            D5   = STRESS( IAC2 + LST2 + 3 )
            IAC2 = IAC2 + 4
         ELSE
            D1   = STRESS( IAC2 + LST2     )
            D2   = STRESS( IAC2 + LST2 + 1 )
            D3   = STRESS( IAC2 + LST2 + 2 )
            IAC2 = IAC2 + 3
         END IF
         IF ( IOPTRA(2) .EQ. 1 ) THEN
C           ---   TRACE DES CONTRAINTES PRINCIPALES  ---
            XX   = STRESS( IAC1     )
            YY   = STRESS( IAC1 + 1 )
            DIR1 = STRESS( IAC3 + LST2 + LST4     )
            DIR2 = STRESS( IAC3 + LST2 + LST4 + 1 )
            IAC1 = IAC1 + 2
            IAC3 = IAC3 + 2
            CALL TRCROI(XX,YY,D1,DIR1,DIR2,D2,COL1,COL2,IFLEC,DISTF)
            GO TO 20
         ELSE IF ( IOPTRA(2) .EQ. 2 ) THEN
C           ---   TRACE SELON LE CRITERE DE TRESCA   ---
            DTOT = D4 + DTOT
         ELSE IF ( IOPTRA(2) .EQ. 3 ) THEN
C           ---   TRACE SELON LE CRITERE DE VON-MISES --
            DTOT = SQRT( D5 ) + DTOT
         ELSE IF ( IOPTRA(2) .EQ. 4 ) THEN
C           ---   TRACE ZONE PLASTIQUE : VON-MISES   ---
            DTOT = D1*D1 + D2*D2 - D1*D2 + 3.*D3*D3 + DTOT
            RTEST = SEUILP(1) * SEUILP(1)
         ELSE IF ( IOPTRA(2) .EQ. 5 ) THEN
C           ---   TRACE ZONE PLASTIQUE : DRUCKER-PRAGER    ---
            ALFA  = 2.*SIN(FRICTI(1)) / ( 3. - SIN(FRICTI(1) ))
            RTEST = 6.*COHES(1)*COS(FRICTI(1))/( 3. - SIN(FRICTI(1) ))
            DTOT = SQRT( D1*D1 + D2*D2 - D1*D2 + 3.*D3*D3  )
     +         + ALFA*(D1+D2) + DTOT
         END IF
C
         IF ( IPOIN .NE. 1 ) GO TO 19
         IF ( IOPTRA(2) .LT. 4 ) THEN
            LST234 = LST2 + LST4 + LST2
         ELSE
            LST234 = LST2 + LST3
         END IF
         NBPOI = ISTRES(IAC4 + LST234 )
         NCGE = 4  
         CX(4) = 0.
         CY(4) = 0.
         DO 16 K=1,4
            IA = IAC4 + LST234 + K
            IA = ISTRES(IA)
            IF ( IA .EQ. 0 ) GO TO 17
            IA1 = 1 + 2 * IA - 2
            CX(K) = COOR4(IA1     )
            CY(K) = COOR4(IA1 + 1 )
   16    CONTINUE
         GO TO 18
   17    NCGE = 3
   18    CONTINUE
         IAC4 = IAC4 + 5
   19    CONTINUE
         IF ( IPOIN .NE. NBPOI ) GO TO 20
         ANG = 0.
         DTOT = DTOT / NBPOI  
         SOL=DTOT
         VMI=MIN(VMI,SOL)
         VMA=MAX(VMA,SOL)
         IF ( IOPTRA(2) .GE. 4 ) THEN 
            IF ( ABS ( (DTOT-RTEST)/RTEST ) .GT. 1.E-06 ) GO TO 201
            DTOT = CMAX / 10. 
            NEPLAS = NEPLAS + 1 
         END IF
         IF ( DTOT .LE. .1E-12 ) GO TO 20
         DIST = DISMIN * CMAX / DTOT 
C
         IF ( IOPTRA(1) .EQ. 4 ) THEN 
            XG = CX(1) + CX(2) + CX(3) + CX(4)
            YG = CY(1) + CY(2) + CY(3) + CY(4) 
            XG = XG / NCGE
            YG = YG / NCGE
            DO 26 JJ=1,NCGE
               CX(JJ) = XG + SHRINK * ( CX(JJ) - XG )
               CY(JJ) = YG + SHRINK * ( CY(JJ) - YG )
   26       CONTINUE
         END IF 
C        ------  TRACE EN HACHURES   ------
         IF ( NBCOL .LE.  8 )  THEN  
            CALL HACHUN(NCGE,CX,CY,ANG,DIST)
            DO 161 IZONE = 1 , NV-1
               IF ( (SOL+EPS).GE.VALEUR(IZONE)
     +              .AND. SOL.LT.VALEUR(IZONE+1) ) THEN
                  GO TO 171
               END IF
 161       CONTINUE
           IZONE = 1
           IF ( SOL .GE. VALEUR(NV) ) THEN
             IZONE = NV
           ELSE
              PRINT *,' ERREUR S.P.TRMCST : SOL EN DEHORS DE VALEUR'
           END IF
 171       CONTINUE 
           COL(IZONE) = 1000 * DIST * FACCM
         ELSE
C        ------  TRACE EN REMPLISSAGE   ------
           DO 160 IZONE = 1 , NV-1
              IF ( (SOL+EPS).GE.VALEUR(IZONE)
     +             .AND. SOL.LT.VALEUR(IZONE+1) ) THEN
               GO TO 170
              END IF
 160       CONTINUE
           IZONE = 1
           IF ( SOL .GE. VALEUR(NV) ) THEN
              IZONE = NV
           ELSE
              PRINT *,' ERREUR S.P.TRMCST : SOL EN DEHORS DE VALEUR'
           END IF
 170       CONTINUE
           CALL POLY2F(CX,CY,3,COL(IZONE),COULRF(4),2)
           IF ( NCGE .EQ. 4 ) THEN
             CX1(1) = CX(1)
             CX1(2) = CX(3)
             CX1(3) = CX(4)
             CY1(1) = CY(1)
             CY1(2) = CY(3)
             CY1(3) = CY(4)
             CALL POLY2F(CX1,CY1,3,COL(IZONE),COULRF(4),2)
           ENDIF
         ENDIF
  201    IPOIN = 0
         DTOT  = 0.
   20    CONTINUE
   21 CONTINUE
      PRINT*,' EXTREMA: VMI = ',VMI,' VMA = ',VMA,' NV = ',NV
      IF (NBCOL.LE. 8 .AND. IOPTRA(2) .NE. 1 ) THEN
C       ANALYSE DE COL  POUR LES VALEURS NON INITIALISEES
        IMIN=0
        IMAX=0
        DO 521 I=1,NV
          IF(COL(I).NE.-32000)THEN
            IMIN=I
            GOTO 451
          ENDIF
 521    CONTINUE
451     CONTINUE
        DO 522 I=NV,1,-1
          IF(COL(I).NE.-32000)THEN
            IMAX=I
            GOTO 452
          ENDIF
522     CONTINUE
452     CONTINUE
        IF(IMIN.EQ.IMAX)THEN
C          ERREUR 
           IF ( IOPTRA(2) .LT. 4 ) THEN
              CALL TILT 
           ELSE
             DO 524 I=1,NV 
                COL(I) = 1.2345
  524        CONTINUE 
             RETURN
           END IF
        ENDIF
        DO 523 I=1,NV
          DC=(COL(IMAX)-COL(IMIN))/FLOAT(IMAX-IMIN)
          COL(I)=COL(IMIN)+(I-IMIN)*DC
523     CONTINUE
      ENDIF
      END
