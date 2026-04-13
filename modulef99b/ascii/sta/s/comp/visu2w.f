       SUBROUTINE VISU2W(M,XM)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  1) INITIALISATION DU TERMINAL , DES 10 FENETRES
C  2) APPEL DU S.P. IMAGE2 POUR :
C       - LA RESRAURATION
C       - L'ENCOMBREMENT DE L'IMAGE2
C 3)    - TRACE DE LA I-EME (1 A 6) MICROCONTRAINTE ASSOCIE A LA
C         CONTRAINTE MACROSCOPIQUE = MACRO (1 = S11, 2 = S22,...6 = S12
C                                           7 = QUELCONQUE)
C .....................................................................
      CHARACTER*1 CHOIX, CHOIXT, CHAINE*80, MAJUSC
      CHARACTER*60 TEXTE,TEXTE1*80,TEXTE2*105,TEXTE3*80,BUFF*10,BUFF1*10
      INTEGER NEQUI, MAXLEG, MAXLEV
      REAL DISMIN
      PARAMETER(NEQUI=200,DISMIN=.01,MAXLEG=7,MAXLEV=6*4)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
C     MEMOIRE DE LA CHAINE 'STRING' POUR DEFDEV
      COMMON/COMTRC/STRING
      CHARACTER*72 STRING
      COMMON/ COMSAU /MEM(16),RMEM(64)
      REAL VMIN,VMAX
      COMMON /MICROS/NE,NNOEU,IANCGE,IAXEL,IAYEL,IAS11,IAS22,IAS33,
     &               IAS23,IAS13,IAS12,IAXFP,IAYFP,IAFXYZ,
     &               IAMICR,VMIN(7,8),VMAX(7,8)
      INTEGER LARET,TTARET
      REAL COOR4,XMI,XMA,YMI,YMA
      COMMON/TRACMO/LARET,TTARET(4,2000),COOR4(2,1000),XMI,XMA,YMI,YMA
      INTEGER M(*), COL(NEQUI), LEVEL,LEV,INFLEV,SUPLEV, COULRF, P3(3),
     &        MACRO
      REAL VALEUR(NEQUI) , VALBAS(NEQUI), SIJ(6),XM(*),XX,YY,
     &     X(4),Y(4),SOL, POSIT(3),DIRECR(3)
      REAL  ECRAN(4),MASQUE(4,MAXLEV),F(4,MAXLEV),EXTREM(4),LARGFX,
     &      ESPAFX,HAUTFY,ESPAFY,VMINIM,VMAXIM, EPS
      LOGICAL FCUR , FFAC , FORCE 
      INTEGER SOFTFI
      EXTERNAL COULRF
      EXTERNAL SEGT2D,POLIC3

      include 'key_board.ins'

C
      DATA P3 / 2 , 3 , 1 /
 1000 FORMAT(' ***          CHOIX DE LA MACROCONTRAINTE          ***',/,
     &       ' *   CHOIX = 1 : CONTRAINTE MACROSCOPIQUE S11 = 100  *',/,
     &       ' *   CHOIX = 2 : CONTRAINTE MACROSCOPIQUE S22 = 100  *',/,
     &       ' *   CHOIX = 3 : CONTRAINTE MACROSCOPIQUE S33 = 100  *',/,
     &       ' *   CHOIX = 4 : CONTRAINTE MACROSCOPIQUE S23 = 100  *',/,
     &       ' *   CHOIX = 5 : CONTRAINTE MACROSCOPIQUE S13 = 100  *',/,
     &       ' *   CHOIX = 6 : CONTRAINTE MACROSCOPIQUE S12 = 100  *',/,
     &       ' *   CHOIX = 7 : CONTRAINTE MACROSCOPIQUE QUELCONQUE *',/,
     &       ' --> CHOIX = ? ')
 1001 FORMAT(' --> ',(A), ' = ? ')
 1002 FORMAT(' ***                 CHOIX DU TRACE                ***',/,
     &       ' *    T  : TOUTES LES MICROCONTRAINTES               *',/,
     &       ' *    1  : MICROCONTRAINTE SIGMA11                   *',/,
     &       ' *    2  : MICROCONTRAINTE SIGMA22                   *',/,
     &       ' *    3  : MICROCONTRAINTE SIGMA33                   *',/,
     &       ' *    4  : MICROCONTRAINTE SIGMA23                   *',/,
     &       ' *    5  : MICROCONTRAINTE SIGMA13                   *',/,
     &       ' *    6  : MICROCONTRAINTE SIGMA12                   *',/,
     &       ' *    7  : TRESCA                                    *',/,
     &       ' *    8  : VON MISES                                 *',/,
     &       ' *    F  : FORCE A L  INTERFACE FIBRE-RESINE         *',/,
     &       ' --> CHOIX = ? ')
 1003 FORMAT(' | X = ',F5.2,' | Y = ',F5.2,' | FX = ',G10.4,
     &       ' | FY = ',G10.4,' | FZ = ',G10.4,' |')
 1004 FORMAT(' | ELEMENT : ',I4,' | ',A10,G10.4,' |')
C ---------------------------------------------------------
C ---  CHOIX DE LA MACROCONTRAINTE ET DE LA MICROCONTRAINTE
C ---------------------------------------------------------
      IPERF = 1
      IREST = 1
      SOFTFI=0
 2000 CONTINUE
      FORCE = .FALSE.
      IMPRIM = IINFO('IMPRIMANTE')
 1    WRITE(IMPRIM,1000)
      CALL LIBENT(MACRO)
      IF( MACRO .LT. 1 .OR. MACRO .GT. 7 ) THEN
        PRINT *,'** CHOIX NON PREVU **'
        GO TO 1
      END IF
      IF( MACRO .EQ. 7 ) THEN
        WRITE(IMPRIM,1001) 'S11'
        CALL LIBRSP( SIJ(1) )
        WRITE(IMPRIM,1001) 'S22'
        CALL LIBRSP( SIJ(2) )
        WRITE(IMPRIM,1001) 'S33'
        CALL LIBRSP( SIJ(3) )
        WRITE(IMPRIM,1001) 'S23'
        CALL LIBRSP( SIJ(4) )
        WRITE(IMPRIM,1001) 'S13'
        CALL LIBRSP( SIJ(5) )
        WRITE(IMPRIM,1001) 'S12'
        CALL LIBRSP( SIJ(6) )
      END IF
 2    WRITE(IMPRIM,1002)
      CALL LIBMAJ(CHOIX)
      IF( MAJUSC(CHOIX) .EQ. 'F' ) THEN
        FORCE = .TRUE.
      ELSEIF( LGE(CHOIX,'1') .AND. LLE(CHOIX,'8') ) THEN
        READ(CHOIX,'(I1)') MICRO
      ELSE
        PRINT *,'** CHOIX = ', CHOIX ,' NON PREVU **'
        GOTO 2
      END IF
C --------------------------------------------------------------------
C --- RESTAURATION MAILLLAGE ET VALEURS MICROCONTRAINTES ELEMENTAIRES
C --------------------------------------------------------------------
      CALL IMAGE2(M,M,EXTREM(1),EXTREM(2),EXTREM(3),EXTREM(4),SIJ,MACRO,
     +            IREST)
      IF( IREST .EQ. 1 ) THEN
        DO 4 J = 1 , 7
          DO 3 I=1,4
            MASQUE(I,J)=EXTREM(I)
 3        CONTINUE
 4      CONTINUE
        IREST = 2
      END IF
 3000 CONTINUE
      IF( IPERF .EQ. 1 ) THEN
C --------------------------------------------------------
C ---   INITIALISATION DU TERMINAL
C --------------------------------------------------------
        IPERF = 2
        IF(SOFTFI.EQ.1) THEN 
C        -- OUVERTURE DU TERMINAL DE SOFCOPIE (FIN SOFCOPIE)
         CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
         CALL INQCUR(FCUR)
        ELSEIF(SOFTFI.EQ.0)THEN
C        -- TYPE DU TERMINAL ( PREMIER PASSAGE ) :
          ITERM = 0
          CALL DEFDEV(ITERM,IPAR,IPAR(7),CHAINE)
        END IF
C       -- INQUIRE DE LA QUALITEE MAXI DU TEXTE
        CALL INQMQT(IMQT)
C       -- INQUIRE SI EFFACEMENT SELECTIF
        CALL INQFAC(FFAC)
C       -- INQUIRE NB DE COULEURS + INITIALISATION INDICES DES COULEURS 
        CALL INBCOL(NBCOLO)
        CALL INICOL
        CALL CLIP(.TRUE.)
C       -- INQUIRE SI INPUT SUR CE DEVICE
        CALL INQCUR(FCUR)
        IF( FCUR ) THEN
          CALL SZSCRI(ECRAN(1),ECRAN(2),ECRAN(3),ECRAN(4))
        ELSE
C       -- TRACES SANS POSSIBILITE D'ENTREE (SOURIS)
          CALL SZSCRN(ECRAN(1),ECRAN(2),ECRAN(3),ECRAN(4))
        END IF
C --------------------------------------------------------
C ---   LES FENETRES
C --------------------------------------------------------
C ---   LARGEUR , HAUTEUR , ESPACEMENT DES FENETRES
        LARGFX = ( ECRAN(2) - ECRAN(1) ) / 3.1
        ESPAFX = ( ECRAN(2) - ECRAN(1) - 3.*LARGFX ) / 4.
        HAUTFY = ( ECRAN(4) - ECRAN(3) ) / 2.35
        ESPAFY = ( ECRAN(4) - ECRAN(3) - 2.*HAUTFY ) / 7.
C       -- MICROCONTRAINTE S11
        F(1,1) = ECRAN(1) + ESPAFX
        F(2,1) = F(1,1) + LARGFX
        F(3,1) = ECRAN(3) + HAUTFY + 4.*ESPAFY
        F(4,1) = F(3,1) + HAUTFY
C       -- MICROCONTRAINTE S22
        F(1,2) = F(2,1) + ESPAFX
        F(2,2) = F(1,2) + LARGFX
        F(3,2) = F(3,1)
        F(4,2) = F(4,1)
C       -- MICROCONTRAINTE S33
        F(1,3) = F(2,2) + ESPAFX
        F(2,3) = F(1,3) + LARGFX
        F(3,3) = F(3,1)
        F(4,3) = F(4,1)
C       -- MICROCONTRAINTE S23
        F(1,4) = F(1,1)
        F(2,4) = F(2,1)
        F(3,4) = ECRAN(3) + 3.*ESPAFY
        F(4,4) = F(3,4) + HAUTFY
C       -- MICROCONTRAINTE S13
        F(1,5) = F(1,2)
        F(2,5) = F(2,2)
        F(3,5) = F(3,4)
        F(4,5) = F(4,4)
C       -- MICROCONTRAINTE S12
        F(1,6) = F(1,3)
        F(2,6) = F(2,3)
        F(3,6) = F(3,4)
        F(4,6) = F(4,4)
C       -- 7 -EME FENETRE (PLEIN ECRAN)
        F(1,7)  = F(1,4)
        F(2,7)  = F(2,6)
        F(3,7)  = F(3,4)
        F(4,7)  = F(4,3)
C       -- 8 -EME FENETRE (HAUT) LEGENDE VALEURS-COULEURS
        F(1,8)  = F(1,1)
        F(2,8)  = F(2,3)
        F(3,8)  = ECRAN(4) - 3.*ESPAFY
        F(4,8)  = ECRAN(4)
C       -- 9 -EME FENETRE (BAS) LEGENDE VALEURS DE LA MACROCONTRAINTE
        F(1,9) = F(1,4)
        F(2,9) = F(2,6)
        F(3,9) = ECRAN(3)
        F(4,9) = ECRAN(3) + 3.*ESPAFY
      END IF
      GO TO 5000
C ---------------------------------------------------------------------
C --- POSSIBILITE D'ENTREE (SOURIS)
C ---------------------------------------------------------------------
 4000 CONTINUE
C --- DEFINITION DES CONDITIONS D'ENTREE DES COORDONNEES.
      CALL MASQUI(ECRAN(1),ECRAN(2),ECRAN(3),ECRAN(4))
      CALL FENTRI(ECRAN(1),ECRAN(2),ECRAN(3),ECRAN(4))
C     REMARQUE: LE MASQUE ET LA FENETRE D'ENTREE ETANT EGAUX A L'ECRAN
C     LES COORDONNEES ENTREES SERONT EN C.M. SUR L'ECRAN. CECI PERMET
C     DE SAVOIR LA FENETRE DESIGEE AU MOMENT OU IL A CHOISI SON ORDRE
 4100 CALL GETXYC(XX,YY,CHOIXT)

      IF(CHOIXT.EQ.REDRAW)GOTO 3000   ! RETRACE

C      --- FENETRE MONTREE AU MOMENT OU IL A CHOISI SON ORDRE?
      LEV = -1
      DO 5 I = INFLEV , SUPLEV
        IF( XX .GE. F(1,I) .AND. XX .LE. F(2,I)
     &    .AND. YY .GE. F(3,I) .AND. YY .LE. F(4,I) ) THEN
          LEV = I
          IF(LEV .LE. 6) MICRO = LEV
          GO TO 4200
        END IF
 5    CONTINUE
      IF(LEV .EQ. -1) THEN
        PRINT*,'VOUS N''AVEZ PAS MONTRE UNE FENETRE: RECOMMENCEZ !'
        GOTO 4100
      END IF
 4200 CONTINUE
C     --- ANALYSE DE CHOIXT
      IF( MAJUSC(CHOIXT) .EQ. 'Q' ) THEN
C     -- QUIT FINIR
        CALL ENDDEV(ABS(ITERM))
        STOP
      ELSEIF( MAJUSC(CHOIXT) .EQ. 'F' ) THEN
C       -- FORCE D'INTERFACE
        FORCE = .TRUE.
        CHOIX = CHOIXT
      ELSEIF( MAJUSC(CHOIXT) .EQ. 'T' ) THEN
C       -- TOUTES LES MICROCONTRAINTES
        FORCE = .FALSE.
        CHOIX = CHOIXT
      ELSEIF( LGE(CHOIXT,'1') .AND. LLE(CHOIXT,'8') ) THEN
C       --- UNE MICROCONTRAINTE PLEIN ECRAN
        FORCE = .FALSE.
        CHOIX = CHOIXT
      ELSEIF( MAJUSC(CHOIXT) .EQ. 'N' ) THEN
C       ---  NOUVELLE MACROCONTRAINTE
        GO TO 2000
      ELSEIF( MAJUSC(CHOIXT) .EQ. 'H' ) THEN
C       HARDCOPY DE L'ECRAN
        CALL HARDCP(0,0)
        CALL BIP(1)
        GO TO 2000
      ELSEIF( MAJUSC(CHOIXT) .EQ. 'S' ) THEN
C       -- SOFTCOPIE : ON SAUVE LES ANCIENNES OPTIONS + ENDDEV
        IPERF = 1
        J = 0
        J = J + 1
        MEM(J) = ITERM
        DO 27 I = 1 , 10
          J = J + 1
          MEM(J) = IPAR(I)
 27     CONTINUE
        CALL ENDDEV(-ABS(ITERM))
        GO TO 3000
      ELSEIF( MAJUSC(CHOIXT) .EQ. 'V' )THEN
C       -- RECUPERER LA VALEUR DE LA CONTRAINTE ET L'IMPRIMER
C       (FENETRE LEV , POINT XX , YY)
C       CALCUL DE EXTREM (MASQUE NON DEFORMANT) A PARTIR DE MASQUE ET F
        CALL QMSQ(MASQUE(1,LEV),F(1,LEV),EXTREM)
        XFLEV = XX - F(1,LEV)
        YFLEV = YY - F(3,LEV)
        XMLEV =XFLEV*(EXTREM(2)-EXTREM(1))/(F(2,LEV)-F(1,LEV))
        YMLEV =YFLEV*(EXTREM(4)-EXTREM(3))/(F(4,LEV)-F(3,LEV))
        XX = XMLEV + EXTREM(1)
        YY = YMLEV + EXTREM(3)
        IF( FORCE ) THEN
C         -- VALEUR DE LA FORCE D'INTERFACE
          I0 = 1
          D0 = (XX-XM(IAXFP))*(XX-XM(IAXFP))
     &       + (YY-XM(IAYFP))*(YY-XM(IAYFP))
          DO 6 I = 2 ,  NNOEU
            X(1) = XM(IAXFP+I-1)
            Y(1) = XM(IAYFP+I-1)
            D1 = (XX-X(1))*(XX-X(1)) + (YY-Y(1))*(YY-Y(1))
            IF( D1 .LT. D0 ) THEN
              I0 = I
              D0 = D1
            END IF
 6        CONTINUE
          EPS = (XM(IAXFP)-XM(IAXFP+1))*(XM(IAXFP)-XM(IAXFP+1))
     &        + (XM(IAYFP)-XM(IAYFP+1))*(XM(IAYFP)-XM(IAYFP+1))
          IF( D0 .LT. EPS ) THEN
            X(1) = XM(IAXFP+I0-1)
            Y(1) = XM(IAYFP+I0-1)
            FX = XM( IAFXYZ + 3 * (I0 - 1)     )
            FY = XM( IAFXYZ + 3 * (I0 - 1) + 1 )
            FZ = XM( IAFXYZ + 3 * (I0 - 1) + 2 )
            WRITE(IMPRIM,1003) X(1),Y(1),FX,FY,FZ
          END IF
        ELSEIF( MICRO .LE. 8 ) THEN
C         VALEUR DE LA MICROCONTRAINTE
          IXY = 0
          DO 11 IEL = 1 , NE
            IPASSE = 1
            NCGE   = M(IANCGE + IEL -1)
            DO 7 I = 1 , NCGE
              X(I) = XM(IAXEL + IXY + I - 1)
              Y(I) = XM(IAYEL + IXY + I - 1)
 7          CONTINUE
            IXY  = IXY + NCGE
 8          CONTINUE
C           TEST DE REJECTION RAPIDE
            IF( XX .LT. MIN(X(1),X(2),X(3)) ) GO TO 10
            IF( XX .GT. MAX(X(1),X(2),X(3)) ) GO TO 10
            IF( YY .LT. MIN(Y(1),Y(2),Y(3)) ) GO TO 10
            IF( YY .GT. MAX(Y(1),Y(2),Y(3)) ) GO TO 10
C           TEST DE REJECTION EXACTE
            DO 9 K = 1 , 3
              V11 = X(P3(K)) - X(K)
              V21 = Y(P3(K)) - Y(K)
              V12 = XX - X(K)
              V22 = YY - Y(K)
              AIRETA = V11*V22 - V12*V21
              IF( AIRETA .LT. 0.) GO TO 10
 9          CONTINUE
C           LE IEL-IEM ELEMENT EST LE BON
            SOL = XM( IAMICR + IEL -1 + NE*(MICRO-1) )
            BUFF1 = 'SIGMA'
            IF(MICRO .EQ. 1) THEN
              BUFF1 = BUFF1(1:5)//'11 = '
            ELSEIF(MICRO .EQ. 2) THEN
              BUFF1 = BUFF1(1:5)//'22 = '
            ELSEIF(MICRO .EQ. 3) THEN
              BUFF1 = BUFF1(1:5)//'33 = '
            ELSEIF(MICRO .EQ. 4) THEN
              BUFF1 = BUFF1(1:5)//'23 = '
            ELSEIF(MICRO .EQ. 5) THEN
              BUFF1 = BUFF1(1:5)//'13 = '
            ELSEIF(MICRO .EQ. 6) THEN
              BUFF1 = BUFF1(1:5)//'12 = '
            ELSEIF(MICRO .EQ. 7) THEN
              BUFF1 = 'TRESCA  = '
            ELSEIF(MICRO .EQ. 8) THEN
              BUFF1 = 'MISES   = '
            END IF
            WRITE(IMPRIM,1004) IEL,BUFF1,SOL
            GO TO 4100
 10         CONTINUE
            IF(NCGE .EQ. 4 .AND. IPASSE .EQ. 1) THEN
C             LE QUADRANGLE EST DECOUPE EN 2 TRIANGLES
              X(2) = X(3)
              Y(2) = Y(3)
              X(3) = X(4)
              Y(3) = Y(4)
              IPASSE = 2
              GO TO 8
            END IF
 11       CONTINUE
        END IF
        GO TO 4100
      ELSE
C       -- CHOIXT INCONNU : ON IMPRIME LE MENU
        NBRE  = 42
        LEVEL = LEV
        DIFFX = F(2,LEVEL) - F(1,LEVEL)
        DIFFY = F(4,LEVEL) - F(3,LEVEL)
        PAVE = MIN ( DIFFX / REAL(NBRE) , DIFFY / 34. )
        CALL FENTR2(F(1,LEVEL),F(2,LEVEL),F(3,LEVEL),F(4,LEVEL))
        CALL MASQU2(0.,DIFFX,0.,DIFFY)
        CALL FAC(F(1,LEVEL))
        CALL LIGH3(-1,-1,COULRF(-1))
        CALL LIMITS(0)
        POSIT(1) = MAX( 0. , ( DIFFX - REAL(NBRE*PAVE) ) / 2. )
        POSIT(3) = 0.
        DO 298 I = 1 , 16
          IF(I .EQ. 1) THEN
            TEXTE1 = ' *           CHOIX DU TRACE             *'
          ELSEIF(I .EQ. 2) THEN
            TEXTE1 = '   T  : TOUTES LES MICROCONTRAINTES      '
          ELSEIF(I .EQ. 3) THEN
            TEXTE1 = '   1  : MICROCONTRAINTE SIGMA11          '
          ELSEIF(I .EQ. 4) THEN
            TEXTE1 = '   2  : MICROCONTRAINTE SIGMA22          '
          ELSEIF(I .EQ. 5) THEN
            TEXTE1 = '   3  : MICROCONTRAINTE SIGMA33          '
          ELSEIF(I .EQ. 6) THEN
            TEXTE1 = '   4  : MICROCONTRAINTE SIGMA23          '
          ELSEIF(I .EQ. 7) THEN
            TEXTE1 = '   5  : MICROCONTRAINTE SIGMA13          '
          ELSEIF(I .EQ. 8) THEN
            TEXTE1 = '   6  : MICROCONTRAINTE SIGMA12          '
          ELSEIF(I .EQ. 9) THEN
            TEXTE1 = '   7  : TRESCA                           '
          ELSEIF(I .EQ. 10) THEN
            TEXTE1 = '   8  : VON MISES                        '
          ELSEIF(I .EQ. 11) THEN
            TEXTE1 = '   F  : FORCE A L INTERFACE FIBRE-RESINE '
          ELSEIF(I .EQ. 12) THEN
            TEXTE1 = '   N  : NOUVELLE MACROCONTRAINTE  '
          ELSEIF(I .EQ. 13) THEN
            TEXTE1 = '   S  : SOFTCOPIE    ;     H : HARDCOPIE '
          ELSEIF(I .EQ. 14) THEN
            TEXTE1 = '   V  : VALEUR   '
          ELSEIF(I .EQ. 15) THEN
            TEXTE1 = '   Q  : FIN  '
          ELSEIF(I .EQ. 16) THEN
            TEXTE1 = '   -->  CHOIX = ? '
          END IF
          POSIT(2) = DIFFY - 2. * REAL(I) * PAVE
          IF( IMQT .EQ. 0 ) THEN
C           -- HARD WARE
            CALL DRW3TX( PAVE,0.,0 )
            CALL TXT2D(TEXTE1,NBRE,POSIT(1),POSIT(2))
          ELSE
C           -- DIRECR(1:3) DIR D'ECRITURE, DEPLACT ENTRE 2 CARACTERES  
            ANGLE = 0.
            DIRECR(1) = PAVE
            DIRECR(2) = 0.
            DIRECR(3) = 0.
            CALL DRAW3(0)
            CALL STRSFT(TEXTE1,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                  PAVE*.8,PAVE,SEGT2D,POLIC3)
          END IF
 298    CONTINUE
        GO TO 4100
      END IF
C ---------------------------------------------------------------------
C --- ANALYSE DU CHOIX DE TRACE (ICI, LEV EST LA FENETRE MONTRE)
C ---------------------------------------------------------------------
 5000 CONTINUE
      IF( MAJUSC(CHOIX) .EQ. 'T' ) THEN
C       -- ON TRACE TOUTES LES COMPOSANTES DES MICROCONTRAINTES
        VMINIM= MIN( VMIN(MACRO,1), VMIN(MACRO,2), VMIN(MACRO,3),
     &               VMIN(MACRO,4), VMIN(MACRO,5), VMIN(MACRO,6) )
        VMAXIM= MAX( VMAX(MACRO,1), VMAX(MACRO,2), VMAX(MACRO,3),
     &               VMAX(MACRO,4), VMAX(MACRO,5), VMAX(MACRO,6) )
        INFLEV = 1
        SUPLEV = 6
      ELSEIF( LGE(CHOIX,'1') .AND. LLE(CHOIX,'8') ) THEN
C       -- ON TRACE QU'UNE COMPOSANTE DES MICROCONTRAINTES (PLEIN ECRAN)
        READ(CHOIX,'(I1)') MICRO
        INFLEV = 7
        SUPLEV = 7
        VMINIM = VMIN(MACRO,MICRO)
        VMAXIM = VMAX(MACRO,MICRO)
      ELSEIF( MAJUSC(CHOIX) .EQ. 'F' ) THEN
C       -- ON TRACE LES FORCES D'INTERFACE
        INFLEV = 7
        SUPLEV = 7
      END IF
C ---------------------------------------------------------------------
C --- TRACES DE(S) MICRO(S) OU FORCE ( LEVEL = INFLEV A SUPLEV )
C ---------------------------------------------------------------------
      CALL CLEAN
      ITRAIT = 0
      CALL DRAW3(ITRAIT)
      CALL THICK(0.01)
      IF( CHOIX .NE. 'F' .AND. CHOIX .NE. 'F' ) THEN
C       -- TABLEAU : COL(NEQUI) , VALEUR(NEQUI) , VALBAS(MAXBAS)
        CALL VALCOL(COL,NEQUI,VALEUR,VMINIM,VMAXIM,VALBAS,NBCOBA)
      END IF
C     -- BOUCLE SUR LES TRACES
      EPS = ABS(VMAXIM-VMINIM) / 100.
      DO 20 LEVEL = INFLEV ,SUPLEV
C       CALCUL DE EXTREM (MASQUE NON DEFORMANT) A PARTIR DE MASQUE ET F
        CALL QMSQ(MASQUE(1,LEVEL),F(1,LEVEL),EXTREM)
        CALL MASQU2(EXTREM(1),EXTREM(2),EXTREM(3),EXTREM(4))
        CALL FENTR2(F(1,LEVEL),F(2,LEVEL),F(3,LEVEL),F(4,LEVEL))
        CALL FAC(F(1,LEVEL))
        CALL LIGH3(-1,-1,COULRF(-1))
        CALL LIMITS(0)
        IF( FORCE ) THEN
C ---------------------------------------------------------------------
C ---     TRACE DES FORCES D'INTERFACE ( LEVEL = 7 )
C ---------------------------------------------------------------------
          IF(NBCOLO .GE. 8) CALL SETCOL(0.,0.,1.)
          DO 12 J=1,LARET
            IF( TTARET(4,J) .NE. 2 ) THEN
              IEX1 = TTARET(1,J)
              IEX2 = TTARET(2,J)
              X(1) = COOR4(1,IEX1)
              Y(1) = COOR4(2,IEX1)
              X(2) = COOR4(1,IEX2)
              Y(2) = COOR4(2,IEX2)
              CALL MOV2TO(X(1),Y(1))
              CALL LIN2TO(X(2),Y(2))
            END IF
 12       CONTINUE
          DIRMAX = 0.
          DO 13 J = 1 , NNOEU
            K = IAFXYZ + 3 * (J - 1)
            FX = ABS( XM( K     ) )
            FY = ABS( XM( K + 1 ) )
            FZ = ABS( XM( K + 2 ) )
            DIRMAX = MAX(DIRMAX,FX,FY,FZ)
 13       CONTINUE
          IFLEC  = 1
          CMFLEC = 2.
          VALMIN = 0.
          ECHELC = (EXTREM(2)-EXTREM(1))*CMFLEC /
     &            ((F(2,LEVEL)-F(1,LEVEL))*DIRMAX)
          DISTF =  (EXTREM(2)-EXTREM(1))*VALMIN /
     &            ( F(2,LEVEL)-F(1,LEVEL) )
          DO 14 J = 1 , NNOEU
            X(1) = XM(IAXFP+J-1)
            Y(1) = XM(IAYFP+J-1)
            K = IAFXYZ + 3 * (J - 1)
            FX = XM( K     )
            FY = XM( K + 1 )
            D1   = FX * ECHELC
            D2   = FY * ECHELC
            DIST = SQRT(D1*D1 + D2*D2)
            IF (DIST .GE. .1E-12) THEN
C             TRACER
              CALL TRAFLE(X(1),Y(1),DIST,D1,D2,COULRF(3),COULRF(3),
     &                    IFLEC,DISTF)
            END IF
 14       CONTINUE
          GO TO 20
        ELSE
C ---------------------------------------------------------------------
C ---     TRACE DES MICROCONTRAINTES
C ---------------------------------------------------------------------
          IXY = 0
          IF(LEVEL .LE. 6) MICRO = LEVEL
          DO 19 IEL = 1 , NE
            SOL = XM( IAMICR + IEL -1 + NE*(MICRO-1) )
            NCGE   = M(IANCGE + IEL -1)
            DO 15 I = 1 , NCGE
              X(I) = XM(IAXEL + IXY + I - 1)
              Y(I) = XM(IAYEL + IXY + I - 1)
 15         CONTINUE
            IXY  = IXY + NCGE
            IF( NBCOLO .GE. 8 ) THEN
C             -- TRACE COULEUR
              DO 16 I = 1 , NEQUI-1
                IF((SOL+EPS).GE.VALEUR(I) .AND. SOL.LT.VALEUR(I+1))THEN
                  IZONE = I
                  GO TO 17
                END IF
 16           CONTINUE
              IF( SOL .GE. VALEUR(NEQUI) ) THEN
                IZONE = NEQUI
              ELSE
                PRINT *,' ERREUR S.P.VISU2W : SOL EN DEHORS DE VALEUR'
              END IF
 17           CALL POLY2F(X,Y,NCGE,COL(IZONE),COULRF(4),2)
            ELSEIF( NBCOLO .LT. 8 ) THEN
C             -- TRACE NOIR ET BLANC ( HACHURAGE )
              CALL MOV2TO(X(1),Y(1))
              DO 18 J=2,NCGE
                CALL LIN2TO(X(J),Y(J))
 18           CONTINUE
              CALL LIN2TO(X(1) , Y(1))
              IF(ABS(SOL) .LT. 1.E-07) GO TO 19
              IF(SOL .LT. 0.) THEN
                ANG = 3.141592/2.
              ELSE
                ANG = 0.
              END IF
              DIST = DISMIN * VMAXIM / SOL
              DIST = ABS(DIST)
              CALL HACHUN(NCGE,X,Y,ANG,DIST)
            END IF
 19       CONTINUE
        END IF
 20   CONTINUE
C -------------------------------------------------------------------
C -- -1-ERE LEGENDE (HAUT, LEVEL = 8)
C -------------------------------------------------------------------
      NBRE  = 10
      LEVEL = 8
      DIFFX = F(2,LEVEL) - F(1,LEVEL)
      DIFFY = F(4,LEVEL) - F(3,LEVEL)
      PAVE = MIN ( DIFFX / REAL(NBRE*MAXLEG+MAXLEG+1) , DIFFY / 3. )
      PAVE1 = PAVE * .8
      ESPAVE = ( DIFFX - REAL(MAXLEG*NBRE*PAVE) ) / REAL(MAXLEG+1)
      CALL FENTR2(F(1,LEVEL),F(2,LEVEL),F(3,LEVEL),F(4,LEVEL))
      CALL MASQU2(0.,DIFFX,0.,DIFFY)
      CALL FAC(F(1,LEVEL))
      CALL LIGH3(-1,-1,COULRF(-1))
      CALL LIMITS(0)
      IF( .NOT. FORCE ) THEN
        IF( NBCOLO .GE. 8 ) THEN
C         -- LEGENDE MICROCONTRAINTE TERMINAL COULEUR (VALEURS-COULEURS)
          EPS = ( ABS(VMAXIM-VMINIM) / 1000. )
          DO 23 I = 1 , MAXLEG
            IF(I .EQ. 1 ) THEN
              IZONE = 1
            ELSEIF(I .EQ. MAXLEG) THEN
              IZONE = NEQUI
            ELSE
              DO 21 J = 2 , NEQUI - 1
                IF( (VALBAS(I)+EPS) .GE. VALEUR(J)
     &            .AND. VALBAS(I) .LT. VALEUR(J+1) ) THEN
                 IZONE = J
                 GO TO 22
                END IF
 21           CONTINUE
            END IF
 22         SOL = VALEUR(IZONE)
            X(1) = ESPAVE * I + REAL(NBRE) * PAVE * (I -1)
            Y(1) = 1.75 * PAVE
            X(2) = X(1) + REAL(NBRE) * PAVE
            Y(2) = Y(1)
            X(3) = X(2)
            Y(3) = DIFFY - DIFFY / 50
            X(4) = X(1)
            Y(4) = Y(3)
            CALL POLY2F(X,Y,4,COL(IZONE),COL(IZONE),0)
C            -- VALEUR LEGENDE
            CALL LIGH3(-1,-1,COULRF(-1))
            POSIT(1) = X(1)
            POSIT(2) = Y(1) - 1.25*PAVE
            POSIT(3) = 0.
            TEXTE = ' '
            WRITE ( TEXTE,'(E10.3)' ) SOL
            IF( IMQT .EQ. 0 ) THEN
C             -- HARD WARE
              CALL DRW3TX( PAVE,0.,0 )
              CALL TXT2D(TEXTE,NBRE,POSIT(1),POSIT(2))
            ELSE
C             -- DIRECR(1:3) DIR D'ECRITURE, DEPLACEMENT ENTRE 2 CARACT.
              ANGLE = 0.
              DIRECR(1) = PAVE * COS ( ANGLE )
              DIRECR(2) = PAVE * SIN ( ANGLE )
              DIRECR(3) = 0.
              CALL DRAW3(0)
              CALL STRSFT(TEXTE,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                    PAVE*.8,PAVE,SEGT2D,POLIC3)
            END IF
 23       CONTINUE
        ELSEIF( NBCOLO .LT. 8 ) THEN
          IF(MICRO .LE. 6) THEN
C           -- LEGENDE MICROCONTRAINTE TERMINAL NOIR ET BLANC (MIN, MAX)
            DO 24 I = 1 , 7
              IF(I .EQ. 1) THEN
                TEXTE1 = ' '
                TEXTE2 = ' MAXIMUN : '
                TEXTE3 = ' MINIMUM : '
              ELSEIF(I .EQ. 2) THEN
                TEXTE1 = '    S11   '
                WRITE ( TEXTE2,'(E10.3)' )VMAX(MACRO,1)
                WRITE ( TEXTE3,'(E10.3)' )VMIN(MACRO,1)
              ELSEIF(I .EQ. 3) THEN
                TEXTE1 = '    S22   '
                WRITE ( TEXTE2,'(E10.3)' )VMAX(MACRO,2)
                WRITE ( TEXTE3,'(E10.3)' )VMIN(MACRO,2)
              ELSEIF(I .EQ. 4) THEN
                TEXTE1 = '    S33   '
                WRITE ( TEXTE2,'(E10.3)' )VMAX(MACRO,3)
                WRITE ( TEXTE3,'(E10.3)' )VMIN(MACRO,3)
              ELSEIF(I .EQ. 5) THEN
                TEXTE1 = '    S23   '
                WRITE ( TEXTE2,'(E10.3)' )VMAX(MACRO,4)
                WRITE ( TEXTE3,'(E10.3)' )VMIN(MACRO,4)
              ELSEIF(I .EQ. 6) THEN
                TEXTE1 = '    S13   '
                WRITE ( TEXTE2,'(E10.3)' )VMAX(MACRO,5)
                WRITE ( TEXTE3,'(E10.3)' )VMIN(MACRO,5)
              ELSEIF(I .EQ. 7) THEN
                TEXTE1 = '    S12   '
                WRITE ( TEXTE2,'(E10.3)' )VMAX(MACRO,6)
                WRITE ( TEXTE3,'(E10.3)' )VMIN(MACRO,6)
              END IF
              X(1) = ESPAVE * I + REAL(NBRE) * PAVE * (I -1)
              POSIT(1) = X(1)
              POSIT(3) = 0.
              IF( IMQT .EQ. 0 ) THEN
C               -- HARD WARE
                CALL DRW3TX( PAVE1,0.,0 )
                POSIT(2) = .7 * DIFFY
                CALL TXT2D(TEXTE1,NBRE,POSIT(1),POSIT(2))
                POSIT(2) = .4 * DIFFY
                CALL TXT2D(TEXTE2,NBRE,POSIT(1),POSIT(2))
                POSIT(2) = .1 * DIFFY
                CALL TXT2D(TEXTE3,NBRE,POSIT(1),POSIT(2))
              ELSE
C               -- DIRECR(1:3) DIR D'ECRITURE,
C               -- DEPLACEMENT ENTRE 2 CARACTERES
                ANGLE = 0.
                DIRECR(1) = PAVE * COS ( ANGLE )
                DIRECR(2) = PAVE * SIN ( ANGLE )
                DIRECR(3) = 0.
                CALL DRAW3(0)
                POSIT(2) = .7 * DIFFY
                CALL STRSFT(TEXTE1,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                      PAVE1*.8,PAVE1,SEGT2D,POLIC3)
                POSIT(2) = .4 * DIFFY
                CALL STRSFT(TEXTE2,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                      PAVE1*.8,PAVE1,SEGT2D,POLIC3)
                POSIT(2) = .1 * DIFFY
                CALL STRSFT(TEXTE3,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                      PAVE1*.8,PAVE1,SEGT2D,POLIC3)
              END IF
 24         CONTINUE
          ELSE
C           -- LEGENDE TRESCA OU VON MISES
            NBRE  = 28
            PAVE = MIN ( DIFFX / REAL(NBRE), DIFFY / 3. )
            ESPAVE = ( DIFFX - REAL(NBRE*PAVE) ) / 2.
            IF(MICRO .EQ. 7) THEN
              TEXTE1 = '        TRESCA             '
              WRITE ( BUFF,'(E10.3)' ) VMAX(MACRO,7)
            ELSEIF(MICRO .EQ. 8) THEN
              TEXTE1 = '        VON MISES          '
              WRITE ( BUFF,'(E10.3)' ) VMAX(MACRO,8)
            END IF
            TEXTE2 = '        MAXIMUN = '
            TEXTE2 = TEXTE2(1:18)//BUFF
            POSIT(1) = ESPAVE
            POSIT(3) = 0.
            IF( IMQT .EQ. 0 ) THEN
C             -- HARD WARE
              CALL DRW3TX( PAVE,0.,0 )
              POSIT(2) = .6 * DIFFY
              CALL TXT2D(TEXTE1,NBRE,POSIT(1),POSIT(2))
              POSIT(2) = .1 * DIFFY
              CALL TXT2D(TEXTE2,NBRE,POSIT(1),POSIT(2))
            ELSE
C             -- SOFT: DIRECR(1:3) DIR D'ECRIT, DEPLAC. ENTRE 2 CARACT.
              ANGLE = 0.
              DIRECR(1) = PAVE * COS ( ANGLE )
              DIRECR(2) = PAVE * SIN ( ANGLE )
              DIRECR(3) = 0.
              CALL DRAW3(0)
              POSIT(2) = .6 * DIFFY
              CALL STRSFT(TEXTE1,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                    PAVE*.8,PAVE,SEGT2D,POLIC3)
              POSIT(2) = .1 * DIFFY
              CALL STRSFT(TEXTE2,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                PAVE*.8,PAVE,SEGT2D,POLIC3)
            END IF
          END IF
        END IF
      ELSEIF(FORCE) THEN
C       -- LEGENDE FORCES D'INTERFACE
        NBRE  = 28
        PAVE = MIN ( DIFFX / REAL(NBRE), DIFFY / 3. )
        ESPAVE = ( DIFFX - REAL(NBRE*PAVE) ) / 2.
        TEXTE1 = '     FORCE D INTERFACE     '
        TEXTE2 = ' 1 CM DE FLECHE = '
        WRITE ( BUFF,'(E10.2)' ) DIRMAX/CMFLEC
        TEXTE2 = TEXTE2(1:18)//BUFF
        POSIT(1) = ESPAVE
        POSIT(3) = 0.
        IF( IMQT .EQ. 0 ) THEN
C         -- HARD WARE
          CALL DRW3TX( PAVE,0.,0 )
          POSIT(2) = .6 * DIFFY
          CALL TXT2D(TEXTE1,NBRE,POSIT(1),POSIT(2))
          POSIT(2) = .1 * DIFFY
          CALL TXT2D(TEXTE2,NBRE,POSIT(1),POSIT(2))
        ELSE
C         -- SOFT: DIRECR(1:3) DIR D'ECRITURE, DEPLAC. ENTRE 2 CARACTER.
          ANGLE = 0.
          DIRECR(1) = PAVE * COS ( ANGLE )
          DIRECR(2) = PAVE * SIN ( ANGLE )
          DIRECR(3) = 0.
          CALL DRAW3(0)
          POSIT(2) = .6 * DIFFY
          CALL STRSFT(TEXTE1,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                PAVE*.8,PAVE,SEGT2D,POLIC3)
          POSIT(2) = .1 * DIFFY
          CALL STRSFT(TEXTE2,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                PAVE*.8,PAVE,SEGT2D,POLIC3)
        END IF
      END IF
C --------------------------------------------------------------
C --- 2-EME LEGENDE VALEURS DE LA MACROCONTRAINTE (BAS, LEVEL=9)
C --------------------------------------------------------------
      LEVEL = 9
      DIFFX = F(2,LEVEL) - F(1,LEVEL)
      DIFFY = F(4,LEVEL) - F(3,LEVEL)
      NBRE = 16
      PAVE = MIN ( DIFFX / REAL(NBRE*6+7) , DIFFY / 3. )
      ESPAVE = ( DIFFX - REAL(6*NBRE*PAVE) ) / 7.
      CALL FENTR2(F(1,LEVEL),F(2,LEVEL),F(3,LEVEL),F(4,LEVEL))
      CALL MASQU2(0.,DIFFX,0.,DIFFY)
      CALL FAC(F(1,LEVEL))
      CALL LIGH3(-1,-1,COULRF(-1))
      CALL LIMITS(0)
      DO 25 I = 1 , 6
        IF(I .EQ. 1) THEN
          TEXTE1 = '   MACROSCOPIC STRESS-FIELD   '
          TEXTE2 = ' S11 ='
          WRITE ( BUFF,'(E10.3)' ) SIJ(1)
          TEXTE2 = TEXTE2(1:6)//BUFF
        ELSEIF(I .EQ. 2) THEN
          TEXTE2 = ' S22 ='
          WRITE ( BUFF,'(E10.3)' ) SIJ(2)
          TEXTE2 = TEXTE2(1:6)//BUFF
        ELSEIF(I .EQ. 3) THEN
          TEXTE2 = ' S33 ='
          WRITE ( BUFF,'(E10.3)' ) SIJ(3)
          TEXTE2 = TEXTE2(1:6)//BUFF
        ELSEIF(I .EQ. 4) THEN
          TEXTE2 = ' S23 ='
          WRITE ( BUFF,'(E10.3)' ) SIJ(4)
          TEXTE2 = TEXTE2(1:6)//BUFF
        ELSEIF(I .EQ. 5) THEN
          TEXTE2 = ' S13 ='
          WRITE ( BUFF,'(E10.3)' ) SIJ(5)
          TEXTE2 = TEXTE2(1:6)//BUFF
        ELSEIF(I .EQ. 6) THEN
           TEXTE2 = ' S12 ='
           WRITE ( BUFF,'(E10.3)' ) SIJ(6)
           TEXTE2 = TEXTE2(1:6)//BUFF
        END IF
        IF( IMQT .EQ. 0 ) THEN
C         --- HARD WARE
          CALL DRW3TX( PAVE,0.,0 )
          IF(I .EQ. 1) THEN
            POSIT(1) = ESPAVE * 3 + REAL(NBRE) * PAVE * (3 -1)
            POSIT(2) = .6 * DIFFY
            CALL TXT2D(TEXTE1,2*NBRE,POSIT(1),POSIT(2))
          END IF
          POSIT(1) = ESPAVE * I + REAL(NBRE) * PAVE * (I -1)
          POSIT(2) = .1 * DIFFY
          CALL TXT2D(TEXTE2,NBRE,POSIT(1),POSIT(2))
        ELSE
C         --- SOFT:DIRECR(1:3) DIR D'ECRITURE, DEPLAC. ENTRE 2 CARACTER.
          ANGLE = 0.
          DIRECR(1) = PAVE * COS ( ANGLE )
          DIRECR(2) = PAVE * SIN ( ANGLE )
          DIRECR(3) = 0.
          CALL DRAW3(0)
          IF(I .EQ. 1) THEN
            POSIT(1) = ESPAVE * 3 + REAL(NBRE) * PAVE * (3 -1)
            POSIT(2) = .6 * DIFFY
            CALL STRSFT(TEXTE1,2*NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                  PAVE*.8,PAVE,SEGT2D,POLIC3)
          END IF
          POSIT(1) = ESPAVE * I + REAL(NBRE) * PAVE * (I -1)
          POSIT(2) = .1 * DIFFY
          CALL STRSFT(TEXTE2,NBRE,POSIT,DIRECR,DIRECR,ANGLE,
     &                PAVE*.8,PAVE,SEGT2D,POLIC3)
        END IF
 25   CONTINUE
C     ---  FIN AFFICHAGE DE LEVEL.
      IF( .NOT. FCUR ) THEN
C       -- FERMETURE DU TERMINAL DE SOFCOPIE
        CALL DSPLAY(0)
        CALL ENDDEV(ABS(ITERM))
        J = 0
        J = J + 1
        ITERM = MEM(J)
        DO 26 I = 1 , 10
          J = J + 1
          IPAR(I) = MEM(J)
 26     CONTINUE
        IPERF = 1
        SOFTFI = 1
        GO TO 3000
      END IF
      GOTO 4000
      END
