      SUBROUTINE ISOPIS(M,NOP2,NOP5,COOR4,SOLB,IELEM,IPRES,
     +           INDIC,LINDIC,IEQUI,COL,VALEUR,NEQUI,ITRAIT,NUM,SPECTR,
     +           COLIMP,VALIMP,OPTION)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER DES ISOVALEURS ( B4(NDSMT,NDT) ==> SOLB EN IN )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IELEM  : 1 : TOUS LES ELEMENTS
C           2 : LES ELEMENTS DE N1 A N2 ( INDIC(*) )
C           3 : LES ELEMENTS DE NUMEROS STOKES DANS INDIC(1:*)
C           4 : LES ELEMENTS DE SOUS-DOMAINES STOKES DANS INDIC(1:*)
C  NEQUI  : NOMBRE D'ISOVALEURS
C  IEQUI  : 1 : NEQUI COURBES ENTRE LE MIN ET LE MAX
C           2 : NEQUI COURBES DE VALEURS DONNEES ( VALEUR(*) )
C           3 : NEQUI COURBES ENTRE V1 ET V2 ( VALEUR(*) )
C  ITRAIT : DEFINI LE TYPE DE TRAIT
C  NUM    : 0 ISOVALEURS NON MARQUEES , 1 SINON
C  IPRES  : 1 ISOVALEUR CLASSIQUE
C           2 HAUTEUR PIEZOMETRIC PLUS POINT MOUILLEE
C  OPTION  : OPTION POUR LE TRACE DES ISO
C                   = 0 ON TRACE AU TRAIT EN COULEUR SI POSSIBLE
C                   = -1 ON TRACE AU TRAIT EN COULEUR NON FOND
C                   =  1 ON REMPLI SI POSSIBLE (I.E NOMBRE DE COULEURS >
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE B. MULLER   INRIA 1987
C  ...................................................................
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      DIMENSION COOR4(*),NONO(20),NOPOI(20),COORP(60),
     +          XX(100),YY(100),M(*),NOP2(*),NOP5(*),XPO1(2),XPO2(2)
      DIMENSION INDIC(*),VALEUR(*),SOLB(*),SOL(100),IFLAG(100),
     +       VALIMP(10) 
      CHARACTER*4 NOM1,NOM2
      EXTERNAL COULRF
      INTEGER COULRF,SPECTR,COLIMP(0:10),COL(*),OPTION
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMCHA /IETC(8),VALMIN,VALMAX,RETC(3),VMIN,VMAX
      INTEGER IOPTIO
C
      EPS = .1E-05
      DO 10 I = 1 ,100
   10   IFLAG(I) = 1
      IOPTIO=OPTION
      CALL INBCOL(NBRCOL)
      IF(NBRCOL.LT.8)THEN
C       ISO AU TRAIT
        IOPTIO=-1
      ENDIF
      NDIM   = NOP2(1)
      NCOPNP = NOP2(4)
      NE     = NOP2(5)
      NOE    = NOP2(15)
      IHAUT = NOE
C     ---   VALEURS DES COURBES :
      CALL CALISO(IEQUI,NEQUI,IOPTIO,VALEUR,VALMAX,VALMIN,VMIN,
     +               VMAX,VAL2)
      CALL INIISO(COL,SPECTR,COLIMP,VALIMP,VALEUR,ITEST)
      IF ( ITEST .EQ. 1 ) THEN
         SPECTR = -1000
         RETURN
      ENDIF
C     ------   BOUCLE SUR LES ELEMENTS   ------
      IA   = 1
C     UN TABLEAU AUXILIAIRE :
      CALL READRE(1,'ISOX',IAIS,NEQUI,M,NRET)
      DO 49 I=1,NEQUI
         M( IAIS + I - 1 ) = 0
   49 CONTINUE
      DO 50 IEL=1,NE
        CALL CLNO5C (NDIM,NCOPNP,NOP5,IA,NCGE,NDSDE,NNO,NONO,NPO,NOPOI
     +                  ,COOR4,COORP)
C        ---   SELECTION DES ELEMENTS A TRAITER :
         CALL SELECC(IELEM,IEL,INDIC,LINDIC,NDSDE,IELSEC)
C
         IF ( NCOPNP .EQ. 1 ) THEN
            NPO    = NNO
            DO 14 I=1,NPO
               NOPOI(I) = NONO(I)
   14       CONTINUE
         END IF
C
         IF ( IELSEC .EQ. 0 ) GO TO 50
C        ---   DECOMPOSITION EN ELEMENTS P1 : 
         IF ( NPO .EQ. 3 .AND. NNO .EQ. 3 ) THEN
            NOM1 = 'TRIA'
            NOM2 = '2P1D' 
         ELSE
            NOM1 = 'BIDO'
            NOM2 = 'N   '
         END IF
         CALL RANGPQ(NOM1,NOM2,NCGE,NNO,NONO,NPO,NOPOI,COORP,
     +               SOLB,XX,YY,SOL,NP1)
C        ---   TRACE    ---
         IF (IPRES .EQ. 2) THEN
C
C          HAUTEUR PIEZOMETRIC
           IAD = 1
           DO 16 NB = 1 , NP1
              STEST = SOL(IAD) + SOL(IAD+1) + SOL(IAD+2)
              IF ( STEST .LE. EPS ) THEN
                 IFLAG(NB) = 0
                 IAD = IAD + 3
                 GOTO 16
              ENDIF
              SOL(IAD)   = SOL(IAD) + YY(IAD)
              SOL(IAD+1) = SOL(IAD + 1) + YY(IAD + 1)
              SOL(IAD+2) = SOL(IAD + 2) + YY(IAD + 2)
              IAD = IAD + 3
   16       CONTINUE
         ENDIF
         IAD = 1
         DO 15 NB=1,NP1
            IF (IFLAG(NB) .NE. 1) GOTO 15
C           MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE ET ADAPTEE
            CALL INQFNT(XMI,XMA,YMI,YMA)
            CALL DRW3TX((YMA-YMI)*0.0125,0.,0)
            CALL DRAW3(ITRAIT)
            CALL LIGH3(-1,-1,COULRF(-1))
             CALL COLISO(XX(IAD),YY(IAD),SOL(IAD),VALEUR,COL,NEQUI,
     +                     IOPTIO,M(IAIS),NUM,VMAX)
            IF (IPRES .EQ. 2) THEN
C
C      DESSIN DES POINT MOUILLES
C
              SOL1 =  SOLB(NONO(1)+ IHAUT)
              SOL2 =  SOLB(NONO(2)+ IHAUT)
              SOL3 =  SOLB(NONO(3)+ IHAUT)
              IF ( SOL1 .GT. 0  .AND. SOL1 .LT. 1 )
     +          CALL SYMB2(XX(IAD),YY(IAD),1,11,LUXE,0)
              IF ( SOL2 .GT. 0  .AND. SOL2 .LT. 1 )
     +          CALL SYMB2(XX(IAD+1),YY(IAD+1),1,11,LUXE,0)
              IF ( SOL3 .GT. 0  .AND. SOL3 .LT. 1 )
     +          CALL SYMB2(XX(IAD+2),YY(IAD+2),1,11,LUXE,0)
C
C          DESSIN DES FRONTIERES LIBRES
C
            CALL THICK(0.5)
         IF (SOL1 .LE. EPS  .AND. (SOL2.GT.EPS .AND. SOL3.GT. EPS)) THEN
              XPO1(1) = XX(IAD+1)
              XPO1(2) = XX(IAD+2)
              XPO2(1) = YY(IAD+1)
              XPO2(2) = YY(IAD+2)
              CALL POLY2(XPO1,XPO2,2)
         END IF
         IF (SOL2 .LE. EPS .AND.(SOL1.GT.EPS .AND. SOL3.GT. EPS)) THEN
              XPO1(1) = XX(IAD)
              XPO1(2) = XX(IAD+2)
              XPO2(1) = YY(IAD)
              XPO2(2) = YY(IAD+2)
              CALL POLY2(XPO1,XPO2,2)
         END IF
         IF (SOL3 .LE. EPS .AND.(SOL1.GT.EPS .AND. SOL2.GT. EPS)) THEN
              XPO1(1) = XX(IAD)
              XPO1(2) = XX(IAD+1)
              XPO2(1) = YY(IAD)
              XPO2(2) = YY(IAD+1)
              CALL POLY2(XPO1,XPO2,2)
          ENDIF
         ENDIF
            CALL THICK(0.01)
            IAD = IAD + 3
   15    CONTINUE
         IF (IPRES .EQ. 2) THEN
C      REMISE A 1 DE IFLAG
           DO 20 I = 1 , NP1
   20        IFLAG(I) = 1
         ENDIF
   50 CONTINUE
      CALL TUER('ISOX',M)
      END
