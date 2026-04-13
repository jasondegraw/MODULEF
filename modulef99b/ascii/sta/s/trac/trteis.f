      SUBROUTINE TRTEIS(M,MAI2,MAI3,MAIC,MAIL,COOR4,SOLB,TYPEB,IELEM,
     +           INDIC,LINDIC,IEQUI,COL,VALEUR,NEQUI,ITRAIT,NUM,SPECTR,
     +           LSHRNK,VALIMP,COLIMP,OPTION)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER DES ISOVALEURS ( POUR LES TEMPERATURES ELEMENT MIXTES
C         NON CONFORMES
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
C  SPECTR : OPTION DU SPECTRE DE COULEURS POUR LES ISOVALEURS
C  LSHRNK : = .TRUE. SI LE MAILLAGE EST SHRINKE
C           = .FALSE. SINON
C  OPTION  : OPTION POUR LE TRACE DES ISO
C                   = 0 ON TRACE AU TRAIT EN COULEUR SI POSSIBLE
C                   = -1 ON TRACE AU TRAIT EN COULEUR NON FOND
C                   =  1 ON REMPLI SI POSSIBLE (I.E NOMBRE DE COULEURS >
C  SHRINK : COEFFICIENT DE REDUCTION ( < 1. )
C
C  TYPEB TYPE DE L'ELEMENT A VISUALISER ASSOCIER A TRTEMM
C        0 ELEMENT DE DEGRES 0 MT10 MQ10
C        1 MQ21
C        2 MT21
C        -1 ELEMENT A ELLIMINER
C  EN SORTIE
C  ---------
C  COL    : COULEUR DES ISOVALEURS ASSOCIEES A CHAQUE VALEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE B. MULLER   INRIA 1986
C  ...................................................................
      DIMENSION COOR4(*),NONO(20),NOPOI(20),COORP(2,30),NREF(26),
     +          XX(100),YY(100),M(*),MAI2(*),MAI3(*),MAIC(*),MAIL(*)
      DIMENSION INDIC(*),VALEUR(*),SOLB(*),SOL(100),VALIMP(10)
      EXTERNAL COULRF
      LOGICAL LSHRNK
      INTEGER COULRF,SPECTR,COLIMP(0:10),IER(12),TYPEB(*)
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMCHA /IETC(8),VALMIN,VALMAX,SHRINK,RETC(2),VMIN,VMAX
C      DATA DE LA DECOMPOSITION D'UN TRIANGLE EN 4 TRIANGLES
C
      INTEGER OPTION
C     COULEURS DES ISO
      INTEGER  COL(*)
C     TABLE DES COULEURS
      INTEGER MXCOUL
      PARAMETER(MXCOUL=6666)
      REAL R(0:MXCOUL),V(0:MXCOUL),B(0:MXCOUL)
      DATA IER /1 , 4 , 6, 4 , 2 , 5 , 5 ,3 , 6 , 6 , 4 , 5/
C
      CALL INQMSQ(XMIN,XMAX,YMIN,YMAX)
      CALL INBCOL(NBRCOL)
      NBRCOL=MIN(MXCOUL,NBRCOL)
      CALL INQTBC(R,V,B,0,NBRCOL-1)
      IF(NBRCOL.LT.8)THEN
C       ISO AU TRAIT
        OPTION=-1
      ENDIF
C
      NE     = MAI3(1)
C     ---   VALEURS DES COURBES :
      CALL CALISO(IEQUI,NEQUI,OPTION,VALEUR,VALMAX,VALMIN,VMIN,
     +               VMAX,VAL2)
C
      CALL INIISO(COL,SPECTR,COLIMP,VALIMP,VALEUR,ITEST)
      IF ( ITEST .EQ. 1 ) THEN
         SPECTR = -1
         RETURN
      ENDIF
C     ------   BOUCLE SUR LES ELEMENTS   ------
      IA   = 1
C     UN TABLEAU AUXILIAIRE :
      CALL READRE(1,'ISOX',IAIS,NEQUI,M,NRET)
      DO 49 I=1,NEQUI
         M( IAIS + I - 1 ) = 0
   49 CONTINUE
      IPOIN = 1
      DO 50 IEL=1,NE
         CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA,NTYE,NDSDE,NNO,NONO,NPO,
     +               NOPOI,COORP,NREF,NCGE,1)
C        ---   SELECTION DES ELEMENTS A TRAITER :
         CALL SELECC(IELEM,IEL,INDIC,LINDIC,NDSDE,IELSEC)
C
C         ON TRAVAILLE SUR LES COORDONNEES DES POINTS
C          SEUL CEUX CI NOUS INTERRESSE
C
         IF ( IELSEC .EQ. 0 ) GO TO 50
C        ---   DECOMPOSITION EN ELEMENTS P1 :
         IF (LSHRNK) CALL COPOSH(NPO,COORP,2,SHRINK)
         IF (TYPEB(IEL) .EQ. 0) THEN
           IF (NPO .EQ. 3) THEN
             NP1 = 1
             DO 60 IP = 1 , 3
               SOL(IP) = SOLB(IPOIN)
               XX(IP)  = COORP(1,IP)
               YY(IP)  = COORP(2,IP)
   60         CONTINUE
            ELSE IF (NPO .EQ.4) THEN
C         MQ10 ON DECOUPE LE QUADRANGLE EN DEUX TRIANGLES 1 2 3 ET 2 3 4
              NP1 = 2
              DO 61 IP = 1 , 3
               SOL(IP) = SOLB(IPOIN)
               SOL(3+IP) = SOLB(IPOIN)
               XX(IP)  = COORP(1,IP)
               YY(IP)  = COORP(2,IP)
               IP1 = IP + 2
               IF (IP1 .GT. 4) IP1 = 1
               XX(IP+3)  = COORP(1,IP1)
               YY(IP+3)  = COORP(2,IP1)
   61        CONTINUE
           ELSE
             PRINT*,' ERREUR TYPE INCONNUE'
             STOP
           ENDIF
           IPOIN = IPOIN + 1
        ELSE IF (TYPEB(IEL) .EQ. 1) THEN
C
C         MQ21 ON DECOUPE LE QUANDRANGLES EN 4 TRIANGLES LA VALEUR DU
C          POINT MILIEU EST DEJA STOCKE
           COORP(1,5) = (COORP(1,1) + COORP(1,2) + COORP(1,3) +
     +                  COORP(1,4))/4
           COORP(2,5) = (COORP(2,1) + COORP(2,2) + COORP(2,3) +
     +                 COORP(2,4))/4
           NP1 = 4
           DO 62 IP = 1 , 4
             II1 = 3*(IP -1 )
             XX(II1 + 1) = COORP(1,IP)
             YY(II1 + 1) = COORP(2,IP)
             I2 = IP + 1
             IF (I2 .GT.4) I2 = 1
             XX(II1 + 2) = COORP(1,I2)
             YY(II1 + 2) = COORP(2,I2)
             XX(II1 + 3) = COORP(1,5)
             YY(II1 + 3) = COORP(2,5)
             SOL(II1 + 1) = SOLB(IPOIN + IP -1)
             SOL(II1 + 2) = SOLB(IPOIN + I2 -1)
             SOL(II1 + 3) = SOLB(IPOIN + 4)
   62      CONTINUE
           IPOIN = IPOIN + 5
        ELSE IF ( TYPEB(IEL) .EQ. 2) THEN
C
C           MT21 ON DECOUPE LE TRIANGLE EN QUATRE TRIANGLES
C           CALCUL DES POINTS MILIEUX
            NP1 = 4
            COORP(1,4) = (COORP(1,1) + COORP(1,2))/2
            COORP(1,5) = (COORP(1,2) + COORP(1,3))/2
            COORP(1,6) = (COORP(1,3) + COORP(1,1))/2
            COORP(2,4) = (COORP(2,1) + COORP(2,2))/2
            COORP(2,5) = (COORP(2,2) + COORP(2,3))/2
            COORP(2,6) = (COORP(2,3) + COORP(2,1))/2
            DO 63 IP = 1 , 12
              XX(IP) = COORP(1,IER(IP))
              YY(IP) = COORP(2,IER(IP))
              SOL(IP) = SOLB(IPOIN - 1 + IER(IP))
   63       CONTINUE
            IPOIN = IPOIN + 6
         ELSE IF ( TYPEB(IEL) .EQ. -1) THEN
C        ON PASSE L'ELEMENT
            GOTO 50
         ELSE
          PRINT*,'ERREUR TRTEIS TYPEB(IEL) =',TYPEB(IEL)
          STOP
         ENDIF
C        ---   TRACE    ---
         IAD = 1
C        MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE ET ADAPTEE
         CALL INQFNT(XMI,XMA,YMI,YMA)
         CALL DRW3TX((YMA-YMI)*0.0125,0.,0)
         DO 16 NB=1,NP1
           CALL DRAW3(ITRAIT)
           CALL LIGH3(-1,-1,COULRF(-1))
           CALL COLISO(XX(IAD),YY(IAD),SOL(IAD),VALEUR,COL,NEQUI,
     +                   OPTION,M(IAIS),NUM,VMAX)
           IAD = IAD + 3
           CALL THICK(0.01)
   16   CONTINUE
   50 CONTINUE
      IF ( NEQUI .GE. 2 ) VALEUR(2) = VAL2
      CALL TUER('ISOX',M)
      END
