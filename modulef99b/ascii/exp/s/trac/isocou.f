      SUBROUTINE ISOCOU (IEQUI,NEQUI,VALEUR,B4,COOR4,TOPO,
     +           NTRI,ISD,NBRSD,NSD,VALMIN,VALMAX,IOPTRA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES ISOVALEURS DU MAILLAGE DEFINI PAR COOR4 ET TOPO
C  ---
C  ...................................................................
C  PROGRAMMEURS : CONTRIBUTION RNUR : JEAN-LUC MEDIONI (DSCIT)  1985
C                                     YVES GROS        (DMPB)   1986
C                 TRADUCTION EN F3D : P.L. GEORGE  INRIA 1987
C  ...................................................................
C  LES PARAMETRES :
C  ---------------
C  B4     : VALEUR AUX SOMMETS
C  COOR4  : COORDONNEES DANS LE PLAN DES SOMMETS DU MAILLAGE 2D
C  TOPO   : DESCRIPTION DES TRIANGLES PAR LEURS SOMMETS
C  NTRI   : NOMBRE DE TRIANGLES
C  ISD    : TABLEAU DES NUMEROS DE S-D ASSOCIES A CHAQUE TRIANGLE
C  NBRSD  : NOMBRE DE SOUS-DOMAINES A TRAITER (NBRSD=0 : TOUS LES SD)
C  NSD    : LISTE DES SD ETUDIES
C  NMAXSD : NOMBRE DE SOUS-DOMAINES DANS LA NOPO 3D
C  IOPTRA(1:8) : OPTIONS DE TRACE
C ....................................................................
      DIMENSION SOLU(3),XX(3),YY(3),IMARQ(200),IOPTRA(8)
      INTEGER TOPO(3,*)
      DIMENSION COOR4(2,*),B4(*),VALEUR(*)
      DIMENSION NSD(*),ISD(*)
      INTEGER PILE
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,FFIL(40)
      COMMON/ COMCHA /IELEM,LINDIC,IEQU1,NEQU1,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMI1,VALMA1,SHRINK,RAPORT,FLECHE,VMI1,VMA1
C
      IF ( NEQUI .GT. 200 ) NEQUI = 200
      IF ( NEQUI .LT. 2 )   NEQUI = 2
      NEQU1 = NEQUI
C     ---   VALEURS DES COURBES :
        IF ( IEQUI .EQ. 1 ) THEN
         VMIN = VALMIN
         VMAX = VALMAX
         VDIFF = ( VMAX - VMIN ) / ( NEQUI - 1 )
         DO 1 J=1,NEQUI
            VALEUR(J) = VMIN + VDIFF * ( J - 1 )
    1    CONTINUE
      ELSE IF ( IEQUI .EQ. 2 ) THEN
         VMIN = VALEUR(1)
         VMAX = VALEUR(NEQUI)
      ELSE IF ( IEQUI .EQ. 3 ) THEN
         VMIN = VALEUR(1)
         VMAX = VALEUR(2)
         VDIFF = ( VMAX - VMIN ) / ( NEQUI - 1 )
         DO 2 J=1,NEQUI
            VALEUR(J) = VMIN + VDIFF * ( J - 1 )
    2    CONTINUE
      END IF
C
      VALMI1 = VALMIN
      VALMA1 = VALMAX
      VMI1   = VMIN
      VMA1   = VMAX
C     ---   FENETRE    ------------
      IFEN = 5
      IF (IELEG .EQ. 1 ) IFEN = 1
      X1 = XMIF(IFEN)
      X2 = XMAF(IFEN)
      Y1 = YMIF(IFEN)
      Y2 = YMAF(IFEN)
      CALL FENTR2(X1,X2,Y1,Y2)
      CALL FENTRI(X1,X2,Y1,Y2)
      CALL THICK(0.01)
C
      IMA = PILE(NUMBER)
      X1 = XMIM(NUMBER,IMA)
      X2 = XMAM(NUMBER,IMA)
      Y1 = YMIM(NUMBER,IMA)
      Y2 = YMAM(NUMBER,IMA)
      CALL MASQU2(X1,X2,Y1,Y2)
      CALL MASQUI(X1,X2,Y1,Y2)
      CALL THICK(0.5)
      CALL LIMITS(0)
      ITRAIT = IOPTRA(5)
C     MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE ET ADAPTEE
      CALL DRW3TX((YMAF(IFEN)-YMIF(IFEN))*0.0125,0.,0)
C
      NUM = IOPTRA(3)
      IF ( NUM .NE. 0 ) THEN
         DO 5 J=1,NEQUI
            IMARQ(J) = 0
    5   CONTINUE
      END IF
      DO 11 IEL =1,NTRI
C          ---  S.D. DU TRIANGLE   ---
         NUMSD = ISD(IEL)
         IF ( NBRSD .NE. 0 ) THEN
            DO 8 J=1,NBRSD
               IF ( NUMSD .EQ. NSD(J) ) GO TO 10
    8       CONTINUE
            GO TO 11
         END IF
   10    CONTINUE
         IS1 = TOPO(1,IEL)
         IS2 = TOPO(2,IEL)
         IS3 = TOPO(3,IEL)
         SOLU(1) = B4(IS1)
         SOLU(2) = B4(IS2)
         SOLU(3) = B4(IS3)
         XX(1) = COOR4(1,IS1)
         YY(1) = COOR4(2,IS1)
         XX(2) = COOR4(1,IS2)
         YY(2) = COOR4(2,IS2)
         XX(3) = COOR4(1,IS3)
         YY(3) = COOR4(2,IS3)
         CALL TRAEQ2(NEQUI,VALEUR,SOLU,XX,YY,ITRAIT,IMARQ,NUM)
   11 CONTINUE
      END
