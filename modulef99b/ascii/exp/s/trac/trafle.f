      SUBROUTINE TRAFLE(X,Y,DIST,DIRX,DIRY,CFAC,CCONT,IFLEC,DISTF)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE UNE FLECHE PARTANT DE (X,Y) DANS LA DIRECTION (DIRX,DIRY)
C  ----  DE LONGUEUR DIST DE TRIANGLE EQUILATERAL DANS LE SENS USUEL
C        SI DIST > 0 , DANS L AUTRE SENS SI DIST < 0
C
C  PARAMETRES D ENTREE :
C  ---------------------
C   X,Y    : COORDONNEES EN CM DU POINT DE DEPART DE LA FLECHE
C   DIST   : LONGUEUR DE LA FLECHE DANS L'ESPACE OBJET .
C            DE SON SIGNE DEPEND LE SENS
C   DIRX   : ABCISSE  EN CM DE LA DIRECTION DE LA FLECHE
C   DIRY   : ORDONNEE EN CM DE LA DIRECTION DE LA FLECHE
C   IFLEC  : 1 SI TRIANGLE DE POINTE PROPORTIONNEL A DIST
C            2 SI TRIANGLE DE POINTE FIXE A DISTF
C           -1 SI FLECHE DE POINTE PROPORTIONNEL A DIST
C           -2 SI FLECHE DE POINTE FIXE A DISTF
C   DISTF  : A FOURNIR SI IFLEC = 2 OU -2
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  JUIN 1980
C                F.PISTRE                    INRIA  MARS 1983
C  ....................................................................
      DIMENSION X1(3),Y1(3),X2(2),Y2(2)
      INTEGER CFAC ,CCONT
      DATA PI,PI6/ 3.1415927 , 0.5235988/
C
C     LONGUEUR DU COTE DU TRIANGLE EQUILATERAL
C     ANGLE DE LA DIRECTION (DIRX,DIRY)
C     DANS L INTERVALLE (-PI/2 , 3 PI / 2)
      DIST7 = -DIST / 5.
      IF (IABS(IFLEC) .EQ. 2) DIST7 = -DISTF
        
C        CODE FOIREUX
C      EPS   = .1 E-05
C      IF ( ABS(DIRX) .LE. EPS) GO TO 1
C      ANGL = ATAN( DIRY / DIRX)
C      IF(DIRX .LT. 0.) ANGL = ANGL + PI
C      GO TO 2
C    1 CONTINUE
C      ANGL = PI / 2.
C      IF(DIRY .LT. 0.) ANGL = ANGL + PI
C    2 CONTINUE
C
C         MODIF SALTEL
       ANGL=ATAN2(DIRY,DIRX)   

C
C     1-ER SOMMET DU TRIANGLE
C
      X1(1) = X + ABS(DIST) * COS(ANGL)
      Y1(1) = Y + ABS(DIST) * SIN(ANGL)
C
C     2-EME SOMMET
C
      P     = ANGL + PI6
      X1(2) = X1(1) + DIST7 * COS(P)
      Y1(2) = Y1(1) + DIST7 * SIN(P)
C
C     3-EME SOMMET
C
      P     = ANGL - PI6
      X1(3) = X1(1) + DIST7 * COS(P)
      Y1(3) = Y1(1) + DIST7 * SIN(P)
C
C     TRACE DE LA FLECHE
C
      NBRE = 2
      X2(1) = X
      Y2(1) = Y
      X2(2) = X1(1)
      Y2(2) = Y1(1)
      CALL LIGH3(-1,-1,CFAC)
      CALL POLY2(X2,Y2,NBRE)
      IF (IFLEC .LT. 0 ) THEN
        X2(1) = X1(2)
        Y2(1) = Y1(2)
        CALL POLY2(X2,Y2,NBRE)
        X2(1) = X1(3)
        Y2(1) = Y1(3)
        CALL POLY2(X2,Y2,NBRE)
      ELSE
        NBRE = 3
        CALL POLY2F(X1,Y1,NBRE,CFAC,CCONT,2)
      ENDIF
      END
