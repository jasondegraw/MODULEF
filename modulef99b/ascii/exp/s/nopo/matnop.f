      SUBROUTINE MATNOP(NTRANS,ITYPE,TRANS,NDIM,AAA,BBB,IOPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P.MATNOP
C                       ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DEFINITION D'UNE MATRICE ET D'UN SECOND MEMBRE POUR LA
C ----- TRANSFORMATION D'UNE S.D. NOPO
C
C PARAMETRES D'ENTREE :
C ---------------------
C   NTRANS      : NOMBRE DE TRANSFORMATIONS
C   ITYPE       : TABLEAU DE DIMENSION NTRANS CONTENANT POUR CHAQUE
C                 TRANSFORMATION SON TYPE :
C                    0 : IDENTITE
C                    1 : TRANSLATION
C                    2 : SYMETRIE ( /DROITE EN 2-D, /PLAN EN 3-D)
C                    3 : ROTATION / UNE DROITE QUELCONQUE
C                    4 : DILATATION
C                   10 : TRANSFORMATION A DEFINIR (MATRICE ET
C                                                  SECOND MEMBRE)
C   TRANS       : TABLEAU (12,NTRANS) CONTENANT POUR CHAQUE TRANSF.
C                 LES PARAMETRES (CF NOTICE)
C                    0 : IDENTITE
C                    1 : A,B,C
C                    2 : A,B,C,D
C                    3 : A,B,C,X0,Y0,Z0,TETA(EN DEGRES)
C                    4 : A,B,C,X0,Y0,Z0
C                   10 : MATRICE A(3,3),VECTEUR B(3)
C   NDIM         : DIMENSION DE L'ESPACE
C
C  PARAMETRES DE SORTIE :
C  ----------------------
C   AAA          : MATRICE DE TRANSFORMATION
C   BBB          : SECOND MEMBRE DE LA TRANSFORMATION
C   IOPT         : 0 : AAA =/= IDENTITE  ;  BBB =/= 0
C                  1 : AAA =   IDENTITE  ;  BBB =/= 0
C                  2 : AAA =/= IDENTITE  ;  BBB = 0
C                  3 : AAA =   IDENTITE  ;  BBB = 0
C ...................................................................
C   PROGRAMMEUR  : F.PISTRE     INRIA NOVEMBRE 1982
C ....................................................................
      DIMENSION ITYPE(*),TRANS(12,*),AA(3,3),AAA(3,3),AAAA(3,3),
     +                               BB(3),BBB(3),BBBB(3),RMAT(4,4)
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      COMMON/UNITES/LEC,IMP,UUUU(30)
 1000 FORMAT (/,1X,'TRANSFORMATION ',I3,' : TRANSLATION',
     +        /,2X,'VECTEUR DE TRANSLATION :',3(1X,G10.4))
 1001 FORMAT (/,1X,'TRANSFORMATION ',I3,' : SYMETRIE',
     +        /,2X,'EQUATION DE LA DROITE DE SYMETRIE : ',
     +             'A*X + B*Y + C = 0.',
     +        /,2X,'A = ',G10.4,'  B = ',G10.4,'  C = ',G10.4)
 1002 FORMAT (/,1X,'TRANSFORMATION ',I3,' : SYMETRIE',
     +        /,2X,'EQUATION DU PLAN DE SYMETRIE : ',
     +             'A*X + B*Y + C*Z + D = 0.',
     +        /,2X,'A = ',G10.4,'  B = ',G10.4,'  C = ',G10.4,'  D = ',
     +          G10.4)
 1003 FORMAT (/,1X,'TRANSFORMATION ',I3,' : ROTATION',
     +        /,2X,'DIRECTION DE L''AXE DE ROTATION   :',
     +        3(1X,G10.4),
     +        /,2X,'COORDONNEES D''UN POINT INVARIANT :',
     +        3(1X,G10.4),
     +        /,2X,'ANGLE DE LA ROTATION (RADIANS)   : ',G10.4)
 1004 FORMAT (/,1X,'TRANSFORMATION ',I3,' : DILATATION',
     +        /,2X,'FACTEURS DE DILATATION    :',3(1X,G10.4),
     +        /,2X,'COORDONNEES DU POINT FIXE :',3(1X,G10.4))
 1005 FORMAT(/,1X,'TRANSFORMATION ',I3,' : MATRICE DE LA ',
     +            'TRANSFORMATION A*X + B :')
 1006 FORMAT(2X,3(G10.4,1X),3X,G10.4)
 1007 FORMAT(/,1X,'MATRICE DE LA TRANSFORMATION FINALE A*X + B :')
C
C    INITIALISATION
C    --------------
      IOPT = 3
      DO 2 I=1,3
         DO 1 J=1,3
            AAA(I,J) = 0.
    1    CONTINUE
         AAA(I,I) = 1.
         BBB(I)   = 0.
    2 CONTINUE
C
C    DETERMINATION DE LA MATRICE DE TRANSFORMATION
C    ---------------------------------------------
      DO 100 IT=1,NTRANS
         ITY = ITYPE(IT)
         IF (ITY .GE. 1 .AND. ITY .LE. 4) GO TO 3
         IF (ITY .NE. 10) GO TO 100
    3    CONTINUE
         IF (ITY .EQ. 0) GO TO 90
         GO TO (10,20,30,40,80,80,80,80,80,80),ITY
   10    CONTINUE
C
C    TRANSLATION
C    -----------
         IOPT = MIN(IOPT,1)
         DO 12 I=1,3
            DO 11 J=1,3
               AA(I,J) = 0.
   11       CONTINUE
            AA(I,I) = 1.
            BB(I)   = TRANS(I,IT)
   12    CONTINUE
         IF (IMPRE .GT. 1) WRITE(IMP,1000) IT,(BB(I),I=1,3)
         GO TO 90
   20    CONTINUE
C
C    SYMETRIE
C    --------
         IOPT = 0
         A = TRANS(1,IT)
         B = TRANS(2,IT)
         C = TRANS(3,IT)
         D = TRANS(4,IT)
         NDIM1 = NDIM - 1
         GO TO (21,22),NDIM1
   21    CONTINUE
         IF (IMPRE .GT. 1) WRITE(IMP,1001) IT,A,B,C
         D = C
         C = 0.
         GO TO 23
   22    CONTINUE
         IF (IMPRE .GT. 1) WRITE(IMP,1002) IT,A,B,C,D
   23    CONTINUE
         DELTA    = A*A + B*B + C*C
         FSD      = -2./DELTA
         AA(1,1)  = 1. + A*A*FSD
         AA(1,2)  = A*B*FSD
         AA(1,3)  = A*C*FSD
         AA(2,1)  = A*B*FSD
         AA(2,2)  = 1. + B*B*FSD
         AA(2,3)  = B*C*FSD
         AA(3,1)  = A*C*FSD
         AA(3,2)  = B*C*FSD
         AA(3,3)  = 1. + C*C*FSD
C
C    CALCUL DU SECOND MEMBRE
C    -----------------------
         BB(1) = A*D*FSD
         BB(2) = B*D*FSD
         BB(3) = C*D*FSD
         GO TO 90
   30    CONTINUE
C
C    ROTATION
C    --------
         IOPT = 0
         A    = TRANS(1,IT)
         B    = TRANS(2,IT)
         C    = TRANS(3,IT)
         XX   = TRANS(4,IT)
         YY   = TRANS(5,IT)
         ZZ   = TRANS(6,IT)
         TETA = TRANS(7,IT) * 3.141592 / 180.
         IF (IMPRE.GT.1) WRITE(IMP,1003) IT,A,B,C,XX,YY,ZZ,TETA
         CALL MATUNI(RMAT)
         CALL ROTAXX(XX,YY,ZZ,A,B,C,TETA,RMAT)
         DO 31 I1=1,3
         DO 32 I2=1,3
         AA(I1,I2)=RMAT(I1,I2)
   32    CONTINUE
C
C    SECOND MEMBRE
C    -------------
         BB(I1)=RMAT(I1,4)
   31    CONTINUE
         GO TO 90
   40    CONTINUE
C
C    DILATATION
C    ----------
         IOPT = 0
         IF (IMPRE .GT. 1) WRITE(IMP,1004)IT,(TRANS(I,IT),I=1,6)
         DO 42 I=1,3
            DO 41 J=1,3
               AA(I,J) = 0.
   41       CONTINUE
            AA(I,I) = TRANS(I,IT)
   42    CONTINUE
         X0 = TRANS(4,IT)
         Y0 = TRANS(5,IT)
         Z0 = TRANS(6,IT)
         BB(1) = X0*(1.-TRANS(1,IT))
         BB(2) = Y0*(1.-TRANS(2,IT))
         BB(3) = Z0*(1.-TRANS(3,IT))
         GO TO 90
   80    CONTINUE
C
C    MATRICE DE TRANSFORMATION
C    -------------------------
         IOPT = 0
         DO 82 I=1,3
            DO 81 J=1,3
               AA(I,J) = TRANS(3*(I-1)+J,IT)
   81       CONTINUE
            BB(I)  = TRANS(9+I,IT)
   82    CONTINUE
         IF (IMPRE .LE. 5) GO TO 90
         WRITE(IMP,1005) IT
         DO 83 J=1,3
            WRITE(IMP,1006) (AA(J,I),I=1,3),BB(J)
   83    CONTINUE
   90    CONTINUE
C
C    CALCUL DE LA MATRICE A
C    ----------------------
         CALL TRTATA(AAA,AAAA,9)
         CALL AB0R(3,3,3,AA,AAAA,AAA)
         DO 93 I=1,3
            BBBB(I) = 0.
            DO 93 J=1,3
               BBBB(I) = BBBB(I) + AA(J,I)*BBB(J)
   93    CONTINUE
         DO 94 I=1,3
            BBB(I) = BBBB(I) + BB(I)
   94    CONTINUE
  100 CONTINUE
      IF (IMPRE .LE. 5) RETURN
      WRITE(IMP,1007)
      DO 200 J=1,3
         WRITE(IMP,1006) (AAA(J,I),I=1,3),BBB(J)
  200 CONTINUE
      END
