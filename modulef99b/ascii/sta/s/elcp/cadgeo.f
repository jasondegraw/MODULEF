      SUBROUTINE CADGEO(PHI,RA,GLAM,GM,E,SURFAC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         S.P.  CADGEO
C                         -------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :CALCUL DE GEOMETRIE DIFFERENTIELLE UTILITAIRE COQUE DE
C -----  REVOLUTION SEGM-HLCR
C PARAMETRES D'ENTREE:
C --------------------
C   PHI   :TABLEAU PHI(2,5) AU POINT CONSIDERE (DONNE PAR LA CARTE)
C PARAMETRES DE SORTIE: REMPLIR LE COMMON GEODIF
C ---------------------
C   RA    :RACINE DETERMINAT
C   ACON  :A11,A12,A22-CONTRAVARIANT
C   ACOV  :A11,A12,A22-COVARIANT
C   BCOV  :B11,B12,B22-COVARIANT
C   BMIX  :B11,B12,B22-MIXTE
C   GLAM  :TABLEAU GLAM(4,12)
C   GM    :TABLEAU GM(4,12)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S.MEHREZ UNIV. DE NICE ET INRIA OCT. 1986
C ......................................................................
      DOUBLE PRECISION PHI(2,5),ACOV(3),A,RA,ACON(3),BCOV(3),BMIX(4),
     +                BCON(3),TOFF(6),DBCON(6),SA,GM(4,7),GLAM(4,7),
     +                T111,T112,T121,T222,T122,T12,T11,DBMIXT(6),E(4,4),
     +                YOUNG,POISON,CN,SURFAC(4)
C
C        INITIALISATION
      DO 1 I=1,3
      ACOV(I)=0.D0
      BCOV(I)=0.D0
      TOFF(I)=0.D0
      TOFF(I+3)=0.D0
    1 CONTINUE
C
      YOUNG  = SURFAC(1)
      POISON = SURFAC(2)
      CN     = SURFAC(3)
C
C         CALCUL DE A   ,A   ,A   -COVARIANT==> ACOV(3)
C                    11   12   22
          ACOV(1)=PHI(1,2)**2+PHI(2,2)**2
          ACOV(3)=PHI(1,1)**2
C     CALCUL DE A
      A=ACOV(1)*ACOV(3)
      RA=DSQRT(A)
C                    11   12   22
C         CALCUL DE A   ,A   ,A   -CONTRAVARIANT==> ACON(3)
          ACON(1)=ACOV(3)/A
          ACON(2)=0.D0
          ACON(3)=ACOV(1)/A
C
C     CALCUL DE B   ,B   ,B   -COVARIANT ==> BCOV(3)
C                11   12   22
      SA=DSQRT(ACOV(1))
      BCOV(1)=(PHI(2,3)*PHI(1,2)-PHI(2,2)*PHI(1,3))/SA
      BCOV(3)=(PHI(1,1)*PHI(2,2))/SA
C                    1    1    2    2
C         CALCUL DE B   ,B   ,B   ,B   -MIXTE==> BMIX(4)
C                    1    2    1    2
          BMIX(1)=ACON(1)*BCOV(1)
          BMIX(2)=0.D0
          BMIX(3)=0.D0
          BMIX(4)=ACON(3)*BCOV(3)
C                11   12   22
C     CALCUL DE B   ,B   ,B   -CONTRAVARIANT==> BCON(3)
      BCON(1)=ACON(1)*BMIX(1)
      BCON(2)=0.D0
      BCON(3)=ACON(3)*BMIX(4)
C               1    1    1    2    2    2
C    CALCUL DE T   ,T   ,T   ,T   ,T   ,T   DE CRISTOFFEL ==>TOFF(6)
C               11   12   22   11   12   22
         TOFF(1)=(PHI(1,3)*PHI(1,2)+PHI(2,2)*PHI(2,3))/ACOV(1)
         TOFF(3)=-PHI(1,1)*PHI(1,2)/ACOV(1)
         TOFF(5)=PHI(1,2)/PHI(1,1)
C
C     CALCUL DE DERIVEES B CONTRAVARIANT ==> DBCON(6)
      T111=PHI(2,4)*PHI(1,2)-PHI(1,4)*PHI(2,2)
      T112=PHI(2,2)*PHI(2,3)+PHI(1,2)*PHI(1,3)
      T122=PHI(2,3)*PHI(1,2)-PHI(2,2)*PHI(1,3)
      T121=SA*(PHI(1,1)**3)
      T222=3.D0*PHI(1,2)*(PHI(1,1)**2)*ACOV(1)+(PHI(1,1)**3)*T112
      CALL AZEROD(6,1,1,DBCON)
      DBCON(1)=T111/SA**5-5.D0*T112*T122/SA**7
      DBCON(3)=PHI(2,3)/T121-PHI(2,2)*T222/((T121**2)*SA)
C
C    CALCUL DE DERIVEES B MIXTE ==> DBMIXT(6)
      T11 = PHI(1,2)*PHI(1,3) + PHI(2,2)*PHI(2,3)
      T12 = PHI(2,4)*PHI(1,2) - PHI(2,2)*PHI(1,4)
      CALL AZEROD(6,1,1,DBMIXT)
      DBMIXT(1) = (T12*DSQRT(ACOV(1)**3) - 3.*ACOV(1)
     +              *BCOV(1)*T11)*(ACON(1)**3)
      DBMIXT(3) = (-PHI(2,3)*PHI(1,1)*RA + PHI(2,2)*(RA*(PHI(1,2)+
     +              PHI(1,1)*TOFF(1))))/(ACOV(1)*ACOV(3))
C         CALCUL DE GLAM(4,7) ; GM(4,7)
C
      CALL AZEROD(4,7,1,GLAM)
      CALL AZEROD(4,7,1,GM)
C
      GLAM(1,1) = -TOFF(1)
      GLAM(1,2) = 1.
      GLAM(1,5) = -BCOV(1)
C
      GLAM(2,1) = - CN/2.
      GLAM(2,3) = -TOFF(5)
      GLAM(2,4) = 1./2.
C
      GLAM(4,1) = -TOFF(3)
      GLAM(4,3) = CN
      GLAM(4,5) = -BCOV(3)
C
      DO 9 IC=1,7
       GLAM(3,IC) = GLAM(2,IC)
    9 CONTINUE
C
      GM(1,1) = DBMIXT(1) - 2.*TOFF(1)*BMIX(1)
      GM(1,2) = 2.*BMIX(1)
      GM(1,5) = -BMIX(1)*BCOV(1)
      GM(1,6) = -TOFF(1)
      GM(1,7) = 1.
C
      GM(2,1) = -CN*BMIX(1)
      GM(2,3) = -2.*TOFF(5)*BMIX(4)
      GM(2,4) = BMIX(4)
      GM(2,5) = CN*TOFF(5)
      GM(2,6) = -CN
C
      GM(4,1) = -TOFF(3)*(BMIX(4)+BMIX(1))
      GM(4,3) = 2.*CN*BMIX(4)
      GM(4,5) = -BMIX(4)*BCOV(3) - CN**2
      GM(4,6) = -TOFF(3)
C
      DO 16 I = 1,7
      GM(3,I) = GM(2,I)
   16 CONTINUE
C
C    CALCUL DES COEFFICIENTS D'ELASTICITE
C     LES INDICES I ET J CORRESPONDENT AUX INDICES ALFA,
C    BETTA,LAMBDA ET MU ( PAR EX. I=1 ==> ALFA=1 ET BETTA=1
C     I=2 ==> ALFA=1 ET BETTA=2 , I=3 ==> ALFA=2 ET BETTA=1
C     I=4 ==> ALFA=2 ET BETTA=2 . ET IDEM POUR J ET LAMBDA,MU)
C
      CALL AZEROD(4,4,1,E)
      E(1,1) = (YOUNG/(1. - POISON**2))*(ACON(1)**2)
      E(1,4) = (YOUNG*POISON/(1. - POISON**2))*ACON(1)*ACON(3)
      E(2,2) = (YOUNG/(2.*(1.+POISON)))*ACON(1)*ACON(3)
      E(3,3) = E(2,2)
      E(2,3) = E(2,2)
      E(3,2) = E(2,2)
      E(4,1) = E(1,4)
      E(4,4) = (YOUNG/(1. - POISON**2))*(ACON(3)**2)
C
      END
