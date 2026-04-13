      SUBROUTINE MRMMAZ(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,SUR,LSUR,AE)
C **********************************************************************
C BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR POUR UN PROBLEME 
C ---   DE RECHERCHE DE MODES TRANSVERSES EN FORMULATION MIXTE DANS 
C       LE CAS AXISYMETRIQUE 
C **********************************************************************
C PARAMETRES D ENTREE : VOIR TR2P1D
C -------------------
C
C PARAMETRE RESULTAT :
C ------------------
C AE : MATRICE ELEMENTAIRE DE MASSE DE L ELEMENT
C      SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS
C      DE LA GAUCHE VERS LA DROITE EST STOCKEE
C **********************************************************************
C PROGRAMMEUR : LE MEUR    L.A.L ORSAY   1994
C **********************************************************************
      IMPLICIT NONE
      DOUBLE PRECISION AE(*),PG(4,3),POI(4),DXX(3),DYY(3),Z,R,DD,
     +            AIRE,PZ(4),PR(4),ZG,RG,FIJ,DZI,DRI,DZJ,DRJ,NIZ,
     +            NIR,NJZ,NJR
      INTEGER NOCAL,NOTEL(*),NMMAST,NTYTA,NINDI,NSTOC,NBREMO,LSUR,
     +        NOMOD,I,IJ,KBASE(3),II,JJ,I1,I2,J1,J2,NT,KI,KJ,IN1,
     +        INDICS,IN3,IN4,NWW,NOMO2
      REAL X(*),Y(*),XX(3),YY(3),SENS,SUR(*)
C
      COMMON/THELA0/IN1,INDICS,IN3,IN4,SENS(3),NOMOD,Z(3),R(3),
     +              AIRE,NWW(1002)
  100 FORMAT(' %% ERREUR MRMMAZ:: NUMERO DU MODE= 0')
C
      DATA PG(1,1)/0.333333333/ PG(1,2)/0.333333333/
      DATA PG(1,3)/0.333333333/
      DATA PG(2,1)/0.2/  PG(2,2)/0.2/  PG(2,3)/0.6/
      DATA PG(3,1)/0.2/  PG(3,2)/0.6/  PG(3,3)/0.2/
      DATA PG(4,1)/0.6/  PG(4,2)/0.2/  PG(4,3)/0.2/
      DATA POI/-0.5625,0.5208333,0.5208333,0.5208333/
C
      CALL TYPMOT(5,NBREMO)
      NSTOC= 1
      NMMAST= 21*NBREMO
      IF( NOCAL.LE.1 ) THEN
        NTYTA= 5
        NINDI= 1
        LSUR= 1
        RETURN
      END IF
      IF( INDICS.LE.0 ) THEN
        CALL SGNTRI(X,Y,XX,YY,SENS)
        DO 5 I=1,3
          DXX(I)= DBLE(XX(I))
          DYY(I)= DBLE(YY(I))
          Z(I)= DBLE(X(I))
          R(I)= DBLE(Y(I))
    5   CONTINUE
        DD= DXX(3)*DYY(1)-DYY(3)*DXX(1)
C
C SURFACE DU TRIANGLE
C
        AIRE= DABS(DD)/2.D0
C
C NUMERO DU MODE
C
        NOMOD= SUR(1)
        IF( NOMOD.EQ.0 ) THEN
          WRITE(*,100)
          STOP
        END IF
        INDICS= 1
      END IF
C
      DO 6 IJ=1,4
        PZ(IJ)= PG(IJ,1)*Z(1)+PG(IJ,2)*Z(2)+PG(IJ,3)*Z(3)
        PR(IJ)= PG(IJ,1)*R(1)+PG(IJ,2)*R(2)+PG(IJ,3)*R(3)
    6 CONTINUE
      KBASE(1)= 3
      KBASE(2)= 1
      KBASE(3)= 2
C
C CALCUL DE AE
C
      NOMO2= NOMOD*NOMOD
      DO 7 IJ=1,21
        AE(IJ)= 0.D0
    7 CONTINUE
C
C PARTIE CORRESPONDANT AUX D.L. MILIEUX DE COTES (CIRCULATIONS)
C TERMES I,J AVEC I=4,6 J=4,6
C
      DO 10 IJ=1,4
C
C POINT DE GAUSS
C
        ZG= PZ(IJ)
        RG= PR(IJ)
C
C TERMES DE MATRICE (II,J)
C
        DO 20 II=4,6
          KI= KBASE(II-3)
C
C FONCTION DE BASE II AU POINT DE GAUSS ( MULTIPLIEE PAR 2S )
C
          NIZ= R(KI)-RG
          NIR= ZG-Z(KI)
          DO 21 JJ=II,6
            KJ= KBASE(JJ-3)
C
C FONCTION DE BASE RELATIVE A J
C
            NJZ= R(KJ)-RG
            NJR= ZG-Z(KJ)
C
C TERME "MATRICE DE MASSE 2D MODE 0"
C
            FIJ= NIZ*NJZ+NIR*NJR
C
C TERME ADDITIF
C
            FIJ= FIJ+(3.D0*RG-R(KI))*(3.D0*RG-R(KJ))/FLOAT(NOMO2)
C
C LE PRODUIT SCALAIRE A ETE MULTIPLIE PAR 4 S**2
C ON DIVISE ICI PAR 4 S**2 ET ON DOIT MULTIPLIER PAR LE JACOBIEN  S
C D'OU LE FACTEUR 1/4S (LA SOMME DES POIDS EST 1)
C
            NT= (JJ-1)*JJ/2+II
            AE(NT)= AE(NT)+FIJ*POI(IJ)*RG
   21     CONTINUE
   20   CONTINUE
C
C PARTIE CORRESPONDANT AUX D.L. SOMMETS (E-TETA) 
C TERMES I,J AVEC I=1,3 J=1,3
C
        DO 30 II=1,3
          I1= II+1
          IF( I1.EQ.4 ) I1= 1
          I2= I1+1
          IF( I2.EQ.4 ) I2= 1
          DZI= Z(I2)-Z(I1)
          DRI= R(I2)-R(I1)
          DO 31 JJ=II,3
            J1= JJ+1
            IF( J1.EQ.4 ) J1= 1
            J2= J1+1
            IF( J2.EQ.4 ) J2= 1
            DZJ= Z(J2)-Z(J1)
            DRJ= R(J2)-R(J1)
            FIJ= DZI*DZJ+(1.D0+1.D0/FLOAT(NOMO2))*DRI*DRJ
            NT= (JJ-1)*JJ/2+II
            AE(NT)= AE(NT)+FIJ*POI(IJ)*RG
   31     CONTINUE
   30   CONTINUE
C
C PARTIE "CROISEE" : TERMES I,J AVEC I=4,6 J=1,3
C
        DO 40 II=4,6
          KI= KBASE(II-3)
C
C FONCTION DE BASE II AU POINT DE GAUSS ( MULTIPLIEE PAR 2S )
C
          NIZ= R(KI)-RG
          NIR= ZG-Z(KI)
          DO 41 JJ=1,3
            J1= JJ+1
            IF( J1.EQ.4 ) J1= 1
            J2= J1+1
            IF( J2.EQ.4 ) J2= 1
            DZJ= Z(J2)-Z(J1)
            DRJ= R(J2)-R(J1)
            FIJ= NIR*DZJ-NIZ*DRJ+(3.D0*RG-R(KI))*DRJ/(NOMO2)
            NT= (II-1)*II/2+JJ
            AE(NT)= AE(NT)+FIJ*POI(IJ)*RG
   41     CONTINUE
   40   CONTINUE
   10 CONTINUE
C
      DO 50 II=4,6
        DO 51 JJ=II,6
          NT= (JJ-1)*JJ/2+II
          AE(NT)= AE(NT)*DBLE(SENS(II-3))*DBLE(SENS(JJ-3))/(4.D0*AIRE)
   51   CONTINUE
        DO 52 JJ=1,3
          NT= (II-1)*II/2+JJ
          AE(NT)= AE(NT)*DBLE(SENS(II-3))/(4.D0*AIRE)
   52   CONTINUE
   50 CONTINUE     
C
      DO 60 II=1,3
        DO 61 JJ=II,3
          NT= (JJ-1)*JJ/2+II
          AE(NT)= AE(NT)/(4.D0*AIRE)
   61   CONTINUE
   60 CONTINUE
      RETURN
      END
