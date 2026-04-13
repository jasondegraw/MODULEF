      SUBROUTINE TR2P3D(M,DM,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SURFAM,LSURFM,ARETEM,LARETM,
     +                  NOREF,NFPOBA,LCPT,AE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C   ---    INTERPOLATION D HERMITE P3 PRIME (ON ELIMINE LE BARYCENTRE)
C          SUR UN TRIANGLE DROIT
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D''ENTREE :   VOIR TR2P1D
C   --------------------
C   PARAMETRE RESULTAT :
C   ------------------
C   AE   : MATRICE DE RAIDEUR STOCKE DE FACON SYMETRIQUE DE HAUT EN BAS
C          ET DE LA GAUCHE VERS LA DROITE. 45 COEFFICIENTS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : L. FERRAGUT  LAN      PARIS  JUIN 1980
C  ...................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION DM(*), HIJ1(45),HIJ2(9,9),HIJ4(45)
     + ,X21,Y21,X31,Y31,A(9,9),B(45),B1,B2,B3,A1,A2,A3,DELTA,
     +  DELTA1,DELT11,DELTA2,DELT22,DELTA3,DELT33,AU156,AU22,AU13,AU4
     + ,BE(45)
      DIMENSION M(*),NOTELM(*),SURFAM(*),ARETEM(*),AE( *),NOREF(*)
      COMMON/THELA0/I,INDICS,INDICH,I1,I2,I3,X21,Y21,X31,Y31,A,
     +  DELTA,J,K,B,B1,B2,B3,A1,A2,A3,DELTA1,DELT11,DELTA2,DELT22,
     +  DELTA3,DELT33,AU156,AU22,AU13,AU4,N1,NMMM(721)
C
      DATA IA2P3D/0/
C
      N2P3D = ICHAR4('2P3D')
      NMMAST = 45
      NSTOC  = 1
      NTY    = IINFO('REEL2')
      CALL TYPMOT(NTY,NBREMO)
CC
      IF ( NOCAL .LE. 1 ) THEN
         NINDI=1
         NTYTA=2
         LSURFM=3
         LARETM=1
         CALL FINDEL(M,NTY,N2P3D,IA2P3D,NFPOBA)
         RETURN
       END IF
C
       CALL FINDIA(N2P3D,IA2P3D)
       IF ( IA2P3D .LE .0 ) CALL FINDEL(M,NTY,N2P3D,IA2P3D,NFPOBA)
C      ATTENTION DECALAGE DE 2 (CAD 2 EN SIMPLE, 1 EN DOUBLE
       IA1=(IA2P3D+1)/NBREMO
       DO 106 I=1,45
          HIJ1(I)=DM(IA1+45+I)
          HIJ4(I)=DM(IA1+171+I)
  106  CONTINUE
       I =0
       DO 107 K=1,9
          DO 107 L=1,9
             I=I+1
             HIJ2(L,K)=DM(IA1+90+I)
  107  CONTINUE
      X21=X(2)-X(1)
      X31=X(3)-X(1)
      Y21=Y(2)-Y(1)
      Y31=Y(3)-Y(1)
      DELTA=X21*Y31-X31*Y21
      INDICS=1
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) ) / 3.
         YG     = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SURFAM(1))
      END IF
      IF ( NOTELM(1) .GT. 0 ) THEN
C        --  MATERIAU ISOTROPE
         B1=SURFAM(1)/DELTA
         A1=B1*(Y31*Y31+X31*X31)
         A2=-B1*(Y21*Y31+X21*X31)
         A3=B1*(Y21*Y21+X21*X21)
      ELSE
C        --   MATERIAU ANISOTROPE
         B1=SURFAM(1)/DELTA
         B2=SURFAM(2)/DELTA
         B3=SURFAM(3)/DELTA
         A1=(B1*Y31-B2*X31)*Y31+(-B2*Y31+B3*X31)*X31
         A2=(-B1*Y21+B2*X21)*Y31+(B2*Y21-B3*X21)*X31
         A3=(B1*Y21-B2*X21)*Y21+(-B2*Y21+B3*X21)*X21
      END IF
C     --   LES TERMES DE SURFACE
       N1=0
      DO 40 J=1,9
         DO 50 I=1,J
         N1=N1+1
         B(N1)=A1*HIJ1(N1)+A2*(HIJ2(I,J)+HIJ2(J,I))+A3*HIJ4(N1)
   50    CONTINUE
   40 CONTINUE  
C
C     --   LES TERMES DES ARETES
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
            XG     = ( X(1) + X(2) ) / 2.
            YG     = ( Y(1) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(1),XG,YG,N,LONG,ARETEM(1))
         END IF
         DELTA1=DSQRT(X21*X21+Y21*Y21)
         DELT11=DELTA1*ARETEM(1)/420.
         AU156=156.*DELT11
         AU22=22.*DELT11
         AU13=13.*DELT11
         AU4=4.*DELT11
         B(1)=B(1)+AU156
         B(2)=B(2)+AU22
         B(3)=B(3)+AU4
         B(7)=B(7)+ 54.*DELT11
         B(8)=B(8)+AU13
         B(10)=B(10)+AU156
         B(16)=B(16)+AU13
         B(17)=B(17)+3.*DELT11
         B(19)=B(19)+AU22
         B(21)=B(21)+AU4
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
            XG     = ( X(3) + X(2) ) / 2.
            YG     = ( Y(3) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARETEM(2))
         END IF
         DELTA2=SQRT((X(3)-X(2))**2+(Y(3)-Y(2))**2)
         DELT22=DELTA2*ARETEM(2)/420.
         AU156=156.*DELT22
         AU22=22.*DELT22
         AU13=13.*DELT22
         AU4=4.*DELT22
         B(10)=B(10)+AU156
         B(14)=B(14)+AU22
         B(15)=B(15)+AU4
         B(25)=B(25)+ 54.*DELT22
         B(26)=B(26)+AU13
         B(28)=B(28)+AU156
         B(40)=B(40)+AU13
         B(41)=B(41)+3.*DELT22
         B(43)=B(43)+AU22
         B(45)=B(45)+AU4
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
            XG     = ( X(3) + X(1) ) / 2.
            YG     = ( Y(3) + Y(1) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARETEM(3))
         END IF
         DELTA3=DSQRT(X31*X31+Y31*Y31)
         DELT33=DELTA3*ARETEM(3)/420.
         AU156=156.*DELT33
         AU22=22.*DELT33
         AU13=13.*DELT33
         AU4=4.*DELT33
         B(1)=B(1)+AU156
         B(4)=B(4)+AU22
         B(6)=B(6)+AU4
         B(22)=B(22)+ 54.*DELT33
         B(24)=B(24)+AU13
         B(28)=B(28)+AU156
         B(29)=B(29)+AU13
         B(31)=B(31)+3.*DELT33
         B(35)=B(35)+AU22
         B(36)=B(36)+AU4
      END IF
C
C PASSAGE DES DEGRES DE LIBERTE SELON LES ARETES AUX DEGRES
C DE LIBERTE SELON LA REFERENCE OXY
C
    5  CONTINUE
      DO 400 I1= 1,9
         DO 500 I2= 1,9
         A(I2,I1)=0.0
  500    CONTINUE
  400 CONTINUE
C
      A(1,1)=1.0
      A(4,4)=1.0
      A(7,7)=1.0
      A(2,2)=X21
      A(3,2)=X31
      A(2,3)=Y21
      A(3,3)=Y31
      A(5,5)=X(3)-X(2)
      A(6,5)=-X21
      A(5,6)=Y(3)-Y(2)
      A(6,6)=-Y21
      A(8,8)=-X31
      A(9,8)=X(2)-X(3)
      A(8,9)=-Y31
      A(9,9)=Y(2)-Y(3)
      INDICH=1
C
C CALCUL DU PRODUIT TA*B*A
C
  300 CALL TABA0D (9,9,A,B,BE)
        DO 310 I=1,45
  310   AE(I)=BE(I)  
      END
