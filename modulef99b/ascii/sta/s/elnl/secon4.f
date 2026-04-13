      SUBROUTINE SECON4(M,F,X,Y,Z,P,NOREF,NONEU,IPRES,NBPRE,NOPRE,
     +   FONINT,EFFORT)
C ...................................................................
C
C      CALCULE LE SECOND MEMBRE LOCAL SUR UN ELEMENT L PAR
C      P(I)=SOMME(2*PI*X*F(X)*PHII)-COEF(I,J)*XX(J)
C      PUIS AJOUTE LES INTEGRALES DE SURFACE
C
C -------------------------------------------------------------------
C                       ENTREES
C                      =========
C         F(3,4)              : VALEURS DES FORCES AUX NOEUDS
C         X(4),Y(4),Z(4)    : COORDONNEES DES NOEUDS
C         NOREF(4)          : NUMERO DE REFERENCE DES ARETES
C         EFFORT(I,J,X,Y,Z) : FONCTION FOURNIE PAR L UTILISATEUR
C                             QUI DONNE :
C                             - LES VALEURS DES FORCES
C                               SURFACIQUES DANS LA DIRECTION I
C                               POUR LE S.D -J
C                             - LES FORCES LINEIQUES DANS LA
C                               DIRECTION I POUR LE COTE DE REFERENCE J
C
C                      SORTIES
C                      =======
C          P(3,4)             : SECOND MEMBRE
C -------------------------------------------------------------------
C
C     INTEGRALES DE VOLUME
C     --------------------
      DOUBLE PRECISION F,P,EFFORT
      DIMENSION M(*),F(3,4),P(3,4)
      DOUBLE PRECISION CX,CY,CF11,CF12,CF21,CF22,DET,XAL,XG,YG,
     +                 F11,F12,F21,F22,FF
      DIMENSION IEPS(2,4),NONEU(4),IPRES(*),NOPRE(*)
      DIMENSION X(4),Y(4),Z(4),XX(4),NOREF(4),IND(4)
      LOGICAL FONINT
      EXTERNAL EFFORT
      DATA IND/2,3,4,1/
      DATA PI/3.1415927/
      DATA IEPS/1,1,-1,1,-1,-1,1,-1/
      DATA XAL/.577350269189/
      X1=X(1)
      Y1=Y(1)
      X2=X(2)
      Y2=Y(2)
      X3=X(3)
      Y3=Y(3)
      X4=X(4)
      Y4=Y(4)
      CX=X1-X2+X3-X4
      CY=Y1-Y2+Y3-Y4
      CF11=X1-X2-X3+X4
      CF12=X1+X2-X3-X4
      CF21=Y1-Y2-Y3+Y4
      CF22=Y1+Y2-Y3-Y4
      DO 1 I=1,4
      DO 1 J=1,3
    1 P(J,I)=0.D0
      DO 10 IG=1,4
           XG=XAL*IEPS(1,IG)
           YG=XAL*IEPS(2,IG)
           F11=.25*(CF11+CX*YG)
           F12=.25*(CF12+CX*XG)
           F21=.25*(CF21+CY*YG)
           F22=.25*(CF22+CY*XG)
           DET=F11*F22-F21*F12
           XRG=PI*.5*(X1*(1.+XG)*(1.+YG)+X2*(1.-XG)*(1.+YG)
     +                +X3*(1.-XG)*(1.-YG)+X4*(1.+XG)*(1.-YG))
           DO 100 J=1,3
           FF=DET*XRG*.25*(F(J,1)*(1.+XG)*(1.+YG)+F(J,2)*(1.-XG)*(1.
     +        +YG)+F(J,3)*(1.-XG)*(1.-YG)+F(J,4)*(1.+XG)*(1.-YG))
           DO 11 JJ=1,4
                P(J,JJ)=P(J,JJ)+FF*.25*(1.+IEPS(1,JJ)*XG)*(1.+
     +               IEPS(2,JJ)*YG)
   11      CONTINUE
  100      CONTINUE
   10  CONTINUE
C
C     INTEGRALES DE SURFACES
C     -----------------------
      DO 2 IFACE=1,4
           IF(NOREF(IFACE))2,2,20
   20      I1=IFACE
           I2=IND(IFACE)
           SURF=SQRT((X(I1)-X(I2))**2+(Y(I1)-Y(I2))**2)*PI
           DO 21 J=1,3
           IF (FONINT) THEN
              P(J,I1)=P(J,I1)+SURF*X(I1)*EFFOR1(M,J,NOREF(IFACE),
     +                        X(I1),Y(I1),Z(I1))
              P(J,I2)=P(J,I2)+SURF*X(I2)*EFFOR1(M,J,NOREF(IFACE),
     +                        X(I2),Y(I2),Z(I2))
           ELSE
              P(J,I1)=P(J,I1)+SURF*X(I1)*EFFORT(J,NOREF(IFACE),
     +                        X(I1),Y(I1),Z(I1))
              P(J,I2)=P(J,I2)+SURF*X(I2)*EFFORT(J,NOREF(IFACE),
     +                        X(I2),Y(I2),Z(I2))
           END IF
   21      CONTINUE
           DO 22 IP = 1,NBPRE
           IF(NOREF(IFACE).EQ.NOPRE(IP)) THEN
                IPRES(2)=IPRES(2)+1
                IDEB=IPRES(1)+1
                IPRES(IDEB)=NOREF(IFACE)
                IPRES(IDEB+1)=1
                IPRES(IDEB+2)=NONEU(I1)
                IPRES(IDEB+3)=NONEU(I2)
                IPRES(1)=IPRES(1)+4
          END IF
   22      CONTINUE
    2 CONTINUE
C
      END
