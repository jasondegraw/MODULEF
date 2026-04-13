        SUBROUTINE ESP2P1(NOCAL,NOTEL,NMAST,NTYTA,NINDI,NSTOC,NDSDE
     +             ,X1,Y1,NOREF,NDSM,SURFAC,LSURFA,ARET,LARET,P)
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C           CALCULE LE SECOND MEMBRE LOCAL SUR UN ELEMENT L PAR
C           P(I)=SOMME(F(X)*PHII)
C           PUIS AJOUTE LES INTEGRALES DE SURFACE
C
C                       ENTREES
C                      =========
C         NOREF(3)           : NUMERO DE REFERENCE DES ARETES
C         X1(3),Y1(3)        : COORDONNEES DES SOMMETS
C         NDSM               : NOMBRE DE SECONDS MEMBRES
C         SURFAC             : FORCES VOLUMIQUES AUX NOEUDS
C         ARET               : FORCES SURFACIQUES SUR LES ARETES
C         NDSDE              : NUMERO DE SOUS DOMAINE
C         NOTEL              : OPTION DE TRAITEMENT
C                      SORTIES
C                      =======
C          P(NDSM,15)             : SECOND MEMBRE
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION X1(*),Y1(*),X(6),Y(6),NOREF(*),IND(3),NP(3,4),
     +          SURFAC(NDSM,2,*),ARET(NDSM,2,*),P(NDSM,15),F(15),
     +          FSS1(100),FSS2(100),FSS3(100),NOTEL(4) ,NDL1(6)
      DOUBLE PRECISION P,X,Y,SURFAC,ARET,SURF,FSS1,FSS2,FSS3,F
      DATA IND/2,3,1/
      DATA NP/1,4,6,2,5,4,3,6,5,4,5,6/
      DATA NDL1/0,3,6,9,11,13/
C
C        INITIALISATION
C        --------------
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
       NMAST= NDSM*15*NBREMO
       NSTOC= -1
       IF(NOCAL.EQ.1) THEN
             NINDI=2
             LSURFA=NDSM*12*NBREMO
             LARET= 6*NBREMO*NDSM
             RETURN
      ELSE
C
C     CALCUL DES COORDONNEES DES NOEUDS
C     ---------------------------------
      DO 4 I=1,3
           X(I)=X1(I)
    4 Y(I)=Y1(I)
      X(4)=(X(1)+X(2))*.5
      Y(4)=(Y(1)+Y(2))*.5
      X(5)=(X(2)+X(3))*.5
      Y(5)=(Y(2)+Y(3))*.5
      X(6)=(X(1)+X(3))*.5
      Y(6)=(Y(1)+Y(3))*.5
C
      IF(ABS(NOTEL(1)).GE.20) THEN
           DO 5 I=1,6
               XII=X(I)
               YII=Y(I)
               ZII=0.
               NCOMP=2
               CALL SPEFOO(NDSDE,XII,YII,ZII,NDSM,NCOMP,P(1,2*I-1))
    5      CONTINUE
      END IF
C
C        CALCUL DES FORCES VOLUMIQUES
C        ----------------------------
C
      DO 200 L=1,NDSM
         IF(ABS(NOTEL(1)).LT.20) THEN
           DO 40 I=1,6
           DO 40 K=1,2
   40      F(2*I-2+K)=SURFAC(L,K,I)
         ELSE
           DO 41 I=1,12
                 F(I)=P(L,I)
   41      CONTINUE
         END IF
            DO 3 I=1,15
    3        P(L,I)=0.
C
C     INTEGRALES DE VOLUME
C     ---------------------
C
      DO 1 NT=1,4
           N1=NP(1,NT)
           N2=NP(2,NT)
           N3=NP(3,NT)
C
C            CALCUL DE SURF
C            --------------
C
           SURF=((X(N1)-X(N2))*(Y(N1)-Y(N3))-(X(N1)-X(N3))*
     +           (Y(N1)-Y(N2)))/24.
C
C          BOUCLE SUR LES DIRECTIONS
C          -------------------------
C
           DO 10 K=1,2
                J1=(N1-1)*2+K
                J2=(N2-1)*2+K
                J3=(N3-1)*2+K
                JJ1=NDL1(N1)+K
                JJ2=NDL1(N2)+K
                JJ3=NDL1(N3)+K
                P(L,JJ1)=SURF*(F(J1)*2.+F(J2)+F(J3))+P(L,JJ1)
                P(L,JJ2)=SURF*(F(J2)*2.+F(J3)+F(J1))+P(L,JJ2)
                P(L,JJ3)=SURF*(F(J3)*2.+F(J1)+F(J2))+P(L,JJ3)
   10      CONTINUE
    1 CONTINUE
  200          CONTINUE
C
C     INTEGRALES DE SURFACES
C     -----------------------
      DO 2 IFACE=1,3
           IF(NOREF(IFACE))2,2,20
   20      I1=IFACE
           I2=IND(IFACE)
           I3=I1+3
           J1=NDL1(I1)+1
           K1=NDL1(I1)+2
           J2=NDL1(I2)+1
           K2=NDL1(I2)+2
           J3=NDL1(I3)+1
           K3=NDL1(I3)+2
           SURF=SQRT((X(I1)-X(I2))**2+(Y(I1)-Y(I2))**2)/6.D+00
           IF(ABS(NOTEL(IFACE+1)).LT.20) THEN
                DO 202 L=1,NDSM
                  FSS1(L)=ARET(L,1,IFACE)
                  FSS1(L+NDSM)=ARET(L,2,IFACE)
                  FSS2(L)=ARET(L,1,IFACE)
                  FSS2(L+NDSM)=ARET(L,2,IFACE)
                  FSS3(L)=ARET(L,1,IFACE)
  202             FSS3(L+NDSM)=ARET(L,2,IFACE)
           ELSE
              ZII=0.
              NCOMP=2
              CALL SPEFOF(NOREF(IFACE),X(I1),Y(I1),ZII,NDSM,NCOMP,FSS1)
              CALL SPEFOF(NOREF(IFACE),X(I2),Y(I2),ZII,NDSM,NCOMP,FSS2)
              CALL SPEFOF(NOREF(IFACE),X(I3),Y(I3),ZII,NDSM,NCOMP,FSS3)
           END IF
           DO 203 L=1,NDSM
               P(L,J1)=P(L,J1)+SURF*FSS1(L)
               P(L,J2)=P(L,J2)+SURF*FSS2(L)
               P(L,J3)=P(L,J3)+SURF*FSS3(L)*4
               P(L,K1)=P(L,K1)+SURF*FSS1(L+NDSM)
               P(L,K2)=P(L,K2)+SURF*FSS2(L+NDSM)
               P(L,K3)=P(L,K3)+SURF*FSS3(L+NDSM)*4
  203      CONTINUE
    2      CONTINUE
      END IF
      END
