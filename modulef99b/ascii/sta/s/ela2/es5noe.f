        SUBROUTINE ES5NOE(NOCAL,NOTEL,NMAST,NTYTA,NINDI,NSTOC,NDSDE
     +             ,X1,Y1,NOREF,NDSM,SURFAC,LSURFA,ARET,LARET,P)
C ...................................................................
C
C           CALCULE LE SECOND MEMBRE LOCAL SUR UN ELEMENT L PAR
C           P(I)=SOMME(F(X)*PHII)
C           PUIS AJOUTE LES INTEGRALES DE SURFACE
C
C                       ENTREES
C                      =========
C         NOREF(4)           : NUMERO DE REFERENCE DES ARETES
C         X1(4),Y1(4)        : COORDONNEES DES SOMMETS
C         NDSM               : NOMBRE DE SECONDS MEMBRES
C         SURFAC             : FORCES VOLUMIQUES AUX NOEUDS
C         ARET               : FORCES SURFACIQUES SUR LES ARETES
C         NDSDE              : NUMERO DE SOUS DOMAINE
C         NOTEL              : OPTION DE TRAITEMENT
C                      SORTIES
C                      =======
C          P(NDSM,10)             : SECOND MEMBRE
C -------------------------------------------------------------------
C
        DIMENSION X1(*),Y1(*),X(5),Y(5),NOREF(*),IND(4),NP(3,4),
     +            SURFAC(NDSM,2,*),ARET(NDSM,2,*),P(NDSM, *),F(10)
     +            ,FSS(100),NOTEL(5)
         DOUBLE PRECISION P,X,Y,SURFAC,ARET,DIV1,SURF,X31,Y31,X42,
     +              Y42,FSS
      DATA IND/2,3,4,1/
      DATA NP/1,2,5,2,3,5,3,4,5,4,1,5/
C
C        INITIALISATION
C        --------------
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
       NMAST= NDSM*10*NBREMO
       NSTOC= -1
       IF(NOCAL.EQ.1) THEN
             NINDI=2
             LSURFA=10*NBREMO*NDSM
             LARET= 2*NBREMO*NDSM
             RETURN
      ELSE
C
C     CALCUL DES COORDONNEES DES NOEUDS
C     ---------------------------------
      DO 4 I=1,4
           X(I)=X1(I)
    4 Y(I)=Y1(I)
      X31=X(3)-X(1)
      Y31=Y(3)-Y(1)
      X42=X(4)-X(2)
      Y42=Y(4)-Y(2)
      DIV1=1./(Y31*X42-Y42*X31)
      X(5)=(X(1)*Y31*X42-X(2)*Y42*X31+(Y(2)-Y(1))*X31*X42)*DIV1
      Y(5)=(Y(2)*Y31*X42-Y(1)*Y42*X31-(X(2)-X(1))*Y31*Y42)*DIV1
C
      IF(ABS(NOTEL(1)).GE.20) THEN
           DO 5 I=1,5
               XII=X(I)
               YII=Y(I)
               ZII=0.
               NCOMP=2
               CALL SPEFOO(NDSDE,XII,YII,ZII,NDSM,NCOMP,P(1,2*I-1))
    5      CONTINUE
      END IF
C        CALCUL DES FORCES VOLUMIQUES
C        ----------------------------
                    DO 200 L=1,NDSM
       IF(ABS(NOTEL(1)).LT.20) THEN
           DO 3 I=1,10
    3      P(L,I)=0.
           DO 40 I=1,5
           DO 40 K=1,2
   40      F(2*I-2+K)=SURFAC(L,K,I)
       ELSE
           DO 41 I=1,10
                 F(I)=P(L,I)
   41      P(L,I)=0.
       END IF
C     INTEGRALES DE VOLUME
C     ---------------------
      DO 1 NT=1,4
           N1=NP(1,NT)
           N2=NP(2,NT)
           N3=NP(3,NT)
C
C            CALCUL DE SURF
           SURF=((X(N1)-X(N2))*(Y(N1)-Y(N3))-(X(N1)-X(N3))*
     +           (Y(N1)-Y(N2)))/24.
C          BOUCLE SUR LES DIRECTIONS
C          -------------------------
           DO 10 K=1,2
                J1=(N1-1)*2+K
                J2=(N2-1)*2+K
                J3=(N3-1)*2+K
                P(L,J1)=SURF*(F(J1)*2.+F(J2)+F(J3))+P(L,J1)
                P(L,J2)=SURF*(F(J2)*2.+F(J3)+F(J1))+P(L,J2)
                P(L,J3)=SURF*(F(J3)*2.+F(J1)+F(J2))+P(L,J3)
   10      CONTINUE
    1 CONTINUE
  200          CONTINUE
C
C     INTEGRALES DE SURFACES
C     -----------------------
      DO 2 IFACE=1,4
           IF(NOREF(IFACE))2,2,20
   20      I1=IFACE
           I2=IND(IFACE)
           SURF=SQRT((X(I1)-X(I2))**2+(Y(I1)-Y(I2))**2)*.5
           J1=2*I1-1
           J2=2*I2-1
           K1=2*I1
           K2=2*I2
           IF(ABS(NOTEL(IFACE+1)).LT.20) THEN
                DO 202 L=1,NDSM
                  P(L,J1)=P(L,J1)+SURF*ARET(L,1,IFACE)
                  P(L,J2)=P(L,J2)+SURF*ARET(L,1,IFACE)
                  P(L,K1)=P(L,K1)+SURF*ARET(L,2,IFACE)
                  P(L,K2)=P(L,K2)+SURF*ARET(L,2,IFACE)
  202          CONTINUE
           ELSE
              XII=X(I1)
              YII=Y(I1)
              ZII=0.
              NCOMP=2
              CALL SPEFOF(NOREF(IFACE),XII,YII,ZII,NDSM,NCOMP,FSS)
            DO 203 L=1,NDSM
               P(L,J1)=P(L,J1)+SURF*FSS(L)
               P(L,K1)=P(L,K1)+SURF*FSS(L+NDSM)
  203      CONTINUE
              XII=X(I2)
              YII=Y(I2)
              ZII=0.
              NCOMP=2
              CALL SPEFOF(NOREF(IFACE),XII,YII,ZII,NDSM,NCOMP,FSS)
            DO 204 L=1,NDSM
               P(L,J2)=P(L,J2)+SURF*FSS(L)
               P(L,K2)=P(L,K2)+SURF*FSS(L+NDSM)
  204      CONTINUE
            END IF
    2      CONTINUE
                     END IF
      END
