      SUBROUTINE BLOATD(NOEUD1,NOEUD2,NPAS,NDL1,NDL2,NPASL,V,A,B
     +,VTG,NDSM,NIVO,NOE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            UTILITAIRE BLOATD
C            *****************
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BLOCAGE DES DEGRES DE LIBERTE DE NUMERO LOCAL NDL1
C A NDL2 PAR PAS DE NPASL
C EN TOUS LES NOEUDS NOEUD1 A NOEUD2 PAR PAS DE NPAS
C V   : VALEUR DE BLOCAGE EN DOUBLE PRECISION
C A   : MATRICE STOCKEE SOUS FORME TRIANGULAIRE PLEINE
C B   : SECONDS MEMBRES B(NDSM,NOMBRE DE D.L.)
C NDSM: NOMBRE DE SECONDS MEMBRES
C VTG : VALEUR TRES GRANDE SERVANT AU BLOCAGE
C NIVO  : C.F CLATRI
C NOE  : NOMBRE TOTAL DE NOEUDS DU MAILLAGE
C
C ICI VERSION DOUBLE PRECISION
C **********************************************************************
C   PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C ......................................................................
      DOUBLE  PRECISION  X,A,B,V
      DIMENSION   A(*),B(*)
              DO  7  I= NOEUD1, NOEUD2, NPAS
C  ADRESSAGE AU DEBUT DU BLOC RESERVE AU IEME NOEUD DE A ET B
              IB= NDL(I)
              IF(NIVO-1) 16,15,16
   16 IH=IB
      IMI=1
C      IPMI=1    OPTIM
      IL=NDL(I+1)-IB
      IMU=IB*(IB+1)/2
   15          IBB=IB*NDSM
C BOUCLE SUR LES D.L. A BLOQUER
                  DO 10  K= NDL1,NDL2,NPASL
                  IF(NIVO.GT.2) GOTO 35
                  IF(NIVO.EQ.1) GOTO 1
                  IA=IMU+K*IH+K*(K+1)/2
                  IF(NIVO) 4,4,5
    4             A(IA)=VTG
                  GOTO 6
    5             IF(A(IA).EQ.0.) A(IA)=1.
                  A(IA)= A(IA) * VTG
    6             IF(NIVO) 9,9,1
    1             IB=IBB+(K-1)*NDSM
                  IF(NIVO-1) 9,12,13
   12             X=V*VTG
                  GOTO 14
   13             X=A(IA)*V
C
   14                   DO 11 L=1,NDSM
                        IB=IB+1
                        B(IB)=X
   11                   CONTINUE
                   GOTO 9
C
C TRAITEMENT DES COEFFICIENTS DE LA COLONNE ASSOCIEE AU DEGRE DE LIBERTE
   35 K1=K-1
C ADRESSE DU COEFFICIENT DIAGONAL QUI PRECEDE LA COLONNE
      IA0=IMU+K1*IH+K*K1/2
      I1=IH+K1
      NDLII=IMI-2
      IF(I1.LT.1) GO TO 26
           DO 21 II=1,I1
           IA=IA0+II
           X=A(IA)
           IF(X.EQ.0) GO TO 21
           IF(NIVO.EQ.4) GO TO 32
           X=-X*V
           IB=(NDLII+II)*NDSM
                DO 22 L=1,NDSM
                IB=IB+1
                B(IB)=B(IB)+X
   22           CONTINUE
   32      A(IA)=0.
   21      CONTINUE
C TRAITEMENT DU COEFFICIENT DIAGONAL
   26 IA=IA0+I1+1
      A(IA)=VTG
      IF(NIVO.EQ.4) GO TO 33
      IB=(NDLII+I1+1)*NDSM
           DO 23 L=1,NDSM
           IB=IB+1
           B(IB)=V*VTG
   23      CONTINUE
C TRAITEMENT DES COEFFICIENTS DE LA LIGNE C.A.D LES COEFFICIENTS
C  SOUS LA DIAGONALE
C
C TRAITEMENT DES D.L AU DELA DE K DE LA LIGNE NDL(I)+K
   33 K1=K+1
      IF(K1.GT.IL) GO TO 24
           DO 25 II=K1,IL
           IA=IA+IH+II
           IAK=IA-II+K
           IF(NIVO.EQ.4) GO TO 34
           X=-A(IAK)*V
               DO 28 L=1,NDSM
               IB=IB+1
               B(IB)=B(IB)+X
   28          CONTINUE
   34      A(IAK)=0.
   25      CONTINUE
C TRAITEMENT DES NOEUDS I+1,...MAXO(NOE,I+LBDP)
   24 I1=I+1
      IF(I1.GT.NOE) GOTO 9
      NDLII=NDL(I)+K
           DO 29 I3=I1,NOE
      IL3=NDL(I3+1)-NDL(I3)
      IH3=NDL(I3)
           IB0=NDL(I3)
      IA=NDL(I3)*(NDL(I3)+1)/2
               DO 30 II=1,IL3
               IA=IA+IH3+II
               IAK=IA-(IB0+II)+NDLII
               IF(NIVO.EQ.4) GO TO 36
               X=A(IAK)
               IF(X.EQ.0) GO TO 30
               X=-X*V
               IB=(IB0+II-1)*NDSM
                   DO 31 L=1,NDSM
                   IB=IB+1
                   B(IB)=B(IB)+X
   31              CONTINUE
   36          A(IAK)=0.
   30          CONTINUE
   29     CONTINUE
    9 CONTINUE
   10  CONTINUE
    7  CONTINUE
C
      END
