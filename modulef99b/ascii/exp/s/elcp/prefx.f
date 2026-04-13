      SUBROUTINE PREFX (NBNE,NBP,NBI,X,Y,Z,PREF0,D1PRE0,D2PRE0,
     &                  PREF,D1PREF,D2PREF)
C***********************************************************************
C     LABORATOIRE DE PRODUCTIQUE                  TEL 97.05.94.11      *
C     CENTRE DE GENIE INDUSTRIEL                                       *
C     56520        GUIDEL-PLAGES                                       *
C***********************************************************************
C                                                                      *
C     TITRE:  PREFX                                                    *
C                                                                      *
C     DATE:   06/07/90                                                 *
C                                                                      *
C     AUTEUR: TATHI/RIO                                                *
C                                                                      *
C     BUT:    DETERMINE LES FONCTIONS P ET LEURS DERIVEES SUR          *
C             L'ELEMENT DE REFERENCE, RESPECTANT LES CONTINUITES       *
C             C1 AUX NOEUDS                                            *
C                                                                      *
C     MODIFICATIONS:                                                   *
C     ____________________________________________________________     *
C     ! DATE  !  AUTEUR   !   BUT                                !     *
C     ------------------------------------------------------------     *
C     !       !           !                                      !     *
C     !       !           !                                      !     *
C                                                                      *
C     DERNIERE MISE A JOUR:   <891218.1457>                            *
C                                                                      *
C***********************************************************************
C ---------------- DECLARATIONS DES VARIABLES --------------------------
C     '''''''''''''''''''''''''''''''''''''' PARAMETRES D'ENTREE '''''''
      INTEGER     NBNE,NBP,NBI
      REAL        X(*),Y(*),Z(*)
      DOUBLE PRECISION      PREF0(NBNE,NBP,NBI),
     &            D1PRE0(2,NBNE,NBP,NBI),
     &            D2PRE0(2,2,NBNE,NBP,NBI)
C     '''''''''''''''''''''''''''''''''''''' PARAMETRES DE SORTIE ''''''
      DOUBLE PRECISION      PREF(NBNE,NBP,NBI),
     &            D1PREF(2,NBNE,NBP,NBI),
     &            D2PREF(2,2,NBNE,NBP,NBI)
C     ''''''''''''''''''''''''''''''''''''' VARIABLES INTERNES '''''''''
      INTEGER     N,NI,IA,IB
      INTEGER     N1,N2,N3,N4
      DOUBLE PRECISION      J11,J12,J21,J22
      DOUBLE PRECISION      MXI,PXI,XN(2)
C     -----------------------------------------------------
C     CAS DU QUADRANGLE, NBP=3, P1=U3, P2=DU3/DX, P3=DU3/DY
C     -----------------------------------------------------
      DO 10 N= 1,NBNE
C         -----------
C         CALCUL DE J
C         -----------
          IF (N.EQ.1) THEN
              XN(1)= -1.D0
              XN(2)= -1.D0
          ELSE IF (N.EQ.2) THEN
              XN(1)= 1.D0
              XN(2)= -1.D0
          ELSE IF (N.EQ.3) THEN
              XN(1)= 1.D0
              XN(2)= 1.D0
          ELSE
C             (N.EQ.4)
              XN(1)= -1.D0
              XN(2)= 1.D0
          END IF
          MXI= 1.D0-XN(2)
          PXI= 1.D0+XN(2)
          J11= 0.25D0*(-MXI*X(1)+MXI*X(2)+PXI*X(3)-PXI*X(4))
          J12= 0.25D0*(-MXI*Y(1)+MXI*Y(2)+PXI*Y(3)-PXI*Y(4))
          MXI= 1.D0-XN(1)
          PXI= 1.D0+XN(1)
          J21= 0.25D0*(-MXI*X(1)-PXI*X(2)+PXI*X(3)+MXI*X(4))
          J22= 0.25D0*(-MXI*Y(1)-PXI*Y(2)+PXI*Y(3)+MXI*Y(4))
C         -----------------------------------------
C         CALCUL DES NOUVELLES VALEURS DE REFERENCE
C         AUX POINTS D'INTEGRATION
C         -----------------------------------------
          DO 20 NI= 1,NBI
              PREF(N,1,NI)= PREF0(N,1,NI)
              PREF(N,2,NI)= J11*PREF0(N,2,NI)+J21*PREF0(N,3,NI)
              PREF(N,3,NI)= J12*PREF0(N,2,NI)+J22*PREF0(N,3,NI)
              DO 30 IA= 1,2
                  D1PREF(IA,N,1,NI)= D1PRE0(IA,N,1,NI)
                  D1PREF(IA,N,2,NI)= J11*D1PRE0(IA,N,2,NI)
     &                               +J21*D1PRE0(IA,N,3,NI)
                  D1PREF(IA,N,3,NI)= J12*D1PRE0(IA,N,2,NI)
     &                               +J22*D1PRE0(IA,N,3,NI)
                  DO 40 IB= 1,2
                      D2PREF(IA,IB,N,1,NI)= D2PRE0(IA,IB,N,1,NI)
                      D2PREF(IA,IB,N,2,NI)= J11*D2PRE0(IA,IB,N,2,NI)
     &                                      +J21*D2PRE0(IA,IB,N,3,NI)
                      D2PREF(IA,IB,N,3,NI)= J12*D2PRE0(IA,IB,N,2,NI)
     &                                      +J22*D2PRE0(IA,IB,N,3,NI)
40                CONTINUE
30            CONTINUE
20        CONTINUE
10    CONTINUE
      RETURN
      END
