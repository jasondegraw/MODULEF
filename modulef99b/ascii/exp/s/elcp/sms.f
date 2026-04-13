      SUBROUTINE   SMS (NDSM,NBNE,X,Y,Z,NBC,COTE,NBPN,
     &                  NBP,NBI,PI,PHI,DPHIREF,
     &                  PREF,D1PREF,D2PREF,
     &                  DTAUN,D2TAUN,DTAU,D2TAU,
     &                  P0,D1P0,D2P0,D,D1,D2,
     &                  B,C,VOL,L,T,SG,BE)
C                                                                      *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C     LABORATOIRE DE PRODUCTIQUE        CENTRE DE GENIE INDUSTRIEL     *
C          TEL 97.05.94.11              56520        GUIDEL-PLAGES     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        28/02/90                                            *
C                                                                $     *
C     AUTEUR:      J-P HILY                                            *
C                                                                $     *
C     BUT:         CALCUL DU SECOND MEMBRE POUR UN ELEMENT SOUMIS      *
C                  A UNE CHARGE DE SURFACE                             *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                  ..................................... EN ENTREE     *
C                                                                      *
      INTEGER     NBNE,NBC,NBP,NBI,NDSM
      INTEGER     NBPN(NBNE)
      REAL        X(*),Y(*),Z(*)
      DOUBLE PRECISION      PI(NBI),DTAUN(2,NBNE,NBNE),
     &            D2TAUN(2,2,NBNE,NBNE),DTAU(2,NBNE,NBI),
     &            D2TAU(2,2,NBNE,NBI),P0(NBNE,NBP,NBI),
     &            D1P0(2,NBNE,NBP,NBI),D2P0(2,2,NBNE,NBP,NBI),
     &            PHI(NBNE,NBI),DPHIREF(2,NBNE,NBI),
     &            B(2,2,NBC,2),C(2,2,NBC,2,NBC),VOL(NDSM,3,4),
     &            L(NBNE,NBI),COTE(2)
C                  ..................................... EN SORTIE     *
      DOUBLE PRECISION      PREF(NBNE,NBP,NBI),
     &            D1PREF(2,NBNE,NBP,NBI),D2PREF(2,2,NBNE,NBP,NBI),
     &            D(2,NBNE),D1(2,NBNE,NBP),D2(2,2,NBNE,NBP),
     &            T(3,NBNE),SG(4+NBP,NBNE),BE(NDSM,(4+NBP)*NBNE)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      DOUBLE PRECISION      TL(3),DET,J1(4),T1(8),T2(16)
      INTEGER     NI,I,NG,N,M,IA,IL,IG,MC,IC,NC
      INTEGER     INDSM,J,II,IP,NDL,IG00
      DOUBLE PRECISION      XCOTE
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     VERIFICATION:                                                    *
C                                                                      *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     MODIFICATIONS:                                                   *
C                                                                      *
C     !  DATE  !   AUTEUR   !       BUT                          !     *
C     ------------------------------------------------------------     *
C     !07/01/92!   TATHI    !ADAPTATION MODULEF-PLAQUE EPAISSE   !     *
C     !        !            !                                    !     *
C                                                               $$     *
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C                                                                      *
      NC=NBC
C     --------------------------------------------------
C     CALCUL DES FONCTIONS D'INTERPOLATION SUR L'ELEMENT
C     --------------------------------------------------
      CALL P0PREF(X,Y,Z,NBNE,DTAUN,D2TAUN,NBP,NBPN,NBI,P0,
     &            D1P0,D2P0,PREF,D1PREF,D2PREF)
      NDL=4+NBP
      CALL DINVEC(SG,NDL*NBNE)
      DO 10 INDSM=1,NDSM
        DO 20 I=1,NBNE
          DO 30 J=1,3
            T(J,I)= VOL(INDSM,J,1)
30        CONTINUE
20      CONTINUE
        DO 40 NI=1,NBI
          CALL TRANSE(X,Y,Z,NBNE,DTAU,D2TAU,DET,J1,T1,T2)
          CALL DDX(J1,T1,T2,NBNE,NBP,NBPN,DPHIREF(1,1,NI),
     &           D1PREF(1,1,1,NI),D2PREF(1,1,1,1,NI),D,D1,D2)
C *************************************************************
           DO 50 I=1,3
               TL(I)= 0.D0
               DO 60 M=1,NBNE
                   TL(I)=  TL(I) + T(I,M)*L(M,NI)*DET*PI(NI)
60             CONTINUE
50         CONTINUE
C ******************************************************
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
          IG00=2+NBP
          DO 70 NG=1,NBNE
C         BOUCLES SUR LES NOEUDS
          N= NG
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
          XCOTE=COTE(2)
C         ---------------
C         POUR V*(IA,N)=1
C         ---------------
          DO 80 IA=1,2
              SG(IA,NG) = SG(IA,NG) + TL(IA)*PHI(N,NI)
80        CONTINUE
C         ---------------
C         POUR W*(IP,N)=1
C         ---------------
          DO 90 IP=1,NBPN(N)
              SG(2+IP,NG) = SG(2+IP,NG) + TL(3)*PREF(N,IP,NI)
90        CONTINUE
          DO 100 IL=1,2
              DO 110 IG=1,2
                  DO 120 IP=1,NBPN(N)
                      SG(2+IP,NG)= SG(2+IP,NG) + TL(IL)*
     &                            (XCOTE**2*B(IL,1,NC,IG)
     &                            +XCOTE**3*B(IL,2,NC,IG))*D1(IG,N,IP)
120               CONTINUE
110           CONTINUE
C             --------------------
C             POUR PSI*(IG,MC,N)=1
C             --------------------
              SG(IG00+IL,NG)= SG(IG00+IL,NG)
     &                               + XCOTE*TL(IL)*PHI(N,NI)
              DO 130 IG=1,2
                  DO 140 MC=1,NBC
                      IC= IG00+IG
                      SG(IC,NG)= SG(IC,NG) + TL(IL)*
     &                          (XCOTE**2*C(IL,1,NC,IG,MC)
     &                          +XCOTE**3*C(IL,2,NC,IG,MC))*PHI(N,NI)
140               CONTINUE
130           CONTINUE
100       CONTINUE
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
70        CONTINUE
C         FIN DE LA BOUCLE SUR LES NOEUDS
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
40      CONTINUE
        DO 150 I=1,NBNE
          DO 160 J=1,NDL
            II=(I-1)*NDL+J
            BE(INDSM,II)= SG(J,I)
160       CONTINUE
150     CONTINUE
10    CONTINUE
      END
