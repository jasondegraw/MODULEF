      SUBROUTINE EFHMT(NBC,COTE,E,E3,B,C,
     &                 P,H,F,FF,FH,HH,MM,MT,TT,
     &                 E1,EF,EH,EFF,EFH,EHH,E3MM,E3MT,E3TT)
C
C***********************************************************************
C     LABORATOIRE DE PRODUCTIQUE                  TEL 97.05.94.11      *
C     CENTRE DE GENIE INDUSTRIEL                                       *
C     56520        GUIDEL-PLAGES                                       *
C***********************************************************************
C                                                                      *
C     TITRE:  EFHMT                                                    *
C                                                                      *
C     DATE:   17/10/89                                                 *
C                                                                      *
C     AUTEUR: J-P HILY                                                 *
C                                                                      *
C     BUT:    CALCULE LES PRODUITS COMPOSES DES TENSEURS E,F,H,M,T     *
C             SOMMES SUR L'ENSEMBLE DES COUCHES                        *
C                                                                      *
C     MODIFICATIONS:                                                   *
C     ____________________________________________________________     *
C     ! DATE  !  AUTEUR   !   BUT                                !     *
C     ------------------------------------------------------------     *
C     !       !           !                                      !     *
C     !       !           !                                      !     *
C                                                                      *
C     DERNIERE MISE A JOUR:   <900322.1926>                            *
C                                                                      *
C***********************************************************************
C ---------------- DECLARATIONS DES VARIABLES -------------------------

C     '''''''''''''''''''''''''''''''''''''' PARAMETRES D'ENTREE '''''''
      INTEGER     NBC
      DOUBLE PRECISION      COTE(2),E(2,2,2,2,1),E3(2,2,1)
      DOUBLE PRECISION      B(2,2,1,2),C(2,2,1,2,1)
C     '''''''''''''''''''''''''''''''''''''' PARAMETRES DE SORTIE ''''''
      DOUBLE PRECISION      P(7,1),
     &            F(2,2,1),H(2,2,1,1),
     &            HH(2,2,1,1,2,2,1),FH(2,2,1,2,2,1),
     &            FF(2,2,1,2,2),MM(2,2,1,1,2,2,1),
     &            MT(2,2,1,1,2,2),TT(2,2,1,2,2)
      DOUBLE PRECISION      E1(2,2,2,2),EF(2,2,2,2),EH(2,2,2,2,1),
     &            EFF(2,2,2,2),EFH(2,2,2,2,1),EHH(2,2,2,1,2,1),
     &            E3MM(2,1,2,1),E3MT(2,1,2),E3TT(2,2)
C     ''''''''''''''''''''''''''''''''''''' VARIABLES INTERNES '''''''''
      INTEGER     I
      INTEGER     NC,MC,LC
      INTEGER     IA,IB,IR,IO,IG,IL
      INTEGER     ICV
C ---------------- EXECUTION -------------------------------------------
      ICV= 0
      DO 10 NC=1,NBC
          DO 20 I=1,7
              P(I,NC)= (COTE(NC+1)**I - COTE(NC)**I) / I
20        CONTINUE
10    CONTINUE
      CALL DINVEC(F,4*NBC)
      CALL DINVEC(H,4*NBC**2)
      CALL DINVEC(HH,16*NBC**3)
      CALL DINVEC(FH,16*NBC**2)
      CALL DINVEC(FF,16*NBC)
      CALL DINVEC(MM,16*NBC**3)
      CALL DINVEC(MT,16*NBC**2)
      CALL DINVEC(TT,16*NBC)
      DO 30 NC=1,NBC
          DO 40 IA=1,2
              H(IA,IA,NC,NC)= P(2,NC)
              DO 50 IL=1,2
                  DO 60 MC=1,NBC
                      H(IA,IL,NC,MC)= H(IA,IL,NC,MC)
     &                              + P(3,NC)*C(IA,1,NC,IL,MC)
     &                              + P(4,NC)*C(IA,2,NC,IL,MC)
60                CONTINUE
                  F(IA,IL,NC)= F(IA,IL,NC) + P(3,NC)*B(IA,1,NC,IL)
     &                                     + P(4,NC)*B(IA,2,NC,IL)
50            CONTINUE
              DO 70 IR=1,2
                  HH(IR,IR,NC,NC,IA,IA,NC)= P(3,NC)
                  DO 80 IG=1,2
                      DO 90  MC=1,NBC
                          HH(IR,IG,NC,MC,IA,IA,NC)=
     &                                          HH(IR,IG,NC,MC,IA,IA,NC)
     &                                        + P(4,NC)*C(IR,1,NC,IG,MC)
     &                                        + P(5,NC)*C(IR,2,NC,IG,MC)
90                    CONTINUE
80                CONTINUE
                  DO 100 IL=1,2
                      DO 110 LC=1,NBC
                          HH(IR,IR,NC,NC,IA,IL,LC)=
     &                                          HH(IR,IR,NC,NC,IA,IL,LC)
     &                                        + P(4,NC)*C(IA,1,NC,IL,LC)
     &                                        + P(5,NC)*C(IA,2,NC,IL,LC)
                          DO 120 IG=1,2
                              DO 130 MC=1,NBC
                                  HH(IR,IG,NC,MC,IA,IL,LC)=
     &                       HH(IR,IG,NC,MC,IA,IL,LC)
     &                     + P(5,NC)*C(IR,1,NC,IG,MC)*C(IA,1,NC,IL,LC)
     &                     + P(6,NC)*(C(IR,1,NC,IG,MC)*C(IA,2,NC,IL,LC)
     &                               +C(IR,2,NC,IG,MC)*C(IA,1,NC,IL,LC))
     &                     + P(7,NC)*C(IR,2,NC,IG,MC)*C(IA,2,NC,IL,LC)
130                           CONTINUE
120                       CONTINUE
110                   CONTINUE
                      FH(IA,IL,NC,IR,IR,NC)= P(4,NC)*B(IA,1,NC,IL)
     &                                     + P(5,NC)*B(IA,2,NC,IL)
                      DO 140 IG=1,2
                          DO 150 MC=1,NBC
                              FH(IA,IL,NC,IR,IG,MC)=
     &                          FH(IA,IL,NC,IR,IG,MC)
     &                        + P(5,NC)*C(IR,1,NC,IG,MC)*B(IA,1,NC,IL)
     &                        + P(6,NC)*(C(IR,1,NC,IG,MC)*B(IA,2,NC,IL)
     &                                  +C(IR,2,NC,IG,MC)*B(IA,1,NC,IL))
     &                        + P(7,NC)*C(IR,2,NC,IG,MC)*B(IA,2,NC,IL)
150                       CONTINUE
                          FF(IR,IG,NC,IA,IL)= FF(IR,IG,NC,IA,IL)
     &                           + P(5,NC)*B(IR,1,NC,IG)*B(IA,1,NC,IL)
     &                           + P(6,NC)*(B(IR,1,NC,IG)*B(IA,2,NC,IL)
     &                                     +B(IR,2,NC,IG)*B(IA,1,NC,IL))
     &                           + P(7,NC)*B(IR,2,NC,IG)*B(IA,2,NC,IL)
140                   CONTINUE
100               CONTINUE
70            CONTINUE
              DO 160 IG=1,2
                  MM(IA,IA,NC,NC,IG,IG,NC)= P(1,NC)
                  DO 170 IL=1,2
                      DO 180 LC=1,NBC
                          MM(IA,IA,NC,NC,IG,IL,LC)=
     &                                     MM(IA,IA,NC,NC,IG,IL,LC)
     &                                   + 2.D0*P(2,NC)*C(IG,1,NC,IL,LC)
     &                                   + 3.D0*P(3,NC)*C(IG,2,NC,IL,LC)
180                   CONTINUE
170               CONTINUE
                  DO 190 IR=1,2
                      DO 200 MC=1,NBC
                          MM(IA,IR,NC,MC,IG,IG,NC)=
     &                                     MM(IA,IR,NC,MC,IG,IG,NC)
     &                                   + 2.D0*P(2,NC)*C(IA,1,NC,IR,MC)
     &                                   + 3.D0*P(3,NC)*C(IA,2,NC,IR,MC)
                          DO 210 IL=1,2
                              DO 220 LC=1,NBC
                                  MM(IA,IR,NC,MC,IG,IL,LC)=
     &                  MM(IA,IR,NC,MC,IG,IL,LC)
     &                + 4.D0*P(3,NC)*C(IG,1,NC,IL,LC)*C(IA,1,NC,IR,MC)
     &                + 6.D0*P(4,NC)*(C(IG,2,NC,IL,LC)*C(IA,1,NC,IR,MC)
     &                               +C(IG,1,NC,IL,LC)*C(IA,2,NC,IR,MC))
     &                + 9.D0*P(5,NC)*C(IG,2,NC,IL,LC)*C(IA,2,NC,IR,MC)
220                           CONTINUE
210                       CONTINUE
200                   CONTINUE
190               CONTINUE
                  MT(IA,IA,NC,NC,IG,IG)= P(1,NC)
                  DO 230 IL=1,2
                      MT(IA,IA,NC,NC,IG,IL)= MT(IA,IA,NC,NC,IG,IL)
     &                                     + 2.D0*P(2,NC)*B(IG,1,NC,IL)
     &                                     + 3.D0*P(3,NC)*B(IG,2,NC,IL)
230               CONTINUE
                  DO 240 IR=1,2
                      DO 250 MC=1,NBC
                          MT(IA,IR,NC,MC,IG,IG)= MT(IA,IR,NC,MC,IG,IG)
     &                                   + 2.D0*P(2,NC)*C(IA,1,NC,IR,MC)
     &                                   + 3.D0*P(3,NC)*C(IA,2,NC,IR,MC)
                          DO 260 IL=1,2
                              MT(IA,IR,NC,MC,IG,IL)=
     &                     MT(IA,IR,NC,MC,IG,IL)
     &                   + 4.D0*P(3,NC)*B(IG,1,NC,IL)*C(IA,1,NC,IR,MC)
     &                   + 6.D0*P(4,NC)*(B(IG,2,NC,IL)*C(IA,1,NC,IR,MC)
     &                                  +B(IG,1,NC,IL)*C(IA,2,NC,IR,MC))
     &                   + 9.D0*P(5,NC)*B(IG,2,NC,IL)*C(IA,2,NC,IR,MC)
260                       CONTINUE
250                   CONTINUE
240               CONTINUE
                  TT(IA,IA,NC,IG,IG)= P(1,NC)
                  DO 270 IL=1,2
                      TT(IA,IA,NC,IG,IL)= TT(IA,IA,NC,IG,IL)
     &                                  + 2.D0*P(2,NC)*B(IG,1,NC,IL)
     &                                  + 3.D0*P(3,NC)*B(IG,2,NC,IL)
270               CONTINUE
                  DO 280 IR=1,2
                      TT(IA,IR,NC,IG,IG)= TT(IA,IR,NC,IG,IG)
     &                                  + 2.D0*P(2,NC)*B(IA,1,NC,IR)
     &                                  + 3.D0*P(3,NC)*B(IA,2,NC,IR)
                      DO 290 IL=1,2
                          TT(IA,IR,NC,IG,IL)= TT(IA,IR,NC,IG,IL)
     &                   + 4.D0*P(3,NC)*B(IA,1,NC,IR)*B(IG,1,NC,IL)
     &                   + 6.D0*P(4,NC)*(B(IA,1,NC,IR)*B(IG,2,NC,IL)
     &                                  +B(IG,1,NC,IL)*B(IA,2,NC,IR))
     &                   + 9.D0*P(5,NC)*B(IA,2,NC,IR)*B(IG,2,NC,IL)
290                   CONTINUE
280               CONTINUE
160            CONTINUE
40        CONTINUE
30    CONTINUE
C     -----------------------
C     CHANGEMENT DE VARIABLES
C     -----------------------
      IF (ICV.EQ.1) THEN
          DO 300 NC=1,NBC
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
          DO 310 IA=1,2
          DO 320 IL=1,2
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
              F(IA,IL,NC)= F(IA,IL,NC)
              DO 330 LC=1,NBC
                  F(IA,IL,NC)= F(IA,IL,NC) - H(IA,IL,NC,LC)
330           CONTINUE
C             '''''''''''''''''''''''''''''''''''''''''''''''''''''''''
              DO 340 IR=1,2
              DO 350 IG=1,2
C             '''''''''''''''''''''''''''''''''''''''''''''''''''''''''
                  FF(IR,IG,NC,IA,IL)= FF(IR,IG,NC,IA,IL)
                  DO 360 LC=1,NBC
                      FF(IR,IG,NC,IA,IL)= FF(IR,IG,NC,IA,IL)
     &                                  - FH(IR,IG,NC,IA,IL,LC)
                      DO 370 MC=1,NBC
                          FF(IR,IG,NC,IA,IL)= FF(IR,IG,NC,IA,IL)
     &                                      + HH(IR,IG,NC,MC,IA,IL,LC)
370                   CONTINUE
360               CONTINUE
                  DO 380 MC=1,NBC
                      FF(IR,IG,NC,IA,IL)= FF(IR,IG,NC,IA,IL)
     &                                  - FH(IA,IL,NC,IR,IG,MC)
380               CONTINUE
                  TT(IA,IR,NC,IG,IL)= TT(IA,IR,NC,IG,IL)
                  DO 390 LC=1,NBC
                      TT(IA,IR,NC,IG,IL)= TT(IA,IR,NC,IG,IL)
     &                                  - MT(IG,IL,NC,LC,IA,IR)
                      DO 400 MC=1,NBC
                          TT(IA,IR,NC,IG,IL)= TT(IA,IR,NC,IG,IL)
     &                                      + MM(IA,IR,NC,MC,IG,IL,LC)
400                   CONTINUE
390               CONTINUE
                  DO 410 MC=1,NBC
                      TT(IA,IR,NC,IG,IL)= TT(IA,IR,NC,IG,IL)
     &                                  - MT(IA,IR,NC,MC,IG,IL)
410               CONTINUE
C             ''''''''''''''''''''''''''''''''''''''''''''''''''''''''
350           CONTINUE
340           CONTINUE
C             ''''''''''''''''''''''''''''''''''''''''''''''''''''''''
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
320       CONTINUE
310       CONTINUE
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
          DO 420 IA=1,2
          DO 430 IL=1,2
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
C             ''''''''''''''''''''''''''''''''''''''''''''''''''''''''
              DO 440 IR=1,2
              DO 450 IG=1,2
C             ''''''''''''''''''''''''''''''''''''''''''''''''''''''''
                  DO 460 MC=1,NBC
                      FH(IA,IL,NC,IR,IG,MC)= FH(IA,IL,NC,IR,IG,MC)
                      DO 470 LC=1,NBC
                          FH(IA,IL,NC,IR,IG,MC)= FH(IA,IL,NC,IR,IG,MC)
     &                                        - HH(IA,IG,NC,MC,IA,IL,LC)
470                   CONTINUE
                      MT(IA,IR,NC,MC,IG,IL)= MT(IA,IR,NC,MC,IG,IL)
                      DO 480 LC=1,NBC
                          MT(IA,IR,NC,MC,IG,IL)= MT(IA,IR,NC,MC,IG,IL)
     &                                        - MM(IA,IR,NC,MC,IG,IL,LC)
480                   CONTINUE
460               CONTINUE
C             '''''''''''''''''''''''''''''''''''''''''''''''''''''''''
450           CONTINUE
440           CONTINUE
C             '''''''''''''''''''''''''''''''''''''''''''''''''''''''''
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
430       CONTINUE
420       CONTINUE
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
300       CONTINUE
      END IF
      CALL DINVEC(E1,16)
      CALL DINVEC(EF,16)
      CALL DINVEC(EH,16*NBC)
      CALL DINVEC(EFF,16)
      CALL DINVEC(EFH,16*NBC)
      CALL DINVEC(EHH,16*NBC**2)
      CALL DINVEC(E3TT,4)
      CALL DINVEC(E3MT,4*NBC)
      CALL DINVEC(E3MM,4*NBC**2)
      DO 490 NC=1,NBC
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
          DO 500 IA=1,2
          DO 510 IB=1,2
C         BOUCLES EN ALPHA,BETA,RO,OMEGA
          DO 520 IR=1,2
          DO 530 IO=1,2
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
              E1(IA,IB,IR,IO)= E1(IA,IB,IR,IO)
     &                       + E(IA,IB,IR,IO,NC)*P(1,NC)
              DO 540 IG=1,2
                  EF(IA,IB,IO,IG)= EF(IA,IB,IO,IG)
     &                           + E(IA,IB,IR,IO,NC)*F(IR,IG,NC)
                  DO 550 MC=1,NBC
                      EH(IA,IB,IO,IG,MC)= EH(IA,IB,IO,IG,MC)
     &                                + E(IA,IB,IR,IO,NC)*H(IR,IG,NC,MC)
550               CONTINUE
                  DO 560 IL=1,2
                      EFF(IB,IO,IG,IL)= EFF(IB,IO,IG,IL)
     &                            + E(IA,IB,IR,IO,NC)*FF(IR,IG,NC,IA,IL)
                      DO 570 MC=1,NBC
                          EFH(IB,IO,IL,IG,MC)= EFH(IB,IO,IL,IG,MC)
     &                         + E(IA,IB,IR,IO,NC)*FH(IA,IL,NC,IR,IG,MC)
                          DO 580 LC=1,NBC
                              EHH(IB,IO,IG,MC,IL,LC)=
     &                        EHH(IB,IO,IG,MC,IL,LC)
     &                      + E(IA,IB,IR,IO,NC)*HH(IR,IG,NC,MC,IA,IL,LC)
580                       CONTINUE
570                   CONTINUE
560               CONTINUE
540           CONTINUE
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
530       CONTINUE
520       CONTINUE
510       CONTINUE
500       CONTINUE
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
          DO 590 IA=1,2
          DO 600 IG=1,2
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
              DO 610 IR=1,2
                  DO 620 IL=1,2
                      E3TT(IR,IL)= E3TT(IR,IL)
     &                           + E3(IA,IG,NC)*TT(IA,IR,NC,IG,IL)
                      DO 630 MC=1,NBC
                          E3MT(IR,MC,IL)= E3MT(IR,MC,IL)
     &                              + E3(IA,IG,NC)*MT(IA,IR,NC,MC,IG,IL)
                          DO 640 LC=1,NBC
                              E3MM(IR,MC,IL,LC)= E3MM(IR,MC,IL,LC)
     &                           + E3(IA,IG,NC)*MM(IA,IR,NC,MC,IG,IL,LC)
640                       CONTINUE
630                   CONTINUE
620               CONTINUE
610           CONTINUE
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
600       CONTINUE
590       CONTINUE
C         ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
490   CONTINUE
      RETURN
      END
