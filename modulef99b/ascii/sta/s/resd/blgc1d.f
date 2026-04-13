      SUBROUTINE BLGC1D(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,V,NIVO,VTG,
     +                  NTDL,NCODSA,MAT4,MAT5,DMAT6,NDSM,B)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  BLOCAGE DES D.L. SUR  DMAT6 MATRICE OU SEULS LES NON ZERO SONT
C  ---   STOCKES . B EST UTILISE SEULEMENT SI NIVO EST NON NUL
C         A MATRICE SYMETRIQUE,DIAGONALE OU NON SYMETRIQUE
C         VERSION DOUBLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : ( VOIR BLGC1R  BIBLIOTHEQUE RESR )
C  ----------
C  NIVO   : 0 = > CONDITIONS AUX LIMITES SUR A SEULEMENT
C              BLOCAGE  A(I,I) = VTG  ET  A(I,J) = A(J,I) = 0.
C          #0 = > CONDITIONS AUX LIMITES SUR A ET B
C              BLOCAGE B(I) = VTG*V ET  B(J) = B(J)-A(J,I)*V POUR I FIXE
C              BLOCAGE  A(I,I) = VTG ET  A(I,J) = A(J,I) = 0.
C  ATTENTION : LA FONCTION LRNDL1 ADU ETRE EXECUTEE AU MOINS UNE FOIS AV
C  ----------  L'ENTREE DANS CETTE SUBROUTINE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: A.PERRONNET P.JOLY LAN189 ET INRIA PARIS   DECEMBRE 1979
C  ...................................................................
      DOUBLE PRECISION  V,DMAT6,B,X
      DIMENSION MAT4(*),MAT5(*),DMAT6(*),B(NDSM,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NZW(29),IMPRE,IFILL(3)
C
      X = VTG * V
      IF ( NCODSA .EQ. 0 ) THEN
C     ------   MATRICE DIAGONALE   ------
         DO 101 I=NOEUD1,NOEUD2,NOEUD3
            NO = NDL(I)
            DO 102 IL=ND1,ND2,ND3
               NODL = NO + IL
               DMAT6(NODL) = VTG
               IF(NIVO.EQ.0) GOTO 102
               DO 103 K=1,NDSM
                  B(K,NODL) = X
  103          CONTINUE
  102       CONTINUE
  101    CONTINUE
      ELSE IF ( NCODSA .EQ. 1 ) THEN
C     ------   MATRICE SYMETRIQUE  ------
         DO 1 N=NOEUD1,NOEUD2,NOEUD3
            NO = NDL(N)
            DO 2 IL=ND1,ND2,ND3
               NODL = NO + IL
               K1   = MAT4(NODL) + 1
               KK2  = MAT4(NODL  + 1)
               K2   = KK2 - 1
               IF(K1.GT.K2) GOTO 13
               DO 3 K=K1,K2
                  IF(NIVO.EQ.0) GOTO 10
C                 ---   CONTRIBUTION DE V AUX SECONDS MEMBRES   ---
                     DO 9 L=1,NDSM
                        B(L,MAT5(K)) = B(L,MAT5(K)) - DMAT6(K) * V
    9                CONTINUE
C                    ---   MISE A ZERO DE A(NODL,J) J=1,...,NODL   ---
   10                DMAT6(K) = 0.D0
    3         CONTINUE
C             ---   MISE A ZERO DE A(J,NODL) J=NODL+1,...,NTDL   ---
   13         I1 = MIN(NODL+1,NTDL)
              DO 4 I=I1,NTDL
                 K1 = MAT4(I) + 1
                 K2 = MAT4(I  + 1)
                 DO 5 K=K1,K2
                    IF(MAT5(K)-NODL) 5,6,4
    6                 IF(NIVO.EQ.0) GOTO 7
                         DO 8 L=1,NDSM
                            B(L,I) = B(L,I) - DMAT6(K) * V
    8                    CONTINUE
    7                    DMAT6(K) = 0.D0
                         GOTO 4
    5            CONTINUE
    4         CONTINUE
C             ---   LE COEFFICIENT DIAGONAL   ---
   14         IF(NIVO.EQ.0) GOTO 12
                 DO 11 L=1,NDSM
                    B(L,NODL) = X
   11            CONTINUE
   12            DMAT6(KK2) = VTG
    2         CONTINUE
    1      CONTINUE
      ELSE
C        ------   MATRICE NON SYMETRIQUE   ------
         DO 21 N=NOEUD1,NOEUD2,NOEUD3
            NO = NDL(N)
            DO 22 IL=ND1,ND2,ND3
                NODL = NO + IL
                K1   = MAT4(NODL) + 1
                KK2  = MAT4(NODL  + 1)
                K2   = KK2 - 1
                IF(K1.GT.K2) GOTO 24
C                  ---   MISE A ZERO DE A(NODL,J) J=1,...,NTDL   ---
                    DO 23 K=K1,K2
   23               DMAT6(K) = 0.D0
C
   24               IF(NIVO.EQ.0) GOTO 26
C                      ---   LE SECOND MEMBRE   ---
                      DO 25 L=1,NDSM
                         B(L,NODL) = X
   25                 CONTINUE
C                     ---   LE COEFFICIENT DIAGONAL   ---
   26                 DMAT6(KK2) = VTG
   22       CONTINUE
   21    CONTINUE
      END IF
   15 IF(IMPRE.GE.9) WRITE (IMPRIM,50) NOEUD1,NOEUD2,NOEUD3,
     +                        ND1,ND2,ND3,V
C
C  50 FORMAT(/' SP BLGC1D : NODE',I6,' TO',I6,' BY STEPS OF',I3,        #GB
C    +' D.O.F.',I3,' TO',I3,' BY STEPS OF',I3,/'   ARE FIXED TO : ',    #GB
C    + E14.6)                                                           #GB
C
   50 FORMAT(/' SP BLGC1D : DU NOEUD',I6,' A',I6,' PAR PAS DE',I3,      #F
     +' LES DL',I3,' A',I3,' PAR PAS DE',I3,/'   SONT FIXES A : ',E14.6)#F
C
      END
