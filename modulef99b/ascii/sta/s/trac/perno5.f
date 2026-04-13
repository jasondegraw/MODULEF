      SUBROUTINE PERNO5(CSEF,C2EF,NE2D)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CHANGER NCGE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  CSEF   : TABLEAU DECRIVANT LES ELEMENTS FINIS DU MAILLAGE
C  NE2D   : NOMBRE D'ELEMENTS DU MAILLAGE 2D
C  ...................................................................
      INTEGER CSEF(*),C2EF(*)
C
      IA = 0
      DO 2 I = 1 , NE2D
C          NCGE = CSEF( IA + 1 )    OPTIMISEUR
          IACGE = IA + 1
          NMAE = CSEF( IA + 2 )
C          NSD  = CSEF( IA + 3 )   OPTIMISEUR
          NNO  = CSEF( IA + 4 )
          IA  = IA + 4
          IA  = IA + NNO + NMAE
          LONG = IA - IACGE + 1
          CALL TRTATA(CSEF(IACGE),C2EF(IACGE),LONG)
          C2EF(IACGE) = NNO
    2 CONTINUE
      END
