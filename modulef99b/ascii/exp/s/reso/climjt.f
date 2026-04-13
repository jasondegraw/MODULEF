      SUBROUTINE CLIMJT(NTY,NCART,IBDC3,BDC4,DBDC4,NTDL,
     &           NDL,MUA4,LMUA5,AMUA5,DMUA5,VTG,ND)
C .....................................................................
C BUT : PRISE EN COMPTE DES C.L SUR LA MATRICE ET SECOND MEMBRE
C ---   PENALISATION DU COEFF DIAGONAL
C .....................................................................
      DOUBLE PRECISION DMUA5,DBDC4
      DIMENSION IBDC3(3,NCART),BDC4(NCART),DBDC4(NCART),
     &          MUA4(0:NTDL),AMUA5(LMUA5),DMUA5(LMUA5),
     &          NDL(*)
C
      DO 1 J = 1,NCART
C     --- NUMERO DU NOEUD      IBDC3(2,J)
C     --- NUMERO DE L'INCONNUE IBDC3(3,J)
         NONEU =   IBDC3(2,J)
         NINC  =   IBDC3(3,J)
         NUDL  =   NDL(NONEU)+NINC
         IF (NTY .EQ. 2 ) THEN
            AMUA5(MUA4(NUDL)) = VTG
         ELSE
            DMUA5(MUA4(NUDL))  = VTG
         END IF
    1 CONTINUE
C
      END
