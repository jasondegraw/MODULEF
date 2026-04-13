      SUBROUTINE CLIMIT(NTY,NCART,IBDC3,BDC4,DBDC4,jlog,
     &            didir,didid,NTDL,
     &            B4,DB4,MUA4,LMUA5,AMUA5,DMUA5,VTG,ND)
C .....................................................................
C BUT : PRISE EN COMPTE DES C.L SUR LA MATRICE ET SECOND MEMBRE
C ---   PENALISATION DU COEFF DIAGONAL
C .....................................................................
C PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C .....................................................................
      DOUBLE PRECISION DB4,DMUA5,DBDC4,didid
      DIMENSION IBDC3(3,NCART),BDC4(NCART),DBDC4(NCART),B4(NTDL),
     &          DB4(NTDL),MUA4(0:NTDL),AMUA5(LMUA5),DMUA5(LMUA5),
     &          jlog(ncart),didir(ncart),didid(ncart)
C
C
      DO 1 J = 1,NCART
C     --- NUMERO DU NOEUD      IBDC3(2,J)
C     --- NUMERO DE L'INCONNUE IBDC3(3,J)
         NONEU =   IBDC3(2,J)
         NINC  =   IBDC3(3,J)
         NUDL  =   ND*(NONEU-1)+NINC
         jlog(j) = nudl
         IF (NTY .EQ. 2 ) THEN
            B4(NUDL)          = BDC4(J)
            AMUA5(MUA4(NUDL)) = VTG* AMUA5(MUA4(NUDL))
            didir(j) = amua5(mua4(nudl))
         ELSE
            DB4(NUDL)          = DBDC4(J)
            DMUA5(MUA4(NUDL))  = VTG* DMUA5(MUA4(NUDL))
            didid(j) = dmua5(mua4(nudl))
         END IF
    1 CONTINUE
C
      END
          
