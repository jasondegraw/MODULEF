      SUBROUTINE LEMUA5 (M,NFMUA)
C ****************************************************************
C
C                    LEMUA5
C                    ======
C
C ****************************************************************
C
C     LE SOUS-PROGRAMME LEMUA5 LIT LE TABLEAU MUA5 DE LA SD MUA
C     EN ACCES DIRECT ET LE MET ENTIEREMENT EN MC DANS LE TABLEAU
C     NMUA5 D ADRESSE IAMUA5 DANS M.
C
C ****************************************************************
C     Y. DEPEURSINGE , EFPL , AVRIL 80 .
C ................................................................
C
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZMUA(19)
      COMMON /ALMUA/ NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                     NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                     NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      EQUIVALENCE (NZMUA(1),NEMUA)
C
      IF (NFMUA.EQ.0)  RETURN
      NTDL=M(IAMUA2+10)
      LMUA5=M(IAMUA4+NTDL)
      IAMUA5=0
      CALL READRE (2,CHAR4(NMUA5),IAMUA5,LMUA5,M,NSORTI)
      IACSD=0
      CALL SAUCSD (M,'MUA ',M(IAMUA0+29),NZMUA,19,NCSD,IACSD)
      CALL OUVDIR (-NFMUA,NBPAGE,LPAGE,IPLEC,0,M)
      NBLOC=M(IAMUA2+1)
      NBL04=IPLEC-NBLOC
C
      DO 1 K=1,NBLOC
      JMIN=M(IAMUA3+K-1)
      JMAX=M(IAMUA3+K)
      IAR=M(IAMUA4+JMIN)
      LB=M(IAMUA4+JMAX)-IAR
    1 CALL LEPDIR (-NFMUA,NBL04+K,M(IAMUA5+IAR),LB)
C
      RETURN
C     FIN DE LEMUA5.
      END
