       SUBROUTINE ECMUA5 (M,NFMUA)
C ****************************************************************
C
C                    ECMUA5
C                    ======
C
C ****************************************************************
C
C     LE SOUS-PROGRAMME ECMUA5 ECRIT LE TABLEAU MUA5 DE LA SD MUA
C     CONTENU ENTIEREMENT EN MC A L ADRESSE IAMUA5, SUR LA MS EN
C     ACCES DIRECT PAGINEE. EN GENERAL, LE TAB. MUA5 EN MS S ETEND
C     SUR PLUSIEURS PAGES.
C
C ****************************************************************
C     Y. DEPEURSINGE , EPFL , AVRIL 80 .
C ................................................................
C
      DIMENSION M(*)
      COMMON /ALMUA/ NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                     NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                     NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
C
      IF (NFMUA.EQ.0)  RETURN
      CALL OUVDIR (-NFMUA,NBPAGE,LPAGE,IPLEC,0,M)
      IALOPT = 0
      CALL READRE(1,':LOP',IALOPT,LPAGE,M,ICODE)
      NBLOC=M(IAMUA2+1)
      NTMUA=M(IAMUA0+31)
      NBL04=4
      IF (NTMUA.GT.0)       NBL04=NBL04+1+NTMUA
C
      DO 1 K=1,NBLOC
         JMIN=M(IAMUA3+K-1)
         JMAX=M(IAMUA3+K)
         IAR=M(IAMUA4+JMIN)
         LB=M(IAMUA4+JMAX)-IAR
         CALL ECPDIR (-NFMUA,NBL04+K,M(IAMUA5+IAR),LB,LPAGE,M(IALOPT))
    1 CONTINUE
C
      CALL TUER(':LOP',M)
C
      RETURN
C     FIN DE ECMUA5.
      END
