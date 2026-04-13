      SUBROUTINE MODMAI(M,NF1,NI1,NF2,NI2,LNNF,NNF,LNDSD,NNDSD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRANSFORMATION DES NUMEROS ( REFERENCE OU SD ) D'UNE S.D. MAIL
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M           : LE SUPER TABLEAU
C  NF1,NI1     : FICHIER ET NIVEAU DE LA S.D.E. MAIL
C  NF2,NI2     : FICHIER ET NIVEAU DE LA S.D.S. MAIL
C  LNNF         : NBRE DE NUMEROS DE FRONTIERE A CHANGER
C  NNF(2*LNNF)  : ANCIEN-NOUVEAU NUMERO DES FRONTIERES
C  LNDSD        : NBRE DE NUMEROS DE SOUS-DOMAINES A CHANGER
C  NNDSD(2*LNDSD)  : ANCIEN-NOUVEAU NUMERO DES SOUS-DOMAINES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : F.PISTRE     INRIA NOVEMBRE 1982
C  ...................................................................
      DIMENSION M(*),NNF(*),NNDSD(*),NZMAIL(67)
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      COMMON /UNITES/ LEC,IMP,UUUU(30)
 1000 FORMAT (1X,78('&')/' MODULE MODMAI : ',20A4/,1X,78('&'))
 2000 FORMAT (1X,78('&')/' FIN DU MODULE MODMAI',/,1X,78('&'))
      IF (IMPRE.GT.0) WRITE(IMP,1000) NTITRE
C
      CALL SDREST(M,'MAIL',NF1,NI1,NZMAIL,67,NCMA1,ICMA1)
C
C    EN VUE DE LA SAUVEGARDE
C    -----------------------
      IF (NI2.EQ.NI1) GO TO 1
         CALL TUERSD(M,'MAIL',NI2,1)
         CALL COPISD(M,'MAIL',21,NI1,NCMA1,ICMA1,NI2,NCMA2,ICMA2)
         CALL INICSD(M,'MAIL',NI2,NZMAIL,67,NCMA2,ICMA2)
      GO TO 2
    1 CONTINUE
         NCMA2 = NCMA1
         ICMA2 = ICMA1
    2 CONTINUE
C
C     MODIFIER LES TABLEAUX MAI2 , MAI3 ET MAIL
C     -----------------------------------------
      IA2OLD = M(ICMA1 + 8 )
      IA3OLD = M(ICMA1 + 11 )
      IACOLD = M(ICMA1 + 38 )
      IALOLD = M(ICMA1 + 65 )
      NO2NEW = M(ICMA2 + 7 )
      NO3NEW = M(ICMA2 + 10 )
      NOLNEW = M(ICMA2 + 64 )
      IA2NEW = M(ICMA2 + 8 )
      IA3NEW = M(ICMA2 + 11 )
      IALNEW = M(ICMA2 + 65 )
      CALL NOUMAI(M,M(IA2OLD),M(IA3OLD),M(IACOLD),M(IALOLD),
     +            LNNF,NNF,LNDSD,NNDSD,
     +            NO2NEW,IA2NEW,LO2NEW,NO3NEW,IA3NEW,LO3NEW,
     +            NOLNEW,IALNEW,LOLNEW)
      M(ICMA2 + 8 ) = IA2NEW
      M(ICMA2 + 9 ) = LO2NEW
      M(ICMA2 + 11 ) = IA3NEW
      M(ICMA2 + 12 ) = LO3NEW
      M(ICMA2 + 65 ) = IALNEW
      M(ICMA2 + 66 ) = LOLNEW
      CALL TRTATA(M(ICMA2),NZMAIL,67)
C
C    SAUVEGARDE DE LA S.D.S
C    ----------------------
      CALL SDSAUV(M,'MAIL',NF2,NI2,NZMAIL,67,NCMA2,ICMA2,NMNOP)
      IF (IMPRE .GT. 0) WRITE(IMP,2000)
      END
