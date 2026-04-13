      SUBROUTINE NOQ2Q1(M,NFNOP1,NINOP1,NFNOP2,NINOP2)
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSFORMATION GEOMETRIQUE D'UNE S.D. NOPO Q2 EN UNE S.D NOPO
C ---   Q1
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PARAMETRES D'ENTREE :
C    ---------------------
C   M                 : SUPER TABLEAU M
C   NFNOP1,NINOP1     : NUMERO ET NIVEAU DE LA S.D.E NOPO
C   NFNOP2,NINOP2     : NUMERO ET NIVEAU DE LA S.D.S. NOPO  
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
C   PROGRAMMEUR : N. DEBIT  PARIS 6   1992.
C   ..................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZNOPO(19)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      EQUIVALENCE (NENOPO,NZNOPO(1))
 1000 FORMAT (1X,78('&')/' MODULE NOQ2Q1 : ',20A4/,1X,78('&'))
 1001 FORMAT (' %% ERREUR NOQ2Q1 : LE NIVEAU DE LA S.D.E. NOPO'
     +       ,'DOIT ETRE DIFFERENT DE CELUI DE LA S.D.S.')
 2000 FORMAT (1X,78('&')/' FIN DU MODULE NOQ2Q1',/,1X,78('&'))
C
      IMPRE = IINFO('BAVARD')
      IMP   = IINFO('IMPRIMANTE')
      IF (IMPRE.GT.0) WRITE(IMP,1000) NTITRE
C
      CALL SDREST(M,'NOPO',NFNOP1,NINOP1,NZNOPO,19,NCNOP1,ICNOP1)
C
C    EN VUE DE LA SAUVEGARDE
C    -----------------------
      IF (NINOP2.EQ.NINOP1) GO TO 1
      CALL TUERSD(M,'NOPO',NINOP2,1)
      CALL COPISD(M,'NOPO',6,NINOP1,NCNOP1,ICNOP1,NINOP2,NCNOP2,ICNOP2)
      CALL INICSD(M,'NOPO',NINOP2,NZNOPO,19,NCNOP2,ICNOP2)
      GO TO 2
    1 CONTINUE
      WRITE(IMP,1001)
      STOP
    2 CONTINUE
C
C    ADRESSER LES TABLEAUX NOP4,NOP5
C
      NOE    = M(IANOP2+14)
      M(IANOP2+21) = NOE
      LNOP4  = 2*NOE
      CALL READRE(2,CHAR4(NNOP4),IANOP4,LNOP4,M,N)
C     MAJORER LA TAILLE DE NOP5
      CALL MAXTAM(M,IANOP5,LNOP5)
      CALL READRE(2,CHAR4(NNOP5),IANOP5,LNOP5,M,N)
      M(IANOP2+3 ) = 1
      NE     = M(IANOP2+4)
      M(IANOP2+4 ) = 4*NE
      M(IANOP2+8 ) = 4*NE
      NEF = M(IANOP2+13)
      M(IANOP2+13) = 2*NEF
      M(IANOP2+15) = 0
      M(IANOP2+17) = 0
      IA4E   = M(ICNOP1+14)
      IA5E   = M(ICNOP1+17) - 1
      IA5S   = IANOP5-1
C
C     ---------------------------------
C     ---  BOUCLE SUR LES ELEMENTS  ---
C     ---------------------------------
      DO 10 NEL =  1,NE
            IAN  = IA5E + 4
            IAP  = IAN  + M(IAN) + 1
            IAF  = IAP  + M(IAP) + 1
            NMAE = M(IA5E + 2)
            CALL TRQ2Q1(M,M(IAN),M(IAN+1),M(IAP),M(IAP+1),NMAE,
     +                  M(IAF),M(IA4E),IA5E,M(IANOP4),IA5S,NEL)
            IA5E = IAF +NMAE - 1
   10 CONTINUE
C     MISE A JOUR DE LNOP5
C     --------------------        

      LNOP5 = IA5S - IANOP5 + 1
      M(IANOP2 + 25) = LNOP5
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LNOP5,M,N)
C
C    SAUVEGARDE DE LA S.D.S
C    ----------------------
      CALL SDSAUV(M,'NOPO',NFNOP2,NINOP2,NZNOPO,19,NCNOP2,ICNOP2,NMNOP)
      IF ( IMPRE .GT. 0 ) WRITE(IMP,2000)
      END


