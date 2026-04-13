      SUBROUTINE NOTR3T(M,NFNOP1,NINOP1,NFNOP2,NINOP2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSFORMATION GEOMETRIQUE D'UNE S.D. NOPO CONTENANT DES
C ---   TRIANGLES P1 EN UNE S.D NOPO OU CHAQUE TRIANGLE EST DIVISE EN 3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
C  PROGRAMEUR : MARINA VIDRASCU  INRIA  FEVRIER 1989
C ...................................................................
C  PARAMETRES D'ENTREE :
C  ---------------------
C   M                 : SUPER TABLEAU M
C   NFNOP1,NINOP1     : NUMERO ET NIVEAU DE LA S.D.E NOPO
C   NFNOP2,NINOP2     : NUMERO ET NIVEAU DE LA S.D.S. NOPO
C ...................................................................
      CHARACTER*4 CHAR4, NTITRE*80,KINFO*80
      DIMENSION M(*),NZNOPO(19)
 1000 FORMAT (1X,78('&')/' MODULE NOTR3T : ',20A4/)
 1001 FORMAT (1X,' ERREUR NOTR3T : LE NUMERO DE NIVEAU DE LA SDE NOPO'
     +       ,'DOIT ETRE DIFFERENT DE CELUI DE LA SDS NOPO')
 2000 FORMAT (' FIN DU MODULE NOTR3T',/,1X,78('&'))
      IMPRE  = IINFO('BAVARD')
      IMP    = IINFO('I')
      NTITRE = KINFO('TITRE')
      IF (IMPRE.GT.0) WRITE(IMP,1000) NTITRE
C
      CALL SDREST(M,'NOPO',NFNOP1,NINOP1,NZNOPO,19,
     +            NCNOP1,ICNOP1)
C
C    EN VUE DE LA SAUVEGARDE
C    -----------------------
      IF (NINOP2.NE.NINOP1) THEN
         CALL TUERSD(M,'NOPO',NINOP2,1)
         CALL COPISD(M,'NOPO',4,NINOP1,NCNOP1,ICNOP1,NINOP2,NCNOP2,
     +              ICNOP2)
         CALL INICSD(M,'NOPO',NINOP2,NZNOPO,19,NCNOP2,ICNOP2)
      ELSE
         WRITE(IMP,1001)
         STOP
      END IF
C
C    ADRESSER LES TABLEAUX NOP4,NOP5
C     
      IANOP2 = NZNOPO(9)
      NOE    = M(IANOP2+14)
      NE     = M(IANOP2+4)
      M(IANOP2+21) = NOE + NE
      NZNOPO(16)  = 2*(NOE + NE)
      CALL READRE(2,CHAR4(NZNOPO(14)),IANOP4,NZNOPO(16),M,N)
C
C     COPIER LES COORDONNEES DES SOMMETS
C
      CALL TRTATA(M(M(ICNOP1+14)),M(IANOP4),M(ICNOP1+15))      
      NZNOPO(15) = IANOP4
C     MAJORER LA TAILLE DE NOP5
      CALL MAXTAM(M,IANOP5,LNOP5)
      CALL READRE(1,CHAR4(NZNOPO(17)),IANOP5,LNOP5,M,N)
      M(IANOP2+3 ) = 1
      M(IANOP2+4 ) = 3*NE
      M(IANOP2+7 ) = 3*NE
      M(IANOP2+14) = NOE+NE
      IA5E   = M(ICNOP1+17) - 1
      IA5S   = IANOP5-1
C     ---------------------------------
C     ---  BOUCLE SUR LES ELEMENTS  ---
C     ---------------------------------
      DO 10 NEL =  1,NE
            IAN  = IA5E + 4
            IAF  = IAN  + M(IAN) + 1
            NMAE = M(IA5E + 2)
            CALL TRTR3T(M,M(IAN),M(IAN+1),NMAE,            
     +                  M(IAF),IA5E,M(IANOP4),IA5S,NEL,NOE)
            IA5E = IAF +NMAE - 1
   10 CONTINUE
C     MISE A JOUR DE LNOP5
C     --------------------
      LNOP5 = IA5S - IANOP5 + 1
      M(IANOP2 + 25) = LNOP5 
      NZNOPO(19) = LNOP5
      CALL READRE(1,CHAR4(NZNOPO(17)),IANOP5,LNOP5,M,N)
      NZNOPO(18) = IANOP5
C
C    SAUVEGARDE DE LA S.D.S
C    ----------------------
      CALL SDSAUV(M,'NOPO',NFNOP2,NINOP2,NZNOPO,19,NCNOP2,ICNOP2,
     +              NMNOP)
      IF (IMPRE .GT. 0) WRITE(IMP,2000)
      END
