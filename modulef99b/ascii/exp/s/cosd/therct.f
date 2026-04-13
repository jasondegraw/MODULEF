      SUBROUTINE THERCT(M,NFMAIL,NIVMAI,NFCOOR,NIVCOO,NDSDD,NONDSD,
     +           NBREFD,NOREFD,NAXIS,NOPTIO,RO,CONDUC,FOMEGA,GTRANS,
     +           FGAMMA,THEPSI,NDSM,NFTAE,NIVTAE,NTASD,IOPT,NL,L1,L2,
     +           NNTAE,NFPOBA,NTHERC,NFB0,NIB0,NFNDL1,NINDL1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES DIFFERENTS TABLEAUX ELEMENTAIRES (MATRICE DE MASSE,
C  ---   RIGIDITE ET SECONDS MEMBRES) DANS LA RESOLUTION D'UN PROBLEME
C        THERMIQUE
C        APPEL DE THELCT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :  VOIR THELCT ( MEME BIBLIOTHEQUE : COSD )
C  --------------    CAS THERMIQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : M. VIDRASCU  1980
C  ...................................................................
      DOUBLE PRECISION L1,L2
      DIMENSION M(*),L1(*),L2(*),IOPT(*),RO(*),CONDUC(*),FOMEGA(*),
     +          GTRANS(*),FGAMMA(*),NONDSD(*),NOREFD(*),THEPSI(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NTITRE
      NPROV = 1
C
      CALL THELCT(M,NFMAIL,NIVMAI,NFCOOR,NIVCOO,NDSDD,NONDSD,
     +            NBREFD,NOREFD,NAXIS,NOPTIO,RO,CONDUC,FOMEGA,
     +            GTRANS,FGAMMA,THEPSI,M,M,M,M,M,M,NDSM,NFTAE,NIVTAE,
     +            NTASD,IOPT,NL,L1,L2,NNTAE,NFPOBA,NTHERC,NFB0,NIB0,
     +            NFNDL1,NINDL1,NPROV)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
C
C 100 FORMAT(/1X,78('&')/' MODULE THERCT : ',20A4)                      #GB
C 200 FORMAT(' END OF MODULE THERCT  '/1X,78('&')/)                     #GB
C
  100 FORMAT(/1X,78('&')/' MODULE THERCT : ',20A4)                      #F
  200 FORMAT(' FIN DU MODULE THERCT  '/1X,78('&')/)                     #F
C
      END
