      SUBROUTINE SDLEC2(M,NFSD,NOMTAB,IATAB2,LONG2,TYPESD,NBTA1,NIVSD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :  LIRE SUR LE FICHIER D'UNITE LOGIQUE NFSD LE DEUXIEME TABLEAU
C -----   DE LA S.D CONTENU SUR CE FICHIER
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C        M       : SUPER TABLEAU DE TRAVAIL
C        NFSD    : NUMERO DE SUPPORT DE LA S.D
C              <0:        FICHIER D'ACCES DIRECT
C              >0:        FICHIER D'ACCES SEQUENTIEL
C        NOMTAB  : NOM DU TABLEAU QUI RECEVERA LE TABLEAU 2
C  PARAMETRES DE SORTIE
C  ---------------------
C        IATAB2  : ADRRESSE DU TABLEAU NOMTAB2
C        LONG2   : LONGEUR DU DEUXIEME TABLEAU DE LA S.D
C        TYPESD  : TYPE DE LA S.D
C        NBTA1   : NOMBRE DE TABLEAU ASSOCIE
C        NIVSD   : NIVEAU DE LA S.D
C **********************************************************************
C   PROGRAMMEUR : B.MULLER   AOUT 1986   INRIA  POSTE  5539
C ......................................................................
      CHARACTER*(*) NOMTAB,TYPESD*4,CHAR4*4
      DIMENSION M(*)
  100 FORMAT(1X,' ** ERREUR SDLEC2 : LE NUMERO D''UNITE LOGIQUE ',
     +      'EST NUL DONC LA STRUCTURE DE DONNEE EST EN MEMOIRE'
     +     ,' CENTRAL : STOP')
      IMPRIM = IINFO('I')
      IF (NFSD .EQ. 0) THEN
         WRITE(IMPRIM,100)
         STOP
      ENDIF
      IF ( NFSD .GT.0 )  THEN
         REWIND NFSD
         READ(NFSD) LE
C
C     LECTURE DU DESCRIPTEUR DE LA SD (CF BROCHURE 1 P:50)
C     ---------------------------------------------------
         CALL READRE(1,':TDS',ITRAV,LE,M,N)
C
C         LECTURE D'UN FICHIER EN ACCES SEQUENTIEL
C         -----------------------------------------
         REWIND NFSD
         READ(NFSD) LE , (M(ITRAV + I -1) ,I = 1,LE)
C
C         LECTURE DU TABLEAU NOMS0
C         -------------------------
         READ(NFSD) LE,(J ,I=1 ,LE -4),K,NIVSD,J,NTAB1
         TYPESD = CHAR4(K)
         IF (NTAB1 .GT. 0) THEN
            DO 20 I = 1,NTAB1 + 1
   20          READ(NFSD) LE
         ENDIF
         LONG2 = M(ITRAV + 3)
         CALL READRE(1,NOMTAB,IATAB2,LONG2,M,N)
         READ(NFSD) LE,(M(IATAB2 +I -1) ,I = 1,LE)
      ELSE
C
C         FICHIER D'ACCES DIRECT
C         -----------------------
         NF        = -NFSD
C
C   LE = NOMBRE DE TABLEAU ECRIT ET NON PAS A LA LONGUEUR DE L'
C      ENREGISTREMENT
         READ(NF,REC=1) LE
         CALL READRE(1,':TDS',ITRAV,LE+1,M,N)
         READ(NF,REC =1) (M(ITRAV + I -1), I = 1 , LE+1)
         LONG2 = M(ITRAV + 3)
         READ(NF,REC =2) (J , I = 1, 28),K,NIVSD,J,NTAB1
         TYPESD = CHAR4(K)
C
C        DETERMINATION DU NOMBRE D'ENREGISTREMENT AVANT DE RENCONTRER
C        LE DEUXIEME TABLEAU DE LA STRUCTURE DE DONNEE
         NPOS = 3
         IF (NTAB1 .GT. 0)  NPOS = NTAB1 + 4
         CALL READRE (1,NOMTAB,IATAB2,LONG2,M,N)
         READ(NF,REC=NPOS) (M(IATAB2 +I -1) ,I = 1,LONG2)
      ENDIF
      CALL TUER(':TDS',M)
      END
