      SUBROUTINE CHARCO(M,ICHAR,NIVEAU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  CHARCO : INITIALISER LE COMMON ( EN PARTIE ) ET ADRESSAGE PARTIEL
C  ------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M      : SUPER TABLEAU DE TRAVAIL
C  ICHAR  : CHOIX DE LA SD A CHARGER : 0  NIMAUX
C                                      1  NIMAIL
C  NIVEAU : NIVEAU DE LA SD MAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :   PL GEORGE
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,N1020(1020)
      COMMON/TRAVA1/NTITR(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL(1),NILMAI(3,0:21)
C
      IF ( ICHAR .EQ. 0 ) CALL NIVLIB(M,'MAIL',NIVEAU,1)
      CALL INICSD(M,'MAIL',NIVEAU,NEMAIL,67,NCMAI,IAMAI)
C
C   ON DEFINIT LES TABLEAUX DONT ON CONNAIT A PRIORI LA LONGUEUR
C   ------------------------------------------------------------
C    LES LONGUEURS ---------------------------------------------
      NILMAI(3,2) = 12
      DO 1 J=3,10
         NILMAI(3,J) = 0
    1 CONTINUE
      NILMAI(3,11) =  4
      DO 2 J=12,18
         NILMAI(3,J) = 1
    2 CONTINUE
      NILMAI(3,19) =  0
      NILMAI(3,20) =  0
      NILMAI(3,21) =  0
C    LES ADRESSAGES --------------------------------------------
      NTY = 1
      DO 3 J=2,18
         IF ( NILMAI(3,J) .EQ. 0 ) GO TO 3
         CALL READRE(NTY,CHAR4(NILMAI(1,J)),NILMAI(2,J),NILMAI(3,J),
     +   M,NRET)
    3 CONTINUE
      END
