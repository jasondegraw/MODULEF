      SUBROUTINE CNVLIG(IMPRE,NDLM,NOELIG,IEX1,IEX2,NREF,NPROJ,NOEL,
     +                  RAISON,NFDATA)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  REMPLIR ( FORMAT DE CNVAPN ) LES DONNEES RELATIVES AU MOT CLE
C  ---    'LIGN' A PARTIR DE TABLEAUX
C  PARAMETRE D'ENTREE :
C  --------------------
C  IMPRE  : PARAMETRE D'IMPRESSION LORS DE L'EXECUTION DE APNOPO
C  NDLM   : NOMBRE DE LIGNES
C  NOELIG : NOMBRES DE POINTS ( EXTREMITES COMPRISES) DE LA LIGNE
C  IEX1   : L'EXTREMITE 1 DE LA LIGNE
C  IEX2   : L'EXTREMITE 2 DE LA LIGNE
C  NREF   : LES REFERENCES DES LIGNES
C  NPROJ  : OPTION DE PROJECTION
C  NOEL   : NUMERO DES POINTS SI NPROJ = -1
C  RAISON : REPARTITION DES POINTS ( RAISON GEOMETRIQUE )
C  NFDATA : NUMERO DU FICHIER
C  RESULTAT :
C  ----------
C  PAR 'LIRE' DE CNVAPN OU A L'EDITEUR ON MERGE NFDATA DANS LE DATA
C  DE APNOPO .
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  P-L GEORGE     INRIA 84
C  ....................................................................
      DIMENSION NOELIG(NDLM),IEX1(NDLM),IEX2(NDLM),NREF(NDLM),
     +          NPROJ(NDLM),RAISON(NDLM),NOEL(NDLM,*)
      CHARACTER*10 LIGNES
C
      LIGNES = 'LIGNES'
      WRITE(NFDATA,5006) LIGNES
      WRITE(NFDATA,6085) IMPRE,NDLM
      WRITE(NFDATA,6101)
      DO 125 J1 = 1,NDLM
         WRITE(NFDATA,6100) J1,NOELIG(J1),IEX1(J1),IEX2(J1),NREF(J1),
     +                      NPROJ(J1),RAISON(J1)
         IF ( NPROJ(J1) .EQ. - 1 ) THEN
            N2 = NOELIG(J1) - 2
            IF ( N2 .EQ. 0 ) GO TO 125
            DO 124 J2 = 1,N2
  124          WRITE(NFDATA,5145) NOEL(J1,J2)
         END IF
  125 CONTINUE
C
C5006 FORMAT('''',A,'''')                                               #GB
C5035 FORMAT(10I6)                                                      #GB
C6085 FORMAT(2I6,T41,'$ IMPRE  NDLM   $')                               #GB
C6101 FORMAT('$   NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON       RAISON #GB
C    +$')                                                               #GB
C6100 FORMAT(2X,I6,5I7,5X,E12.6E2)                                      #GB
C5145 FORMAT(I6,T41,'$ NOEL')                                           #GB
C
 5006 FORMAT('''',A,'''')                                               #F
 5035 FORMAT(10I6)                                                      #F
 6085 FORMAT(2I6,T41,'$ IMPRE  NDLM   $')                               #F
 6101 FORMAT('$   NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON       RAISON #F
     +$')                                                               #F
 6100 FORMAT(2X,I6,5I7,5X,E12.6E2)                                      #F
 5145 FORMAT(I6,T41,'$ NOEL')                                           #F
C
      END
