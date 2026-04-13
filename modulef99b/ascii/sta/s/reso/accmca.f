      SUBROUTINE ACCMCA(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFMUAS,NIMUAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ASSEMBLAGE DE LA MATRICE GLOBALE A PARTIR DES NE TABLEAUX NOT
C  ---   DE LA S.D.E TAE
C        VERSION GENERALE TABLEAUX EN M.C. OU EN M.S. A ACCES DIRECT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  L'APPEL DE ASSMUA OU ASMAPS EST VIVEMENT CONSEILLE
C  VOIR CES MODULES
C  ...................................................................
      DIMENSION M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(/,' %% WARNING ACCMCA : ASMA',A,' ( MEMES PARAMETRES )',
     +' ENCOMBRE MOINS LA MEMOIRE '/)
C
      IF ( NFMUA .GE. 0 ) THEN
         WRITE (IMPRIM,100) 'PC'
         CALL ASSMUA(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +               NFMUAS,NIMUAS)
      ELSE IF ( NFMUA .LT. 0 ) THEN
         WRITE (IMPRIM,100) 'PS'
         CALL ASMAPS(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +               NFMUAS,NIMUAS)
      END IF
      END
