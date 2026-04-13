       SUBROUTINE NOEFAC(NCGE,NN1,ISET,ISEQ,ISETE,ISEPE,ISEHE,NBTAB,
     +                      NSAMSO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER LE NOMBRE DE NOEUDS DE CHAQUE FACE DE L'ELEMENT DE CODE
C ---   NCGE QUI DOIT ETRE NCGE >4 ET NCGE <8
C   EN ENTREE
C   ---------
C       NN1,ISET,ISEQ,ISETE,ISEPE,ISEHE VOIR LA S.DS NOPO TABLEAU NOP2
C       NSAMSO = 0 LES POINTS SONT DES NOEUDS
C                1 SINON
C   EN SORTIE
C   ---------
C  NTAB   : NTAB(3,7) J=1,6
C           NTAB(I,J) NOMBRE DE NOEUDS DE LA J-EME FACE DE L ELEMENT DE
C           CODE NCEL-4=I
C           NTAB(I,7) NOMBRE DE NOEUDS INTERNES A L ELEMENT DE CODE I
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : B .MULLER INRIA 88
C ....................................................................
      DIMENSION NBTAB(3,7)
  100 FORMAT (' %% ERREUR NOEFAC : NCGE = ',I6,' INCONSISTANT ?')
      MULTI = 1
      IF (NSAMSO .EQ. 1) MULTI = 0
      IF (NCGE .EQ. 5) THEN
       DO 10 K = 1 , 4
   10     NBTAB(1,K) = ISET + (NN1+ MULTI)*3 + MULTI
          NBTAB(1,7) = ISETE
      ELSE IF (NCGE .EQ. 6) THEN
          NBTAB(2,1) = ISET + (NN1+ MULTI)*3 + MULTI
          NBTAB(2,4) = NBTAB(2,1)
          NBTAB(2,2) = ISEQ + (NN1+ MULTI)*4 + MULTI
          NBTAB(2,3) = NBTAB(2,2)
          NBTAB(2,5) = NBTAB(2,2)
          NBTAB(2,7) = ISEPE
      ELSE IF (NCGE .EQ. 7) THEN
       DO 20 K = 1 , 6
          NBTAB(3,K) =  ISEQ + (NN1+ MULTI)*4 + MULTI
   20  CONTINUE
          NBTAB(3,7) = ISEHE
      ENDIF
      END
