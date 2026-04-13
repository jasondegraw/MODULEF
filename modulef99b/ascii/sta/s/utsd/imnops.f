      SUBROUTINE IMNOPS(M,NFNOPO,NINOPO,ISTRES,INDIC,LINDIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX 2 ET 5 DE LA S.D. NOPO
C  ---    FICHIER NFNOPO ( OU MC SI 0 ) , NIVEAU NINOPO
C         ISTRES = 0 PAS DE NOP2 , SINON IMPRESSION DE NOP2
C         INDIC(*) LES NUMEROS DES LINDIC ELEMENTS DE NOP5 A IMPRIMER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE 1986
C  ...................................................................
      DIMENSION M(*),MCNOPO(19),INDIC(100)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NENOPO,MCNOPO(1))
 1050 FORMAT(/' TABLEAU  N O P 5'/1X,16('-')/
     +        '  CARACTERISTIQUES DES ELEMENTS SELECTIONNES'/)
 2050 FORMAT(/' TABLE  N O P 5'/1X,14('-')/
     +        '  CARACTERISTICS OF SELECTED ELEMENTS'/)
 3000 FORMAT(/' ** WARNING IMNOPS : IL N''Y A QUE ',I6,' ELEMENTS ')
 4000 FORMAT(/' ** WARNING IMNOPS : THERE IS ONLY ',I6,' ELEMENTS ')
      ILANG = IINFO('LANGUE')
C
C    ADRESSER ET LIRE LA S.D. NOPO
C    -----------------------------
      CALL SDREST(M,'NOPO',NFNOPO,NINOPO,MCNOPO,19,NNOPO,IANOPO)
C
      NCOPNP = M(IANOP2 + 3)
      NE     = M(IANOP2 + 4)
C
C    TABLEAU NOP2
C    ------------
      IF ( ISTRES .NE. 0 ) THEN
         CALL IMNOP2(M(IANOP2))
      END IF
      IF ( LINDIC .LE. 0 ) RETURN
C
C    TABLEAU NOP5
C    ------------
      IA = IANOP5 - 1
      IF ( ILANG.EQ.1 ) THEN
          WRITE (IMPRIM,2050)
      ELSE
          WRITE (IMPRIM,1050)
      END IF
      IND = 1
      DO 50 I=1,NE
         IF ( IND .GT. LINDIC ) THEN
            ITEST = 0
         ELSE
            ITEST = INDIC(IND)
            IF ( I .EQ. ITEST ) THEN
               IND = IND + 1
            END IF
         END IF
C        ------   ELEMENT SAUTE   ------
         IF ( I .NE. ITEST ) THEN
            NCGE = M(IA+1)
            NMAE = M(IA+2)
            NNO  = M(IA+4)
            IF ( NCOPNP .NE. 0 ) GO TO 25
            NPO = M(IA+4+NNO+1)
            IA = IA + NPO + 1
   25       CONTINUE
            IF ( NMAE .EQ. 0 ) GO TO 34
            INING = M(IA+5+NNO)
            GO TO (31,32,33),INING
   31       CONTINUE
            KK=  NBFACE(NCGE)
            IA = IA + KK
   32       CONTINUE
            KK = NBARET(NCGE)
            IA = IA + KK
   33       CONTINUE
            KK = NBSOME(NCGE)
            IA = IA + KK + 1
   34       CONTINUE
            IA = IA + NNO + 4
         ELSE
C        ------   ELEMENT IMPRIME   ------
            CALL IMNOP5(NCOPNP,I,M,IA)
         END IF
   50 CONTINUE
      IF ( INDIC(LINDIC) .GT. NE ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,4000) NE
         ELSE
            WRITE (IMPRIM,3000) NE
         END IF
      END IF
      END
