      SUBROUTINE SAUTP(LIG,ITAB,IND2,NPAG,IT,ND2,NBTIR,ILIG,NOEU)
C ************************************************************
C *                                                          *
C *      UTILITAIRE SAUTP                                    *
C *      ----------------                                    *
C *                                                          *
C ************************************************************
C
C SAUT DE PAGE LORS DE L IMPRESSION D UNE SD B
C
C .................................................................
C ..............................................................
C PROGRAMMEUR: MARINA ROTTMAN   ** IRIA **
C -----------------------------------------------------------------
C POUR LA SIGNIFICATION DES PARAMETRES CF IMB
C ----------------------------------------------------------------
C
      DIMENSION ITAB(20)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(T29,91A1)
  150 FORMAT('1'/)
  200 FORMAT(20X,20A4,10X,'PAGE ',I3/18X,82('-')//)
  210 FORMAT(20X,'R E S U L T A T S ',72X,'PAGE ',I3/
     +       18X,22('-')//)
  250 FORMAT('  NOEUD:',I5,15X,95A1)
      NAST   = ICHAR4('*   ')
      NTIR   = ICHAR4('-   ')
      IF(ILIG.EQ.2) WRITE (IMPRIM,100) (NAST,I=1,NBTIR)
      NPAG=NPAG+1
      WRITE (IMPRIM,150)
      IF(IND2.EQ.1) WRITE (IMPRIM,200) (ITAB(I),I=1,20),NPAG
      IF(IND2.EQ.0) WRITE (IMPRIM,210) NPAG
      LIG=5
      IF(ILIG.GE.1) WRITE (IMPRIM,100) (NAST,I=1,NBTIR)
      IF(IT.NE.ND2.AND.ILIG.EQ.2) WRITE (IMPRIM,250) NOEU,(NTIR,I=1,
     +   NBTIR)
      IF(ILIG.EQ.1) ILIG=2
      END
