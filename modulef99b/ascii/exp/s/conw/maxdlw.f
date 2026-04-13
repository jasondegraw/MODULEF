      SUBROUTINE MAXDLW(M,DM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C APPEL DE MAXDLB
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,OUINON*4
      DIMENSION M(*)
  101 FORMAT(1X,15('*')/' APPEL DE MAXDLB : ( RECHERCHE D''',
     +       'EXTREMA )'/1X,15('*')/)
  111 FORMAT(1X,15('*')/' CALLING MAXDLB : ( EXTREMA''S PRINTOUTS )'
     +                  /1X,15('*')/)
  100 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. B  ? '/
     +       ' ** FICHIER EN ACCES SEQUENTIEL ')
  110 FORMAT(' -- NAME OF THE FILE STORING THE I.D.S. B  ? '/
     +       ' ** FILE IN SEQUENTIAL ACCESS ')
  200 FORMAT(' -- NOMBRE DE NOEUDS A IMPRIMER  ? ')
  210 FORMAT(' -- HOW MANY NODES TO BE PRINTED ? ')
  300 FORMAT(' -- RECHERCHE DES NOEUDS DE SOLUTION : '/
     +       '    MAXI : 1 , MINI : -1 OU MAXI EN VALEUR ABSOLUE : 0 ?')
  310 FORMAT(' -- PRINTOUTS OF NODES WITH SOLUTION : '/
     +       '    MAXI : 1 , MINI : -1 OR MAXI IN ABSOLUTE VALUE : 0 ?')
C
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
      IF ( ILANG .EQ. 1 ) THEN
         WRITE (IMPRIM,111)
      ELSE
         WRITE (IMPRIM,101)
      END IF
C
    2 IF ( ILANG .EQ. 1 ) THEN
         WRITE (IMPRIM,110)
      ELSE
         WRITE (IMPRIM,100)
      END IF
      CALL LIBCAR(NOMFIC)
      NFB1 = 26
      CALL TRUNIT (NFB1)
      CALL OUVRIR(NFB1,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 2
      CALL SDLEC2(M,NFB1,':XTB',IATAB2,LONG2,OUINON,NBTA1,NIB1)
      CALL TUER(':XTB',M)
      IF ( ILANG .EQ. 1 ) THEN
         WRITE (IMPRIM,210)
      ELSE
         WRITE (IMPRIM,200)
      END IF
      CALL LIBENT(NIMPR)
      IF ( ILANG .EQ. 1 ) THEN
         WRITE (IMPRIM,310)
      ELSE
         WRITE (IMPRIM,300)
      END IF
      CALL LIBENT(MAXI)
C
      CALL MAXDLB(M,M,M,NFB1,NIB1,MAXI,NIMPR)
      CLOSE (NFB1)
      END
