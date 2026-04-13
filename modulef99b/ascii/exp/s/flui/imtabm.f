      SUBROUTINE  IMTABM(M,XM,NFTABM,NITABM,IMPR)
C ******************************************
C *                                        *
C *    UTILITAIRE IMTABM DE LA S.D. TABM   *
C *    ---------------------------------   *
C *                                        *
C ******************************************
C BUT:
C  IMPRESSION  DES TABLEAUX DE LA S.D. TABM. SUIVANT LA VALEUR DE IMPR
C  IMPR=0  RIEN
C  IMPR=1   TAB2
C  IMPR=2   TAB0,TAB2
C  IMPR=3   TAB1,TAB2,TAB0
C  IMPR=4   TAB0,TAB1,TAB2,TAB3
C  IMPR=5,6   TAB0,TAB1,TAB2,TAB3,LES 10-ERES LIG DE TAB4,TAB5
C   IMPR=7  TAB0,TAB1,TAB2,TAB3,TAB4,TAB5
C   IMPR=8  TOUT
C *
C ................................................
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               D. STEER  -  INRIA
C               C. BOURGOIN  -  STAGE  SNCF
C ----------------------------------------------------------------------
C     M: SUPER TABLEAU DE TRAVAIL
C     NFTABM: NUMERO DE SUPPORT DE LA S.D. TABM (SI NFTABM=0  S.D  EN M.
C                                                         =1  SUR FICHIE
C     NITABM:NO DE NIVEAU DE LA SD TABM
C     IMPR:PARAMETRE D IMPRESSION
C ----------------------------------------------------------------------
      DIMENSION M(*),MCTABM(25),XM(*)
      COMMON/ALTABM/NETABM,NTAB0,IATAB0,LTAB0,
     +                     NTAB1,IATAB1,LTAB1,
     +                     NTAB2,IATAB2,LTAB2,
     +                     NTAB3,IATAB3,LTAB3,
     +                     NTAB4,IATAB4,LTAB4,
     +                     NTAB5,IATAB5,LTAB5,
     +                     NTAB6,IATAB6,LTAB6,
     +                     NTAB7,IATAB7,LTAB7
      EQUIVALENCE (NETABM,MCTABM(1))
  102 FORMAT(23X,'T A B L E A U    T A B M 2',/,21X,'CARACTERISTIQUES DU
     + MAILLAGE',//,
     +'  NOMBRE DE POINTS PRESSION                           :  ',I6,/,
     +'  NOMBRE DE POINTS VITESSE                            :  ',I6,/,
     +'  NOMBRE D''ELEMENTS DU MAILLAGE                       :  ',I6,/,
     +'  NOMBRE DE POINTS DONNES PAR  COMACO                 :  ',I6,/,
     +'  NOMBRE D''ELEMENTS TRIANGULAIRES DROITS              :  ',I6,/,
     +'  NOMBRE D''ELEMENTS TRIANGULAIRES COURBES             :  ',I6,/,
     +'  NOMBRE D''ELEMENTS QUADRANGULAIRES DROITS            :  ',I6,/,
     +'  NOMBRE D''ELEMENTS QUADRANGULAIRES COURBES           :  ',I6,/,
     +'  NOMBRE D''ELEMENTS TRIANGULAIRES DROITS  REFERENCES  :  ',I6,/,
     +'  NOMBRE D''ELEMENTS QUADRANGULAIRES DROITS REFERENCES :  ',I6,/,
     +////)
  103 FORMAT(23X,'T A B L E A U    T A B M 3',/,17X,'NUMERO DE REFERENCE
     + PLUS UN DES NOEUDS P2 - Q2',//,('|',5(2I6,2X,'|')))
  105 FORMAT(////,23X,'T A B L E A U    T A B M 5',/,12X,'NUMERO DES ',
     +'NOEUDS  P2 - Q2  POUR CHAQUE ELEMENT',/,' POUR CHAQUE TYPE',
     +'D''ELEMENTS DROITS, LES ELEMENTS REFERENCES QUI ONT AU',/,
     +' MOINS UNE ARETE COMMUNE AVEC LA FRONTIERE SONT EN BOUT DE LISTE'
     +,//)
  106 FORMAT('    ELEMENTS TRIANGULAIRES DROITS',/)
  167 FORMAT(I6,'   |    ',6I6)
  107 FORMAT(/,'    ELEMENTS TRIANGULAIRES COURBES',/)
  108 FORMAT('    ELEMENTS QUADRANGULAIRES DROITS',/)
  189 FORMAT(I6,'   |    ',8I6)
  109 FORMAT(/,'    ELEMENTS QUADRANGULAIRES COURBES',/)
  110 FORMAT(////,23X,'T A B L E A U    T A B M 4',//,3X,'A CHAQUE ',
     +'NUMERO DE NOEUD  P2 - Q2  , ON ASSOCIE   :',/,10X,'----  ',
     +'LE NUMERO  P1 - Q1  CORRESPONDANT SI C''EST UN SOMMET',/,10X,'---
     +-  LE NUMERO DE POINT SI C''EST LE MILIEU D''UNE ARETE D''UN ELEME
     +NT COURBE',/,
     +10X,'----  ZERO DANS LES AUTRES CAS',//,('|',5(2I6,2X,'|')))
  111 FORMAT(////,23X,'T A B L E A U    T A B M 6',/,
     +       23X,'              ET          ',/,
     +       23X,'T A B L E A U    T A B M 7',//,
     +3X,'COORDONNEES   ----   DES POINTS  P1 - Q1  POUR LES NUMEROS',
     +          ' INFERIEURS A  ',I6,/,3X,
     +   '              ----   DES POINTS CALCULEES PAR   COMACO   POUR'
     +,/,'                     LES NUMEROS COMPRIS ENTRE ',I6,'  ET  ',
     +I6,///,80('-'),/,1X,
     +'| NUMERO |     X       |     Y       |   | NUMERO |     X       |
     +     Y       |',/,80('-'),/,(1X,'|',I6,2X,'|',2(F10.5,3X,'|'),'
     +|',I6,2X,'|',2(F10.5,3X,'|')))
  113 FORMAT(80('-'))
C
C
C  ADRESSER ET LIRE LA S.D. TABM
C
      IMPRIM = IINFO('I')
      IF(IMPR.EQ.0)RETURN
      CALL SDREST(M,'TABM',NFTABM,NITABM,MCTABM,25,
     +                NTABM,IATABM)
      IMPR1=IABS(IMPR)
C
C  LE TITRE
C
C
C IMPRESSION DES TABLEAUX TAB0,TAB1 ET ASSOCIES
C ---------------------------------------------
      IF(IMPR1.GE.2)
     +              CALL IMTA01(M,M(IATAB0),M(IATAB1),IMPR1)
C
C  SECOND TABLEAU
C
      WRITE (IMPRIM,102) (M(IATAB2+I-1),I=1,10)
      NSTP=M(IATAB2)
      NSTU=M(IATAB2+1)
      NP=M(IATAB2+3)
      NBTRID=M(IATAB2+4)
      NBTRIC=M(IATAB2+5)
      NBQUAD=M(IATAB2+6)
      NBQUAC=M(IATAB2+7)
      IF(IMPR1.GE.4) WRITE (IMPRIM,103) (I,M(IATAB3+I-1),I=1,NSTU)
C
    5 CONTINUE
C
C  TABLEAU TAB4
C
      WRITE (IMPRIM,110) (I,M(IATAB4+I-1),I=1,NSTU)
C
C  TABLEAU TAB5
C
      WRITE(IMPRIM,105)
C
      N2=0
      IF (NBTRID.EQ.0) GO TO 17
      WRITE (IMPRIM,106)
      N1=N2+1
      N2=N2+NBTRID
      DO 6 NE=N1,N2
      L2=NE*6
      L1=L2-5
    6 WRITE (IMPRIM,167) NE,(M(IATAB5+I-1),I=L1,L2)
C
   17 IF (NBTRIC.EQ.0) GO TO 18
      WRITE (IMPRIM,107)
      N1=N2+1
      N2=N2+NBTRIC
      DO 7 NE=N1,N2
      L2=NE*6
      L1=L2-5
    7 WRITE (IMPRIM,167) NE,(M(IATAB5+I-1),I=L1,L2)
C
   18 IF (NBQUAD.EQ.0) GO TO 19
      WRITE (IMPRIM,108)
      N1=N2+1
      N2=N2+NBQUAD
      DO 8 NE=N1,N2
      L2=NE*8
      L1=L2-7
    8 WRITE (IMPRIM,189) NE,(M(IATAB5+I-1),I=L1,L2)
C
   19 IF (NBQUAC.EQ.0) GO TO 20
      WRITE (IMPRIM,109)
      N1=N2+1
      N2=N2+NBQUAC
      DO 9 NE=N1,N2
      L2=NE*8
      L1=L2-7
    9 WRITE (IMPRIM,189) NE,(M(IATAB5+I-1),I=L1,L2)
C
   20 CONTINUE
C
      IF (IMPR1.LT.8) GO TO 50
C     TABLEAUX  TAB6  ET  TAB7
C
      NSTP1=NSTP+1
      IF (NSTP.EQ.NP) NSTP1=NP
      WRITE (IMPRIM,111) NSTP,NSTP1,NP,(I,XM(IATAB6+I-1),XM(IATAB7+I-1),
     + I=1,NP)
      WRITE(IMPRIM,113)
C
   50 CONTINUE
C
      END
