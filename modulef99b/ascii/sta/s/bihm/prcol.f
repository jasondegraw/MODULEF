      SUBROUTINE PRCOL(M,NFBDCL,NIBDCL,NOEFF,ITAB,IND,F,VAL,NFBDCS
     +                 ,NIBDCS)
C  ********************************************************************
C  *                                                                  *
C  *            MODULE PRCOL                                          *
C  *            ------------                                          *
C  *                                                                  *
C  ********************************************************************
C .....................................................................
C  BUT :
C  ----
C  PRISE EN COMPTE DES CONDITIONS AUX LIMITES,LA S.D. BDCL EXISTE DEJA
C  SEUL LE TABLEAU BCL4 (EVENT. BDC6) SONT A MODIFIER
C  -------------------------------------------------------------------
C  LES PARAMETRES :
C  --------------
C     NFBDCL : NO DE SUPPORT DE LA S.D. BDCL
C     NOEFF  : NOMBRE DE NOEUDS FRONTIERE
C     ITAB   : TABLEAU DE CORESPONDANCE  NOEUD FRONTIERE-NOEUD GLOBAL
C     IND    :  INDICATEUR : 1  LA VALEUR DES NOEUDS FRONT EST DONNEE
C                            2  LA VALEUR DANS LA NUMEROTATION GLOBALE
C                            3  CETTE VAL EST UNE CONSTANTE
C     F      : TABLEAU DES VALEURS
C
C
C --------------------------------------------------------------------
C PROGRAMMEUR:MARINA VIDRASCU      **** IRIA ***
C -1978-
C ---------------------------------------------------------------
      DIMENSION  M(*),F(*),ITAB(*),NZBDCL(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALBDCL/NEBDCL,NBDC1,IABDC1,LBDC1,
     +                     NBDC0,IABDC0,LBDC0,
     +                     NBDC2,IABDC2,LBDC2,
     +                     NBDC3,IABDC3,LBDC3,
     +                     NBDC4,IABDC4,LBDC4,
     +                     NBDC5,IABDC5,LBDC5,
     +                     NBDC6,IABDC6,LBDC6
      EQUIVALENCE (NEBDCL,NZBDCL(1))
 1000 FORMAT(' ERREUR:LE NB DE RELATIONS LINEAIRES EST',I3,'AU LIEU DE'
     +      ,' 0'/)
C
C ADRESSER  LA S.D. BDCL
C
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +            NCBDCL,ICBDCL)
      IF(NIBDCL.EQ.NIBDCS) GO TO 10
      CALL COPISD(M,'BDCL',6,NIBDCL,NCBDCL,ICBDCL,NIBDCS,NCBDCS,
     +            ICBDCS)
      CALL INICSD(M,'BDCL',NIBDCS,NZBDCL,22,NCBDCS,ICBDCS)
      GO TO 30
   10  NCBDCS=NCBDCL
         ICBDCS=ICBDCL
C
   30 CONTINUE
C      NOPFI=M(IABDC2+3)

C DANS UN PREMIER TEMPS  NOPFI=0 (TOUS LES TABLEAUX SONT EN M.C.)
C LES SEULS TYPES DE CONDITIONS AUX LIMITES SONT 1 OU 2
C
C SUPPOSER QUE LES NOEUDS SONT DANS L ORDRE  DU TABLEAU DES NOEUDS FRONT
C
      NCLRL=M(IABDC2+2)
      IF(NCLRL.EQ.0) GO TO 5
      WRITE (IMPRIM,1000) NCLRL
      STOP
    5   CONTINUE
C
      NTY=M(IABDC2)
      CALL TYPMOT(NTY,NBREMO)
      GO TO (101,102),NBREMO
  101 CALL PRCO1R(NFBDCL,NOEFF,ITAB,IND,F,VAL,M(IABDC4))
      GO TO 103
  102 CALL PRCO1D(NFBDCL,NOEFF,ITAB,IND,F,DBLE(VAL),M(IABDC4))
  103 CONTINUE
C
C SAUVEGARDER  LA  S.D. SI NECESSAIRE
C
      M(IABDC1+30)=M(IABDC1+30)+1
      CALL SDSAUV(M,'BDCL',NFBDCS,NIBDCS,NZBDCL,22,NCBDCS,ICBDCS,
     +                           NMEBDC)
      END
