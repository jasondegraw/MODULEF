      SUBROUTINE IMB1(NO,NL,J,NDSM,NTYB,LTB,B,NB,BD,BC,BCD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      SP IMB1 APPEL PAR IMB
C                      ----------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRIMER LE TABLEAU B4  POUR CHAQUE CAS DE CHARGE,NOEUD,D.L.
C  ---
C
C  PARAMETRES D ENTREE :
C  --------------------
C NO   : NUMERO DU NOEUD
C NL   : NUMERO LOCAL DU D.L OU LES VALEURS DE B DOIVENT ETRE IMPRIMEES
C J    : NUMERO GLOBAL DU D.L ...
C NDSM : NBRE DE SECONDS MEMBRES B(NDSM,.)
C NTYB : TYPE DU TABLEAU B4
C LTB  : NO DU DERNIER COEFF AVANT LA PAGE A IMPRIMER
C B    : PAGE EN M.C A IMPRIMER
C NB   : IDEM EN ENTIER
C BD   : IDEM EN DOUBLE PRECISION
C BC   : IDEM EN COMPLEXE (NTYB=6)
C BCD  : IDEM EN DOUBLE COMPLEXE (NTYB=7)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA   FEVRIER 1978
C ......................................................................
C **  DOUBLE COMPLEX BCD
      DOUBLE PRECISION BD
      COMPLEX BC
      DIMENSION B(NDSM,*),BD(NDSM,*),BC(NDSM,*),BCD(NDSM,*),NB(NDSM,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(' | ',I6,' | ',I3,' | ',I8,'  | ',(T32,6G14.6/))
  110 FORMAT(10X,'| ',I3,' | ',I8,'  | ',(T32,6G14.6/))
  200 FORMAT(' | ',I6,' | ',I3,' | ',I8,'  | ',(T32,3('(',2G13.5,')')))
  210 FORMAT(10X,'| ',I3,' | ',I8,'  | ',(T32,3('(',2G13.5,')')))
  300 FORMAT(' | ',I6,' | ',I3,' | ',I8,'  | ',(T32,6I12))
  310 FORMAT(10X,'| ',I3,' | ',I8,'  | ',(T32,6I12))
C
      J1    = J-LTB
      GOTO (5,1,6,6,2,3,4),NTYB
    1 IF ( NL .EQ. 1 ) WRITE (IMPRIM,100) NO,NL,J,(B(K,J1),K=1,NDSM)
      IF ( NL .NE. 1 ) WRITE (IMPRIM,110) NL,J,(B(K,J1),K=1,NDSM)
      RETURN
    2 IF ( NL .EQ. 1 ) WRITE (IMPRIM,100) NO,NL,J,(BD(K,J1),K=1,NDSM)
      IF ( NL .NE. 1 ) WRITE (IMPRIM,110) NL,J,(BD(K,J1),K=1,NDSM)
      RETURN
    3 IF ( NL .EQ. 1 ) WRITE (IMPRIM,200) NO,NL,J,(BC(K,J1),K=1,NDSM)
      IF ( NL .NE. 1 ) WRITE (IMPRIM,210) NL,J,(BC(K,J1),K=1,NDSM)
      RETURN
    4 IF ( NL .EQ. 1 ) WRITE (IMPRIM,200) NO,NL,J,(BCD(K,J1),K=1,NDSM)
      IF ( NL .NE. 1 ) WRITE (IMPRIM,210) NL,J,(BCD(K,J1),K=1,NDSM)
      RETURN
    5 IF ( NL .EQ. 1 ) WRITE (IMPRIM,300) NO,NL,J,(NB(K,J1),K=1,NDSM)
      IF ( NL .NE. 1 ) WRITE (IMPRIM,310) NL,J,(NB(K,J1),K=1,NDSM)
    6 RETURN
      END
