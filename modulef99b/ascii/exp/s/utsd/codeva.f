       SUBROUTINE CODEVA(M,XM,DM,NFVVPR,NIVVPR,LVAL,NFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER UN FICHIER DE DESSIN ( TRACXX ) CONTENANT LES VALEURS
C  ---   PROPRES ( S.D. VVPR )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  --------------------
C  M     : SUPER-TABLEAU DE TRAVAIL
C  NF(NI)SD : VVPR ( VECTEURS PROPRES EN ENTREE )
C  LVAL  : NOMBRE DE VALEUR PROPRE A CONSIDERE , SI TOUTES METTRE 0
C  NFIC  : LE FICHIER DESSINABLE PAR TRACXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1985
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),KVVPR(16)
      DOUBLE PRECISION DM(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALVVPR/NEVVPR,NVVP0,IAVVP0,LVVP0,NVVP1,IAVVP1,LVVP1,
     +                     NVVP2,IAVVP2,LVVP2,NVVP3,IAVVP3,LVVP3,
     +                     NVVP4,IAVVP4,LVVP4
      EQUIVALENCE (KVVPR(1),NEVVPR)
  100 FORMAT(1X,78('&')/' MODULE CODEVA : ',20A4/1X,78('&'),/)
  200 FORMAT(1X,78('&')/' FIN DU MODULE CODEVA '/1X,78('&'),/)
  110 FORMAT(' S.D.E. VVPR                 (NFVVPR ET NIVVPR) : ',2I6/
     +       ' FICHIER DE DESSIN                       (NFIC) : ',I6)
  120 FORMAT(' NOMBRE DE VALEURS PROPRES             (NVALPR) : ',I6)
  130 FORMAT(' NOMBRE RETENU                           (LVAL) : ',I6)
  500 FORMAT(I6)
  600 FORMAT(5(1X,E15.6))
C
C     IMPRESSION DU TITRE
C     -------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NTITRE
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,110) NFVVPR,NIVVPR,NFIC
C
C     S.D.E VVPR . RESTAURATION EN M.C
C     --------------------------------
      CALL SDREST(M,'VVPR',NFVVPR,NIVVPR,KVVPR,16,
     +            NCVVPR,ICVVPR)
      IF ( NFVVPR .GT. 0) CALL LSVVPR(M,NFVVPR,ICVVPR)
C
      NTVALP = M( IAVVP2     )
      NVALPR = M( IAVVP2 + 1 )
C
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,120) NVALPR
      IF ( LVAL .EQ. 0 ) THEN
         IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,130) NVALPR
         LVAL = NVALPR
      ELSE
         LVAL = MIN(LVAL,NVALPR)
         IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,130) LVAL
      END IF
C
C     LIRE LES VALEURS PROPRES ET LES STOCKER
C     ---------------------------------------
      NVALPR = LVAL
      LE = 1
      WRITE (NFIC,500) LE
      LE = 4 * NVALPR + 1
      WRITE (NFIC,500) LE
      ZERO = 0.
C     ------  LES X  ------
      IAX = 0
      CALL READRE(2,':TAX',IAX,LE,M,NRET)
      XM(IAX) = FLOAT(1) -.5
      DO 2 J=1,NVALPR
           XM(IAX+4*J-3) = FLOAT(J) - .5
           XM(IAX+4*J-2  ) = FLOAT(J)
           XM(IAX+4*J-1) = FLOAT(J) + .5
           XM(IAX+4*J) = FLOAT(J) + .5
    2 CONTINUE
      WRITE (NFIC,600) (XM(IAX+J-1),J=1,LE)
C     ------  LES Y  ------
      IAY = 0
      CALL READRE(2,':TAY',IAY,NVALPR,M,NRET)
      IF ( NTVALP .EQ. 2 ) THEN
         DO 3 J=1,NVALPR
            XM(IAY+J-1) = XM(IAVVP3+J-1)
    3    CONTINUE
      ELSE
         DO 4 J=1,NVALPR
            XM(IAY+J-1) = DM((IAVVP3-1)/2+J)
    4    CONTINUE
      END IF
      XM(IAX+J-1) = ZERO
      DO 6 J=1,NVALPR
         XM(IAX+4*J-3) = XM(IAY+J-1)
         XM(IAX+4*J-2) = XM(IAY+J-1)
         XM(IAX+4*J-1) = XM(IAY+J-1)
         XM(IAX+4*J) = 0
    6 CONTINUE
      WRITE (NFIC,600) (XM(IAX+J-1),J=1,LE)
C
      CALL TUER(':TAX',M)
      CALL TUER(':TAY',M)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
      END
