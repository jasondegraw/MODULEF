      SUBROUTINE ELAPL4(SIGMA,NE,IOPLAS,DCPLAS,IMPRE,NELP,NUMSD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: CALCUL DES ELEMENTS PLASTIQUES A PARTIR DES DERNIERES
C  ---  CONTRAINTES CALCULEES.
C       MODULE ELAPLA ( CAS BIDIM )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES:
C ----------
C  SIGMA : TABLEAU DES DERNIERS CONTRAINTES CALCULEES
C  IOPLAS: OPTION DU CRITERE DE PLASTICITE : 1 V.M. 2 D.P
C  DCPLAS: TABLEAU DES CONSTANTES PLASTIQUES DU MATERIAU
C  NELP  : TABLEAU DES ELEMENTS PLASTIQUES EN SORTIE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  MODIFICATION DE ELAPL4 R. PIERROT CEBTP SEPT 1988
C  ------------  LES CONSTANTES DE PLASTICITE PEUVENT VARIER PAR
C                SOUS DOMAINE
C  ...................................................................
      DOUBLE PRECISION SIGMA,XK,DCPLAS,RTEST,TAU,DNORM,TEST,ALFA,CA
      DOUBLE PRECISION DCPLA1,DCPLA2
      DIMENSION NELP(*),SIGMA(*),TAU(3),DCPLAS(*),NUMSD(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(80('*')/,' ELEMENT :',I5,/,'  S11 :',D14.6,2X,'S22 :',D14.6
     &       ,2X,'S12 :',D14.6)
  101 FORMAT(' CRITERE DE PLASTICITE     :',D14.6)
  102 FORMAT(/1X,71('-')/' |',16X,'TABLEAU DES',I5,2X,
     & 'ELEMENTS PLASTIQUES',16X,'|'/1X,71('-')/(' |',10(I5,1X,'|')))
  103 FORMAT(/1X,78('+')/' DERNIERES CONTRAINTES : '/1X,78('+'))
  104 FORMAT(1X,71('-')/)
  105 FORMAT(/' IL N''Y A PAS D''ELEMENTS PLASTIQUES'/)
C
      IF(IMPRE.GT.0) WRITE (IMPRIM,103)
      IELP    = 1
      NP      = 0
      NELP(1) = 0
C
      DO 6 IEL = 1,NE
      NUSDD=NUMSD(IEL)
      IF ( IOPLAS .EQ. 1 ) THEN
         XK=DCPLAS(NUSDD)
      ELSE
         DCPLA1=DCPLAS(2*NUSDD-1)
         DCPLA2=DCPLAS(2*NUSDD)
         ALFA=2.D+00*DSIN(DCPLA2)/(3.D+00-DSIN(DCPLA2))
         CA  =6.D+00*DCPLA1*DCOS(DCPLA2)/(3.D+00-DSIN(DCPLA2))
      END IF
C
         KZ=3*(IEL-1)
         DO 7 K=1,3
            TAU(K)=SIGMA(KZ+K)
    7    CONTINUE
C
         IF ( IOPLAS .EQ. 1 ) THEN
           DNORM=TAU(1)**2+TAU(2)**2-TAU(1)*TAU(2)+3.D+00*TAU(3)**2
            RTEST=XK**2
         ELSE
            DNORM=DSQRT(TAU(1)**2+TAU(2)**2-TAU(1)*TAU(2)+3.D+00*
     &            TAU(3)**2)+ALFA*(TAU(1)+TAU(2))
            RTEST=CA
         END IF
C
         TEST=DNORM-RTEST
         RTEST=DABS(TEST)/DABS(RTEST)
         IF(RTEST.GT.1.D-06) GOTO 5
         NELP(IELP)=IEL
         NP=IELP
         IELP=IELP+1
    5    CONTINUE
         IF(IMPRE.LT.5) GOTO 6
         IF(IMPRE.LE.5.AND.IEL.GT.10) GOTO 6
         WRITE (IMPRIM,100) IEL,(TAU(K),K=1,3)
         WRITE (IMPRIM,101) TEST
    6 CONTINUE
      IF ( NP .EQ. 0 ) THEN
         WRITE (IMPRIM,105)
         RETURN
      END IF
      IF ( IMPRE .EQ. 0 ) RETURN
      WRITE (IMPRIM,102) NP,(NELP(K),K=1,NP)
      WRITE (IMPRIM,104)
      END
