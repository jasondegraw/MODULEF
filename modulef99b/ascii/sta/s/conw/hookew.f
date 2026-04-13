      SUBROUTINE HOOKEW(M)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  CALCUL DU TENSEUR D'ELASTICITE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER M(*)
      DOUBLE PRECISION A(6,6),EPS,E1,E2,E3,G23,G13,G12,NU23,NU13,NU12,
     +          DEFPLA(3,3),CONPLA(3,3),MU,YOUNG,POISON,AS(6),DLAM(3)
    1 FORMAT(' ***  CALCUL DU TENSEUR D ELASTICITE : MATERIAU',
     +       ' ISO(ORTHO)TROPE  ***',/)
   11 FORMAT(' -->  CHOIX : 1 = ISOTROPE   ;   2 = ORTHOTROPE')
   12 FORMAT(' -->  E , NU = ? (YOUNG, POISSON)' )
    2 FORMAT(1X,' --> MODULES D YOUNG : E1 , E2 , E3 = ? ')
    3 FORMAT(1X,' --> MODULES DE CISAILLEMENT : G23 , G13 , G12 = ? ')
    4 FORMAT(1X,' --> COEF. POISSON: NU23, NU13, NU12,',
     +             '(NUIJ/EI = NUJI/EJ)')
    5 FORMAT(/,1X,76('*'),/,1X,'*',74X,'*',/,1X,'*','  E1   =',D14.6,4X,
     +       ' E2   =',D14.6,4X,' E3   =',D14.6,'  *',/,1X,'*',74X,'*',/
     +       1X,'*','  NU23 =',D14.6,4X,' NU12 =',D14.6,4X,' NU13 =',
     +       D14.6,'  *',/,1X,'*',74X,'*',/,1X,'*',
     +     '  G23  =',D14.6,4X,' G12  =',D14.6,4X,' G13  =',D14.6,'  *'
     +       ,/,1X,'*',74X,'*',/,1X,76('*'))
    6 FORMAT(/,1X,76('*'),/,1X,'*',26X,'TENSEUR D ELASTICITE ',27X
     +  ,'*',/,1X,'*',74('.'),'*',/,1X,'*',5X,'1 1',9X,'2 2',
     +  9X,'3 3',9X,'2 3',9X,'1 3',9X,'1 2',6X,'*',/,
     +  6(1X,'*',6E12.4E2,2X,'*',/),1X,76('*'))
    7 FORMAT(/,1X,76('*'),/,1X,'*',19X,'DONNEES MODULE THELAS 3D',
     +    ' ORTHOTROPE ',19X,'*',/,1X,'*',74('.'),'*',/,
     +1X,'*',T8,'E1',T21,'E2',T33,'E4',T44,'0',T58,'0',T70,'0',T77,'*',/
     + 1X,'*',T21,'E3',T33,'E5',T44,'0',T58,'0',T70,'0',T77,'*',/
     + 1X,'*',T33,'E6',T44,'0',T58,'0',T70,'0',T77,'*',/
     + 1X,'*',T44,'E7',T58,'0',T70,'0',T77,'*',/
     + 1X,'*',T58,'E8',T70,'0',T77,'*',/
     + 1X,'*',T70,'E9',T77,'*',/,1X,'*',74('.'),'*',/,1X,'*','  E1   =',
     + D14.6,4X,' E2   =',D14.6,4X,' E3   =',D14.6,'  *',/,1X,'*',
     + '  E4   =',D14.6,4X, ' E5   =',D14.6,4X,' E6   =',D14.6,'  *',/,
     + 1X,'*','  E7   =',D14.6,4X,' E8   =',D14.6,4X,' E9   =',D14.6,
     + '  *',/,1X,76('*'))
    8 FORMAT(/,1X,76('*'),/,1X,'*',14X,'DONNEES MODULE THELAS 2D',
     +    ' DEFORMATIONS PLANES ',15X,'*',/,1X,'*',74('.'),'*',/,
     + 1X,'*','  E1   =',D14.6,4X,' E2   =',D14.6,4X,' E4   =  0',11X,
     + '  *',/,1X,'*',T28,'  E3   =',D14.6,4X,' E5   =  0',11X,'  *',/,
     + 1X,'*',T53,'  E6   =',D14.6,'  *',/,1X,76('*') )
    9 FORMAT(/,1X,76('*'),/,1X,'*',15X,'DONNEES MODULE THELAS 2D',
     +    ' CONTRAINTES PLANES ',15X,'*',/,1X,'*',74('.'),'*',/,
     + 1X,'*','  E1   =',D14.6,4X,' E2   =',D14.6,4X,' E4   =  0',11X,
     + '  *',/,1X,'*',T28,'  E3   =',D14.6,4X,' E5   =  0',11X,'  *',/,
     + 1X,'*',T53,'  E6   =',D14.6,'  *',/,1X,76('*') )
C ------  LECTURE DES DONNEES
      EPS = 1.D-15
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,1)
10    WRITE(IMPRIM,11)
      CALL LIBENT(ICHOIX)
      IF(ICHOIX .EQ. 1) THEN
C ---   MATERIAU  ISOTROPE COMPRESSIBLE
        WRITE(IMPRIM,12)
        CALL LIBRDP(YOUNG)
        CALL LIBRDP(POISON)
        MU = YOUNG/(2.*(1.+POISON))
        E1  = YOUNG
        E2  = YOUNG
        E3  = YOUNG
        G12 = MU
        G13 = MU
        G23 = MU
        NU12 = POISON
        NU13 = POISON
        NU23 = POISON
      ELSEIF(ICHOIX .EQ. 2) THEN
C       --- MATERIAU ORTHOTROPE
        WRITE(IMPRIM,2)
        CALL LIBRDP(E1)
        CALL LIBRDP(E2)
        CALL LIBRDP(E3)
        WRITE(IMPRIM,3)
        CALL LIBRDP(G23)
        CALL LIBRDP(G13)
        CALL LIBRDP(G12)
        WRITE(IMPRIM,4)
        CALL LIBRDP(NU23)
        CALL LIBRDP(NU13)
        CALL LIBRDP(NU12)
      END IF
C  ---- MATRICE DE SOUPLESSE
      CALL AZEROD(6,6,1,A)
      A(1,1) = 1./E1
      A(1,2) = -NU12/E1
      A(1,3) = -NU13/E1
      A(2,2) = 1./E2
      A(2,3) = -NU23/E2
      A(3,3) = 1./E3
      A(4,4) = 1./G23
      A(5,5) = 1./G13
      A(6,6) = 1./G12
      A(2,1) = A(1,2)
      A(3,1) = A(1,3)
      A(3,2) = A(2,3)
C --- CALCUL DES VALEURS PROPRES (ELLIPTICITE)
      AS(1) = A(1,1)
      AS(2) = A(1,2)
      AS(3) = A(2,2)
      AS(4) = A(1,3)
      AS(5) = A(2,3)
      AS(6) = A(3,3)
      CALL VAM3DD(AS,DLAM,IRES)
      IF(IRES .NE. 0) THEN
         WRITE(IMPRIM,*)' HOOKEW: VALEUR PROPRE COMPLEXE'
         STOP
      END IF
      IF (DLAM(1).LE.EPS .OR. DLAM(2).LE.EPS .OR. DLAM(3).LE.EPS) THEN
        WRITE(IMPRIM,*)'***  UNE DES VALEURS PROPRES EST NEGATIVE  ***'
        WRITE(IMPRIM,*)'***  OU NULLE    ==>  REVOYEZ VOS DONNEES  ***'
        GO TO 10
      END IF
      CALL INVERD(M,M,A,6,IND,EPS)
C ---   IMPRESSIONS DES DONNEES
      WRITE(IMPRIM,5) E1,E2,E3,NU23,NU12,NU13,G23,G12,G13
      IF (IND .EQ. 0) THEN
C     --- IMPRESSIONS DE LA MATRICE
      WRITE(IMPRIM,6)((A(I,J),J=1,6),I=1,6)
      WRITE(IMPRIM,7) A(1,1),A(1,2),A(2,2),A(1,3),A(2,3),A(3,3),
     +                A(6,6),A(4,4),A(5,5)
      ELSE IF (IND .EQ. 1) THEN
        STOP 'SUBROUTINE INVERD : PIVOT NUL'
      END IF
C  ---- DEFORMATIONS PLANES // AXE X3 ( EPSI(13)=EPSI(23)=EPSI(33)=0 )
      CALL AZEROD(3,3,1,DEFPLA)
      DEFPLA(1,1) = 1./E1 - NU13/E1 * NU13*E3/E1
      DEFPLA(1,2) = -NU12/E1 - NU13/E1 * NU23*E3/E2
      DEFPLA(1,3) = 0.
      DEFPLA(2,2) = 1./E2 - NU23/E2 * NU23*E3/E2
      DEFPLA(2,3) = 0.
      DEFPLA(3,3) = 1./G12
      DEFPLA(2,1) = DEFPLA(1,2)
      DEFPLA(3,1) = DEFPLA(1,3)
      DEFPLA(3,2) = DEFPLA(2,3)
      EPS = 1.D-15
      CALL INVERD(M,M,DEFPLA,3,IND,EPS)
C    --- IMPRESSIONS DONNEES POUR MODULE THELAS
      WRITE(IMPRIM,8) DEFPLA(1,1),DEFPLA(1,2),DEFPLA(2,2),DEFPLA(3,3)
C
C  ----CONTRAINTES PLANES // AXE X3 ( SIGMA(13)=SIGMA(23)=SIGMA(33)=0 )
      CALL AZEROD(3,3,1,CONPLA)
      CONPLA(1,1) = 1./E1
      CONPLA(1,2) = -NU12/E1
      CONPLA(1,3) = 0.
      CONPLA(2,2) = 1./E2
      CONPLA(2,3) = 0.
      CONPLA(3,3) = 1./G12
      CONPLA(2,1) = CONPLA(1,2)
      CONPLA(3,1) = CONPLA(1,3)
      CONPLA(3,2) = CONPLA(2,3)
      EPS = 1.D-15
      CALL INVERD(M,M,CONPLA,3,IND,EPS)
C    --- IMPRESSIONS DONNEES POUR MODULE THELAS
      WRITE(IMPRIM,9) CONPLA(1,1),CONPLA(1,2),CONPLA(2,2),CONPLA(3,3)
      END
