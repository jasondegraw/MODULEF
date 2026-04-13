      SUBROUTINE ELNLIN(M,NFDATA,NDSD,NDIM,NNR,NBRE,NBREA,
     +                  NOPRE,IOPT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER UN DATA CONTENANT LES EFFORT ET PRESS INTERPRETEES
C  ---  ( IOPT = 0 )  ---   LES LIRE ( IOPT = 1 )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER XYZ*3,CFON*5,OUINON*4,NOMFIC*72,INTERN*2,EQUATI*64
      CHARACTER*1 CAR1
      LOGICAL ITEST,ISORT
      DIMENSION M(*),NOPRE(*)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
      COMMON /DAPRES /NDSDV,NDIMV,NNRV,NBREV
      DATA XYZ/'XYZ'/
C
      IF ( IOPT .EQ. 0 ) THEN
C
C       CREER LE DATA
C       -------------
C        ---  LES NDSD*NDIM FORCES VOLUMIQUES  ---
            NDSDV  = NDSD
            NDIMV  = NDIM
            NNRV   = NNR
            NBREV  = MAX(NBRE,99)
            NBREAV = NBREA
            WRITE(NFDATA,140) NDSDV,NDIMV,NNRV,NBRE,NBREAV
            IF (NDSD.GT.0) THEN
               DO 3 K=1,NDSD
                DO 2 J=1,NDIM
                  IF ( J .EQ. 1 ) WRITE (IMPRIM,130) J,K
                  IF ( J .NE. 1 ) WRITE (IMPRIM,131) J,K
                  WRITE (INTERN,'(I2)') K
                  IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
                  CALL LIBMAJ(EQUATI)
                  CAR1 = XYZ(J:J)
                  WRITE (NFDATA,*)'FV'// CAR1//INTERN//'(X,Y,Z)='
                  WRITE (NFDATA,150) EQUATI
    2          CONTINUE
    3         CONTINUE
            END IF
C
C       -- LES NNR* NDIM EFFORTS SURFACIQUES
            IF(NNR.GT.0) THEN
            DO 13 K=1,NNR
               DO 12 J=1,NDIM
                  IF ( J .EQ. 1 ) WRITE (IMPRIM,132) J,K
                  IF ( J .NE. 1 ) WRITE (IMPRIM,133) J,K
                  WRITE (INTERN,'(I2)') K
                  IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
                  CALL LIBMAJ(EQUATI)
                  CAR1 = XYZ(J:J)
                  WRITE (NFDATA,*)'FS'//CAR1//INTERN//'(X,Y,Z)='
                  WRITE (NFDATA,150) EQUATI
   12          CONTINUE
   13       CONTINUE
         END IF
C
C      -- LES NBRE PRESSIONS
            IF(NBRE.GT.0) THEN
 1          CONTINUE
            WRITE (IMPRIM,125) NBRE,NBRE
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 1
            ISEQ = 0
            IF ( ITEST ) THEN
               ISEQ = 1
            END IF
            WRITE(IMPRIM,134)
            DO 23 K=1,NBRE
                  IF ( ISEQ .EQ. 1 ) THEN
                    NOPRE(K) = K
                  ELSE
                    WRITE (IMPRIM,1350) K
                    CALL LIBENT(NOPRE(K))
                  END IF
                  WRITE (IMPRIM,145) K,NOPRE(K)
                  WRITE(INTERN,'(I2)') NOPRE(K)
                  IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
                  CALL LIBMAJ(EQUATI)
                  WRITE (NFDATA,*)'PRE'//INTERN//'(X,Y,Z)='
                  WRITE (NFDATA,150) EQUATI
   23       CONTINUE
         END IF
C
C     --- LES NBREA DIRECTIONS
            IF (NBREA.GT.0) THEN
            DO 31 K=1,NBREA
               DO 21 J=1,NDIM
                  IF ( J .EQ. 1 ) WRITE (IMPRIM,136) J,K
                  IF ( J .NE. 1 ) WRITE (IMPRIM,137) J,K
                  WRITE (INTERN,'(I2)') K
                  IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
                  CALL LIBMAJ(EQUATI)
                  CAR1 = XYZ(J:J)
                  WRITE (NFDATA,*)'DI'// CAR1//INTERN//'(X,Y,Z)='
                  WRITE (NFDATA,150) EQUATI
   21          CONTINUE
   31       CONTINUE
         END IF
         WRITE (NFDATA,160)
      ELSE
C
C    L'INTERPRETER
C    -------------
         CALL LIBENT(NDSDV)
         CALL LIBENT(NDIMV)
         CALL LIBENT(NNRV)
         CALL LIBENT(NBREV)
         IF(NBREV.NE.0)  NBREV=MAX(NBREV,99)
         CALL LIBENT(NBREAV)
         LCOU  = NDIMV*(NNRV+NDSDV+NBREAV)+NBREV
         NDSD  = NDSDV
         NDIM  = NDIMV
         NNR   = NNRV
         NBRE  = NBREV
         NBREA = NBREAV
          CALL FONINI(M,500+100*LCOU,ICODE)
         NCOU  = ICHAR4(':COU')
         CALL READRE(1,':COU',IACOU,LCOU,M,IRET)
         DO 99 IN=1,LCOU
            M(IACOU+IN-1)=-1
99       CONTINUE
    5    CONTINUE
         CALL FONDEF(M,CFON,IFON,ICODE)
         IF ( ICODE ) 7,6,5
    6    JJ = INDEX('VSRI',CFON(2:2))
         IF(JJ.EQ.0) GO TO 5
         IF(JJ.LT.3) THEN
              J=INDEX('XYZ',CFON(3:3))
              IF(J.EQ.0)GO TO 5
              READ(CFON(4:5),'(I2)')K
              M(IACOU+NDIMV*((JJ-1)*NDSDV+K-1)+J-1)=IFON
         ELSE IF (JJ .EQ. 3) THEN
              READ(CFON(4:5),'(I2)')J
              M(IACOU+NDIMV*(NDSDV+NNRV)+J-1)=IFON
         ELSE
              J=INDEX('XYZ',CFON(3:3))
              IF(J.EQ.0)GO TO 5
              READ(CFON(4:5),'(I2)')K
              M(IACOU+NDIMV*(NDSDV+NNRV)+NBREV+(K-1)*NDIMV+J-1)=IFON
         END IF
         GO TO 5
    7    CONTINUE
      END IF
C
C 125 FORMAT(' THE ',I6,' CURVES ARE NUMBERED FROM 1 TO ',I6,           #GB
C    +       ' (YES-NO) ?')                                             #GB
C 130 FORMAT(' ** ENTER THE FORCE F(X,Y,Z) ENDING WITH ;'/              #GB
C    +       '    FOR THE COMPONENT  : ',I6,' ON THE ',                 #GB
C    +       'SUB-DOMAIN : ',I6/                                        #GB
C    +       ' ** EXAMPLE :'' X**2 + Y -1;'''/                          #GB
C    +       '         OR :   X**2+Y-1;')                               #GB
C 131 FORMAT(' ** ENTER THE FORCE F(X,Y,Z) ENDING WITH ;'/              #GB
C    +       '    FOR THE COMPONENT  : ',I6,' ON THE ',                 #GB
C    +       'SUB-DOMAIN : ',I6)                                        #GB
C 132 FORMAT(' ** DENTER THE FORCE F(X,Y,Z) ENDING WITH ;'/             #GB
C    +       '    FOR THE COMPONENT  : ',I6,' ON THE FACE : ',I6/       #GB
C    +       ' ** EXAMPLE :'' X**2 + Y -1;'''/                          #GB
C    +       '         OR :   X**2+Y-1;')                               #GB
C 133 FORMAT(' ** ENTER THE FORCE F(X,Y,Z) ENDING WITH ;'/              #GB
C    +       '    FOR THE COMPONENT  : ',I6,' ON THE FACE : ',I6)       #GB
C 134 FORMAT(' ** ENTER THE EXPRESSION P(X,Y,Z) ENDING WITH ;'/         #GB
C    +       '    FOR THE PRESSURE '/                                   #GB
C    +       ' ** EXAMPLE :'' X**2 + Y -1;'''/                          #GB
C    +       '         OU :   X**2+Y-1;')                               #GB
C 135 FORMAT(' ** GIVE THE EXPRESSION P(X,Y,Z) ENDING WITH ;'/          #GB
C    +       '    FOR THE PRESSURE ON THE ',I6,'FACE SUBJECT TO ',      #GB
C    +       'PRESSURE : ')                                             #GB
C 136 FORMAT(' ** ENTER THE ',I6,' COMPONENTS D(X,Y,Z) OF THE VECTOR ', #GB
C    +        'OF FIBRE DIRECTIONS ON THE SUB-DOMAIN ',I6,              #GB
C    +       /'    ENDING WITH ;'/                                      #GB
C    +       ' ** EXAMPLE :'' X**2 + Y -1;'''/                          #GB
C    +       '         OR :   X**2+Y-1;')                               #GB
C 137 FORMAT(' ** ENTER THE ',I6,' COMPONENTS D(X,Y,Z) OF THE VECTOR ', #GB
C    +       ' OF FIBRE DIRECTIONS ON THE SUB-DOMAIN ',I6,              #GB
C    +       /'    ENDING WITH ;')                                      #GB
C 140 FORMAT(5I6,T41,'$NDSD,NDIM,NNR,NBRE,NBREA FOR INTERPRETATION',    #GB
C    +       ' FUNCTIONS')                                              #GB
C 145 FORMAT(' -- CURVE ',I2,' HAVING NUMBER ',I6,' :')                 #GB
C 150 FORMAT(3X,A)                                                      #GB
C 160 FORMAT('FIN')                                                     #GB
C1350 FORMAT(' CURVE NUMBER ',I6,' ?')                                  #GB
C
  125 FORMAT(' LES ',I6,' COURBES SONT NUMEROTEES DE 1 A ',I6,          #F
     +       ' (OUI-NON) ?')                                            #F
  130 FORMAT(' ** DONNER L''EFFORT F(X,Y,Z) EN FINISSANT PAR ;'/        #F
     +       '    POUR LA COMPOSANTE  : ',I6,' SUR LE SD : ',I6/        #F
     +       ' ** EXEMPLE :'' X**2 + Y -1;'''/                          #F
     +       '        OU :   X**2+Y-1;')                                #F
  131 FORMAT(' ** DONNER L''EFFORT F(X,Y,Z) EN FINISSANT PAR ;'/        #F
     +       '    POUR LA COMPOSANTE  : ',I6,' SUR LE SD : ',I6)        #F
  132 FORMAT(' ** DONNER L''EFFORT F(X,Y,Z) EN FINISSANT PAR ;'/        #F
     +       '    POUR LA COMPOSANTE  : ',I6,' SUR LA FACE : ',I6/      #F
     +       ' ** EXEMPLE :'' X**2 + Y -1;'''/                          #F
     +       '        OU :   X**2+Y-1;')                                #F
  133 FORMAT(' ** DONNER L''EFFORT F(X,Y,Z) EN FINISSANT PAR ;'/        #F
     +       '    POUR LA COMPOSANTE  : ',I6,' SUR LA FACE : ',I6)      #F
  134 FORMAT(' ** DONNER L''EXPRESSION P(X,Y,Z) EN FINISSANT PAR ;'/    #F
     +       '    POUR LA PRESSION '/                                   #F
     +       ' ** EXEMPLE :'' X**2 + Y -1;'''/                          #F
     +       '        OU :   X**2+Y-1;')                                #F
  135 FORMAT(' ** DONNER L''EXPRESSION P(X,Y,Z) EN FINISSANT PAR ;'/    #F
     +       '    POUR LA PRESSION SUR LA ',I6,'FACE SOUMISE A ',       #F
     +       'PRESSION : ')                                             #F
  136 FORMAT(' ** DONNER LA ',I6,' COMPOSANTE D(X,Y,Z) DU VECTEUR ',    #F
     +        'DIRECTEUR DES FIBRES SUR LE SD ',I6,                     #F
     +       /'    EN FINISSANT PAR ;'/                                 #F
     +       ' ** EXEMPLE :'' X**2 + Y -1;'''/                          #F
     +       '        OU :   X**2+Y-1;')                                #F
  137 FORMAT(' ** DONNER LA ',I6,' COMPOSANTE D(X,Y,Z) DU VECTEUR ',    #F
     +       ' DIRECTEUR DES FIBRES SUR LE SD ',I6,                     #F
     +       /'    EN FINISSANT PAR ;')                                 #F
  140 FORMAT(5I6,T41,'$NDSD,NDIM,NNR,NBRE,NBREA POUR FONCTIONS',        #F
     +       ' INTERPRETEES')                                           #F
  145 FORMAT(' -- COURBE ',I2,' DE NUMERO ',I6,' :')                    #F
  150 FORMAT(3X,A)                                                      #F
  160 FORMAT('FIN')                                                     #F
 1350 FORMAT(' NUMERO DE LA COURBE ',I6,' ?')                           #F
C
      END
