      SUBROUTINE COMN54(NOP5,COORD,EPS,LIST,NS2,NOP,NS3,NS,NE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : ' COMPRESSER ' NOP5 ET COORD
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C   NOP5,COORD : LES TABLEAUX NOP5 ET NOP4 ( S.D. NOPO )
C   EPS        : PRECISION POUR LA COMPARAISON DES COORDONNEES
C   LIST       : TABLEAU A DIMENSIONNER ( CONTIENDRA LES DOUBLES )
C   NS2        : NUMERO DU PREMIER SOMMET CONDENSABLE
C   NOP        : NUMERO DU DERNIER SOMMET CONDENSABLE
C   NS3        : NUMERO DU PREMIER SOMMET FIXE
C   NE         : NOMBRE D ELEMENTS A TRAITER
C  OUT :
C  ---
C   NS         : NOMBRE DE SOMMETS APRES TRAITEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE . INRIA . 1983
C  ...................................................................
      DIMENSION NOP5(14,*),COORD(2,*),LIST(*),NPO(3)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NSDFR(28),LONREE,IMPRE,IFILL(3)
  100 FORMAT(' LES COUPLES DE SOMMETS IDENTIQUES AVANT COMPRESSION :'
     +   /5(' ',I6,' ET ',I6,'  ; ' ))
      EPS2 = EPS * EPS
      NS1 = -1
      DO 7 I=NS2,NOP
         X   = COORD(1,I)
         Y   = COORD(2,I)
         NS4 = I - 1
         IF ( NS3 -NS4 ) 1,1,7
C
C       TEST SUR LES DISTANCES EN CES SOMMETS
C       -------------------------------------
    1    CALL SOMMIN(X,Y,I,NS2,NOP,COORD,DISMI1,NSMIN1)
         CALL SOMMIN(X,Y,I,NS3,NS4,COORD,DISMI2,NSMIN2)
C
C       LES NOEUDS LES PLUS PROCHES SONT ILS IDENTIQUES ?
C       -------------------------------------------------
         IF ( NSMIN1 - NSMIN2 ) 5,2,5
C       OUI
C DISMI1=DISTANCE DE NSMIN2 AU PLUS PROCHE VOISIN DIFFERENT DE I
C NSMIN1= NO DE CE VOISIN
C
    2    XX = COORD(1,NSMIN2)
         YY = COORD(2,NSMIN2)
         DISMI1 = ( XX-COORD(1,NS3) )**2 + ( YY-COORD(2,NS3) )**2
         NSMIN1 = NS3
         DO 4 I2=NS3,NS4
            IF ( I2 .EQ. I  .OR.  I2 .EQ. NSMIN2 ) GO TO 4
            D = ( XX-COORD(1,I2) )**2 + ( YY-COORD(2,I2) )**2
            IF ( D-DISMI1 ) 3,4,3
    3       DISMI1 = D
            NSMIN1 = I2
    4    CONTINUE
C
    5    IF ( DISMI2-EPS2*DISMI1 ) 6,6,7
    6    NS1 = NS1 + 2
         LIST(NS1) = NSMIN2
         LIST(NS1+1) = I
    7 CONTINUE
      NS1 = NS1 + 1
      ISU = NS1 / 2
      IF ( ISU .EQ. 0 ) RETURN
      IF ( IMPRE .GT. 4 ) WRITE (IMPRIM,100) (LIST(I),I=1,NS1)
C
C   REECRITURE DE NOP5 ( SUPPRESSION DES NUMEROS DOUBLES )
C   ------------------------------------------------------
      DO 30 J=1,NE
         DO 29 K=1,3
            NPO(K) = NOP5(4+K,J)
            DO 27 L=1,ISU
               IF ( NPO(K) .EQ. LIST( 2*L ) ) GO TO 28
   27       CONTINUE
            GO TO 29
   28       CONTINUE
            NEW = LIST( 2*L - 1 )
            NOP5(4+K,J) = NEW
   29    CONTINUE
   30 CONTINUE
C
      DO 33 L=1,ISU
         DO 32 J=1,NE
            DO 31 K=1,3
               NUMERO = NOP5(4+K,J) + L - 1
               IF ( NUMERO .GT. LIST( 2*L ) ) NOP5(4+K,J) =
     +                                             NOP5(4+K,J) - 1
   31       CONTINUE
   32    CONTINUE
   33 CONTINUE
C
C    COMPRESSION DU TABLEAU COORD
C    ----------------------------
      LIST( 2*ISU + 2 ) = NS + 1
      DO 36 I=1,ISU
         NS1 = LIST( 2*I     ) + 1
         NS2 = LIST( 2*I + 2 ) - 1
         DO 35 I1=NS1,NS2
            COORD(2,I1-I) = COORD(2,I1)
            COORD(1,I1-I) = COORD(1,I1)
   35    CONTINUE
   36 CONTINUE
         NS = NS - ISU
      END
