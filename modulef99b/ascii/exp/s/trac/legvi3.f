      SUBROUTINE LEGVI3( POSIT,DIFFY,DIFFX,SAUTY,DIR,IOPT)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER LA LEGENDE POUR LES VITESSES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREES:
C  -------
C     POSIT(1:3) : POSITION COURANTE DU CURSEUR DA LA FENETRE
C     DIFFX,DIFFY: LES DIMENSIONS DE LA FENETRE ( NUMERO 2 )
C     SAUTY      : SAUT ENTRE DEUX LIGNES
C     IOPT       : IOPTRA(2)
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA AOUT-1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION POSIT(3),X(4),Y(4),POS(3),DIR(3)
      REAL LARG
      CHARACTER*40 TEXTE(2)
C
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
C ------ INITIALISATION
      JJ = IINFO('LANGUE')+1
C ------ PLACE DISPONIBLE
      PLACE = DIFFY - POSIT(2) - SAUTY
      POSIT(2) = POSIT(2) - 3*SAUTY
C ------ DIVISION DE CETTE PLACE POUR LES VITESSES
C      HAUT = PLACE/5.       OPTIM
C ------ LEGENDE
      WRITE ( TEXTE(1) , '(A14,G10.2)' ) ' VITESSE MAXI  : ',VALMAX
      WRITE ( TEXTE(2) , '(A14,G10.2)' ) 'MAX OF VELOCITY :',VALMAX
      CALL TRNOCA(TEXTE(JJ),27,POSIT,DIR,DIR)
      POSIT(2) = POSIT(2) - 1.3 * SAUTY
C
      WRITE ( TEXTE(1) , '(A14,G10.2)' ) ' VITESSE MINI  : ',VALMIN
      WRITE ( TEXTE(2) , '(A14,G10.2)' ) 'MIN OF VELOCITY :',VALMIN
      CALL TRNOCA(TEXTE(JJ),27,POSIT,DIR,DIR)
      POSIT(2) = POSIT(2) - 1.3 * SAUTY
C
      IF ( IOPT .LT. 0 ) THEN
         WRITE ( TEXTE(1) , '(A27)' ) ' MAILLAGE OPAQUE           '
         WRITE ( TEXTE(2) , '(A27)' ) ' OPAQUE MESH               '
      ELSE
         WRITE ( TEXTE(1) , '(A27)' ) ' MAILLAGE SEMI-TRANSPARENT '
         WRITE ( TEXTE(2) , '(A27)' ) ' SEMI-TRANSPARENT  MESH    '
      ENDIF
      CALL TRNOCA(TEXTE(JJ),27,POSIT,DIR,DIR)
      POSIT(2) = POSIT(2) - 1.3 * SAUTY
      END
