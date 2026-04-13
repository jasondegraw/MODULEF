      subroutine fcourb(forma,nfonc)
      character*100 forma
      integer nfonc
c
c     renvoie dans forma le format d'impression des courbes
c           en fonction de la valeur de nfonc
c
      write(forma,1)int(log10(float(nfonc)+0.0001)+1)
1     format('(1X,''COURBE'',I',i1,
     +',SP,''(X,Y)=(X'',G13.6,'')**2+(Y'',G13.6,'')**2'',/,1X,G13.6,',
     +''';   --    NUREF='',SS,I3 )' )
      return
      end
