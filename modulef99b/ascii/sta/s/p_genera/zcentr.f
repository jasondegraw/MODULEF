      integer function zcentr(carac,x,y,taille,drwlin)
      character*1 carac
      real x,y,taille
      external drwlin
c      trace d'un caracter centre generique
c      elle s'adresse a ceux dont le terminal ne sait pas trace un
c       caractere centre
c      cette programation n'est pas geniale
c      cette fonction peut etre utilisee dans un driver f3d ou dans
c       program utilisateur
 
c     Trace en X,Y le caracter CARAC  de taille TAILLE
c     X,Y = position du texte en C.M.
c     TAILLE = taille des caracteres en C.M.
c     DRWLIN = fonction qui trace un trait entre deux points dont les
c       coordonnees sont en C.M.
c          DRWLIN(X1,Y1,X2,Y2)
c     CARAC = caracter a trace. On reconnait les caracteres suivants
c       comme centres
c         . + * x X o O 0 ~ ^ |
c     elle renvoie 1 si elle a pu trace le caracter
c     elle renvoie 0 si elle n'a pas pu trace le caracter
 
 
      integer pt(6)
      integer n(6)
      real x1(18),y1(18),x2(18),y2(18)
      integer i,j,k,combi(3)
      real echx,echy,coefx,coefy
 
c      +   plus
      data pt(1)/1/
      data n(1)/2/
      data x1(1),y1(1),x2(1),y2(1)/0.,-0.5,0.,0.5/
      data x1(2),y1(2),x2(2),y2(2)/-0.5,0.,0.5,0./
 
c     X  croix
      data pt(2)/3/
      data n(2)/2/
      data x1(3),y1(3),x2(3),y2(3)/-0.5,-0.5,0.5,0.5/
      data x1(4),y1(4),x2(4),y2(4)/0.5,-0.5,-0.5,0.5/
 
c     O  carre
      data pt(3)/5/
      data n(3)/4/
      data x1(5),y1(5),x2(5),y2(5)/-0.5,-0.5,0.5,-0.5/
      data x1(6),y1(6),x2(6),y2(6)/0.5,-0.5,0.5,0.5/
      data x1(7),y1(7),x2(7),y2(7)/0.5,0.5,-0.5,0.5/
      data x1(8),y1(8),x2(8),y2(8)/-0.5,0.5,-0.5,-0.5/
 
c     triangle pointe en haut
      data pt(4)/9/
      data n(4)/3/
      data x1(9),y1(9),x2(9),y2(9)/-0.433,-0.25,0.433,-0.25/
      data x1(10),y1(10),x2(10),y2(10)/0.433,-0.25,0.,0.5/
      data x1(11),y1(11),x2(11),y2(11)/0.,0.5,-0.433,-0.25/
 
c     triangle pointe en bas
      data pt(5)/12/
      data n(5)/3/
      data x1(12),y1(12),x2(12),y2(12)/0.,-0.5,0.433,0.25/
      data x1(13),y1(13),x2(13),y2(13)/0.433,0.25,-0.433,0.25/
      data x1(14),y1(14),x2(14),y2(14)/-0.433,0.25,0.,-0.5/
 
c     carre tourne de 45 degres
      data pt(6)/15/
      data n(6)/4/
      data x1(15),y1(15),x2(15),y2(15)/0.,-0.5,0.5,0./
      data x1(16),y1(16),x2(16),y2(16)/0.5,0.,0.,0.5/
      data x1(17),y1(17),x2(17),y2(17)/0.,0.5,-0.5,0./
      data x1(18),y1(18),x2(18),y2(18)/-0.5,0.,0.,-0.5/
 
c      print*,'zcentr carac="',carac,'" x=',x,' y=',y,' taille=',taille
      echx=1.
      echy=1.
      combi(2)=0
      combi(3)=0
        if(carac.eq.'+')then
          combi(1)=1
        elseif(carac.eq.'X')then
          combi(1)=2
        elseif(carac.eq.'x')then
          echx=0.5
          echy=0.5
          combi(1)=2
          combi(2)=3
        elseif(carac.eq.'0')then
          combi(1)=1
          combi(2)=2
          combi(3)=3
        elseif(carac.eq.'O')then
          echx=0.8
          combi(1)=3
        elseif(carac.eq.'o')then
          echx=0.4
          echy=0.5
          combi(1)=1
          combi(2)=3
        elseif(carac.eq.'*')then
          combi(1)=1
          combi(2)=2
        elseif(carac.eq.'.')then
          echx=0.2
          echy=0.2
          combi(1)=1
          combi(2)=3
          combi(3)=6
        elseif(carac.eq.'^')then
          combi(1)=4
        elseif(carac.eq.'~')then
          combi(1)=4
          combi(2)=5
        elseif(carac.eq.'|')then
          combi(1)=5
        else
c         echec
          zcentr=0
          return
        endif
       do i=1,3
         if(combi(i).gt.0)then
           do j=1,n(combi(i))
             k=pt(combi(i))+j-1
             coefx=echx*taille
             coefy=echy*taille
             call drwlin(x+coefx*x1(k), y+coefy*y1(k)
     +                  ,x+coefx*x2(k), y+coefy*y2(k))
           enddo
         endif
       enddo
c      ok
       zcentr=1
      end
