      integer function itrprt(car,ptout,ptin,texte,ltexte,rflx,token)
      character*1 car
      character*(*) texte
      integer ptout,ptin,ltexte,rflx,token
c     doit etre appelle dans un reflexe (-1) pour interpreter le texte entre
c     comme si c'etait un clique de bouton
c    en in :
c         car   = premier caractere
c         ptout = pointeur sur un bouton outxt
c         ptin  = pointeur sur un bouton intxt
c    en out :
c       itrprt  = adresse du bouton pseudo clique ( ou 0 )
c        texte  = texte eventuellement entre
c       ltexte  = nombre de caracter du texte 'texte'
c         rflx  = numero du reflexe
c        token  = icode
      include 'boutons.ins'
      integer  ptccod
      external ptccod
c ======================================================================
      integer i
   
        itrprt=0
        rflx=0
        ltexte=0
        do i=1,nbmous
          if(car.eq.mouse(i))then  ! les caracteres renvoye par la souris  ne sont pas traites comme du texte
            return
          endif
        enddo
        if(ptout.gt.0.and.ptin.gt.0)then
          texte(1:1)=car
          ltexte=1
          call rintxt(ptin,texte,ltexte,ptout,0.,0.) ! entree de la suite des caracteres sur 'inpad' ptin
        endif
        if(ltexte.le.0)then
          itrprt=ptin   ! on pointe sur le inpad 
          return
        endif
        itrprt=ptccod(texte(1:ltexte)) ! adresse du bouton de code texte(1:ltexte), si il existe 
        if(itrprt.le.0)then
          itrprt=ptin   ! on pointe sur le inpad 
        endif
        rflx=reflx(itrprt)
        token=icode(itrprt)
        end
