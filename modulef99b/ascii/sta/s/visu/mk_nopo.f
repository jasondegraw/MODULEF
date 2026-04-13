      subroutine mk_nopo(nop5,lnop5,nop2,nbs,nbe,dim,ns
     + ,typ,som,voi,flg,orig,nume,refe,reff
     + ,refs,num)
      integer lnop5,nbs,nbe,dim,ns,nop2(27)
      integer nop5(lnop5)
      integer typ(nbe),som(4,nbe),voi(4,nbe),flg(nbe)
     +      ,orig(nbe),nume(nbe),refe(nbe)
     +      ,reff(2,nbe),refs(nbs),num(nbs)
       include 'td2d.ins'
c========================================================================================
      integer nref(14),i5,i,j,k,err,nue,refff(10)
      integer mdftyp,mdfsom(8),mdfnbs,ndsde
      integer amf2ms(6)  ! correspondance aretes mdf --> arete B.D. dans tetraedre 
      integer fmf2ms(4)  ! correspondance faces mdf --> arete B.D. dans tetraedre 
      data amf2ms/1,4,2,3,5,6/
      data fmf2ms/4,2,3,1/

      i5=1
      do i=1,nbs
        num(i)=i  !numeros des points 
      enddo
      i=0
      do nue=1,nop2(5)
        i=i+1
        flg(i)=-1
        orig(i)=0
        nume(i)=nue
        do k=1,2
          reff(k,i)=0
        enddo
        call adnop5(nop5,lnop5,i5,nop2(4),ndsde,mdfnbs,mdftyp,mdfsom
     +    ,nref,err)
c        print*,i,' typ=',mdftyp,' som=',(mdfsom(k),k=1,mdftyp),
c     +           ' refe=',ndsde,' nref=',(nref(k),k=1,mdftyp)
        if(err.ne.0) return                              
        if(mdftyp.eq.2)then     ! segment 
          typ(i)=segment
          refe(i)=ndsde               ! ref du segment 
          do k=1,2
            som(k,i)=mdfsom(k)
            refs(mdfsom(k))=nref(k)   ! ref des sommets 
          enddo
          j=0
          do k=3,4                    ! ref des aretes 
            j=j+1
            refff(j)=nref(k)
          enddo
          som(3,i)=som(1,i)
          call cd_reff(reff(1,i),refff)
        elseif(mdftyp.eq.3)then ! triangle 
          typ(i)=triangle
          refe(i)=ndsde                ! ref du triangle 
          do k=1,3
            som(k,i)=mdfsom(k)
            refs(mdfsom(k))=nref(k)    ! ref des sommets 
          enddo
          j=0
          do k=4,6                     ! ref des aretes 
            j=j+1
            refff(j)=nref(k)
          enddo
          call cd_reff(reff(1,i),refff)
        elseif(mdftyp.eq.4)then ! quadrangle 
          typ(i)=triangle
          refe(i)=ndsde                ! ref du quadrangle 
          do k=1,3
            som(k,i)=mdfsom(k)
            refs(mdfsom(k))=nref(k)    ! ref des sommets 
          enddo
          j=0
          do k=5,6                     ! ref des aretes 
            j=j+1
            refff(j)=nref(k)
          enddo
          refff(3)=0
          call cd_reff(reff(1,i),refff)
          call setbit(1,flg(i),oui)
          call setbit(2,flg(i),oui)
          call setbit(3,flg(i),non)

          i=i+1
          orig(i)=0
          nume(i)=nue
          refe(i)=ndsde                  ! ref du quadrangle 
          typ(i)=triangle
          som(1,i)=mdfsom(1)
          som(2,i)=mdfsom(3)
          som(3,i)=mdfsom(4)
          refs(som(1,i))=nref(1)          ! ref des sommets 
          refs(som(2,i))=nref(3) 
          refs(som(3,i))=nref(4)  
          refff(1)     =0          ! ref des aretes 
          refff(2)     =nref(7)
          refff(3)     =nref(8)
          call cd_reff(reff(1,i),refff)
          call setbit(1,flg(i),non)
          call setbit(2,flg(i),oui)
          call setbit(3,flg(i),oui)
        elseif(mdftyp.eq.5)then ! tetraedre 
          typ(i)=tetraedre
          refe(i)=ndsde                  ! ref du tetraedre 
          do k=1,4
            som(k,i)=mdfsom(k)
            refs(mdfsom(k))=nref(k)      ! ref des sommets 
          enddo
          do k=1,6                        ! ref des aretes 
            refff(amf2ms(k))=nref(k+4)
          enddo
          do k=1,4                     ! ref des faces 
            refff(6+fmf2ms(k))=nref(k+10)
          enddo
          call cd_reff(reff(1,i),refff)
c          print*,'i=',i,'   som=',(som(k,i),k=1,4)
c          print*,'     refff=',(refff(k),k=1,10)
c          print*,'     nref=',nref
        else 
          print*,'typ inconnu:',mdftyp
        endif
      enddo
      end
