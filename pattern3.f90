! Pattern explorer | GNU Fortran | gfortran -std=f2008 -O2 pattern3.f90 -o pattern
! Enter the count, then one term per line. Use ./pattern --text for digit strings.
! No sequence catalogue and no user-defined FUNCTION procedures. The search
! constructs expressions from arithmetic operators. Intrinsics handle things
! like text, array sizes, integer conversions and memory management.
module arithmetic
  implicit none
  integer, parameter :: wide=selected_int_kind(30), maxn=256, width=128
  integer(wide), parameter :: bound=10_wide**18
  character(*), parameter :: digits='0123456789'
  ! Each reduced component is at most 10^18. Even two products added
  ! together fit in the signed wide integer. A zero denominator means invalid.
  type rational
    integer(wide) :: p=0, q=1
  end type
  type(rational), parameter :: zero=rational(0,1), one=rational(1,1), bad=rational(0,0)
contains
  subroutine reduce(a,b,r)
    integer(wide), intent(in) :: a,b
    type(rational), intent(out) :: r
    integer(wide) :: x,y,t
    r=bad
    if (b==0) return
    x=abs(a); y=abs(b)
    do while (y/=0)
      t=x-(x/y)*y
      x=y; y=t
    end do
    if (b<0) x=-x
    if (abs(a/x)>bound .or. abs(b/x)>bound) return
    r=rational(a/x,b/x)
  end subroutine

  subroutine calculate(a,op,b,r)
    type(rational), intent(in) :: a,b
    character, intent(in) :: op
    type(rational), intent(out) :: r
    integer(wide) :: u,v,x,y
    integer :: i
    r=bad
    if (a%q==0 .or. b%q==0) return
    select case(op)
    case('+')
      call reduce(a%p*b%q+b%p*a%q,a%q*b%q,r)
    case('-')
      call reduce(a%p*b%q-b%p*a%q,a%q*b%q,r)
    case('*')
      call reduce(a%p*b%p,a%q*b%q,r)
    case('/')
      call reduce(a%p*b%q,a%q*b%p,r)
    case('^')
      if (b%q/=1 .or. abs(b%p)>128) return
      if (a%p==0 .and. b%p<=0) return
      x=a%p; y=a%q
      if (b%p<0) then
        x=sign(a%q,a%p); y=abs(a%p)
      end if
      u=1; v=1
      do i=1,int(abs(b%p))
        u=u*x; v=v*y
        if (abs(u)>bound .or. v>bound) return
      end do
      r=rational(u,v)
    end select
  end subroutine

  ! Strict parser: signed integers, finite decimals, or integer fractions.
  subroutine parse(s,r)
    character(*), intent(in) :: s
    type(rational), intent(out) :: r
    integer :: i,j,k
    integer(wide) :: a,b,sgn
    logical :: decimal,frac
    r=bad
    if (len(s)==0) return
    i=1; sgn=1
    if (s(1:1)=='-') sgn=-1
    if (s(1:1)=='-' .or. s(1:1)=='+') i=2
    a=0; b=1; k=0; decimal=.false.; frac=.false.
    do while (i<=len(s))
      j=index(digits,s(i:i))-1
      if (j>=0) then
        k=k+1
        if (frac) then
          b=b*10+j
        else
          a=a*10+j
          if (decimal) b=b*10
        end if
        if (a>bound .or. b>bound) return
      else if (s(i:i)=='.' .and. .not.(decimal.or.frac)) then
        decimal=.true.
      else if (s(i:i)=='/' .and. k>0 .and. .not.(decimal.or.frac)) then
        frac=.true.; b=0; k=0
      else
        return
      end if
      i=i+1
    end do
    if (k>0) call reduce(sgn*a,b,r)
  end subroutine

  subroutine show(x,s)
    type(rational), intent(in) :: x
    character(*), intent(out) :: s
    if (x%q==0) then
      s='unavailable'
    else if (x%q==1) then
      write(s,'(i0)') x%p
    else
      write(s,'(i0,a,i0)') x%p,'/',x%q
    end if
  end subroutine
end module

module discovery
  use arithmetic
  implicit none
  integer, parameter :: capacity=18000, slots=40009, inf=100000
  character(*), parameter :: ops='^+*-/'
  type answer
    integer :: cost=inf, lag=0
    character(1024) :: rule=''
    type(rational) :: forecast=bad
  end type
  type expression
    character(150) :: label=''
  end type
contains
  ! Enumerate binary expression trees by operator count. Try each lag
  ! separately so that rules with missing initial terms pay a seed cost.
  subroutine discover(y,best,other,deep)
    type(rational), intent(in) :: y(:)
    type(answer), intent(out) :: best,other
    logical, intent(in) :: deep
    integer :: n,lag,first,last,i,j,k,level,left,right,lo(0:2),hi(0:2),used,h,idx
    integer, allocatable :: table(:)
    integer :: limit,pos,score
    integer(wide) :: hash
    type(expression), allocatable :: pool(:)
    type(rational), allocatable :: v(:,:)
    type(rational) :: z(size(y)+1)
    character(150) :: label
    character(48) :: num
    character :: op
    logical :: valid
    n=size(y); last=n+1
    best=answer(); other=answer()
    if (all(y%p==y(1)%p) .and. all(y%q==y(1)%q)) then
      call show(y(1),num)
      best=answer(0,0,num,y(1))
      return
    end if
    ! Bound the vector cache on long lists. Candidates at the last
    ! enumerated level are evaluated directly without being stored.
    allocate(pool(capacity),v(last,min(capacity,1100000/last)),table(slots))
    do lag=0,min(2,n-2)
      first=lag+1; table=0; used=0; lo(0)=1
      do i=1,5+lag
        select case(i)
        case(1)
          label='n'
          do j=first,last
            z(j)=rational(j,1)
          end do
        case(2:5)
          k=i-1
          if (i==5) k=-1
          z(first:last)=rational(k,1)
          write(label,'(i0)') k
          if (k<0) label='(-1)'
        case(6:7)
          k=i-5
          write(label,'(a,i0,a)') 'a(n-',k,')'
          z(first:last)=y(first-k:last-k)
        end select
        call keep(0)
      end do
      hi(0)=used
      limit=2
      if (deep) limit=3
      do level=1,limit
        if (10*level+11*lag>best%cost+12) exit
        if (level<3) lo(level)=used+1
        do left=0,level-1
          right=level-1-left
          do i=lo(left),hi(left)
            do j=lo(right),hi(right)
              do k=1,len(ops)
                op=ops(k:k)
                if ((op=='+' .or. op=='*') .and. i>j) cycle
                valid=.true.
                do pos=first,last
                  call calculate(v(pos,i),op,v(pos,j),z(pos))
                  if (z(pos)%q==0) then
                    valid=.false.; exit
                  end if
                  if (level==3 .and. pos<last) then
                    if (z(pos)%p/=y(pos)%p .or. z(pos)%q/=y(pos)%q) then
                      valid=.false.; exit
                    end if
                  end if
                end do
                if (.not.valid) cycle
                if (i==j .and. op=='*') then
                  label='('//trim(pool(i)%label)//'^2)'
                else
                  label='('//trim(pool(i)%label)//op//trim(pool(j)%label)//')'
                end if
                if (level==3) then
                  call consider(label,30+11*lag,z(last))
                else
                  call keep(level)
                end if
              end do
            end do
          end do
        end do
        if (level<3) hi(level)=used
      end do
    end do
  contains
    ! Hashing is only an accelerator. Compare full vectors, including
    ! the continuation, before discarding equivalent expressions.
    subroutine keep(depth)
      integer, intent(in) :: depth
      integer :: t
      hash=0
      do t=first,last
        hash=modulo(131*hash+17*z(t)%p+z(t)%q,int(slots,wide))
      end do
      h=int(hash)+1
      do while (table(h)/=0)
        idx=table(h)
        if (all(z(first:)%p==v(first:,idx)%p) .and. all(z(first:)%q==v(first:,idx)%q)) return
        h=h+1
        if (h>slots) h=1
      end do
      if (used==size(v,2)) return
      used=used+1; table(h)=used
      pool(used)=expression(label)
      v(first:,used)=z(first:)
      score=10*depth+11*lag
      if (all(z(first:n)%p==y(first:)%p) .and. all(z(first:n)%q==y(first:)%q)) then
        call consider(label,score,z(last))
      else if (score+10<=best%cost+12) then
        call affine(depth)
      end if
    end subroutine

    ! Infer free rational coefficients from two distinct outputs, then
    ! verify every observed term exactly. This allows arbitrary offsets
    ! and multipliers without enumerating a large bank of constants.
    subroutine affine(depth)
      integer, intent(in) :: depth
      integer :: t,cost
      type(rational) :: dx,dy,m,b,tmp,pred,mag
      character(48) :: ms,bs
      character(320) :: f
      do t=first+1,n
        if (z(t)%p/=z(first)%p .or. z(t)%q/=z(first)%q) exit
      end do
      if (t>n) return
      call calculate(z(t),'-',z(first),dx)
      call calculate(y(t),'-',y(first),dy)
      call calculate(dy,'/',dx,m)
      if (m%q==0 .or. m%p==0) return
      call calculate(m,'*',z(first),tmp)
      call calculate(y(first),'-',tmp,b)
      if (b%q==0) return
      cost=10*depth+11*lag
      if (m%p/=m%q) cost=cost+10
      if (b%p/=0) cost=cost+10
      if (cost>best%cost+12) return
      if (n-lag<=2 .and. (depth>0 .or. lag>0)) return
      do t=first,last
        call calculate(m,'*',z(t),tmp)
        call calculate(tmp,'+',b,pred)
        if (pred%q==0) return
        if (t<=n) then
          if (pred%p/=y(t)%p .or. pred%q/=y(t)%q) return
        end if
      end do
      f=label
      if (m%p/=m%q) then
        call show(m,ms)
        cost=cost+min(12,len_trim(ms)-1)
        if (m%p==-m%q) then
          f='-'//trim(label)
        else
          f=trim(ms)//'*'//trim(label)
        end if
      end if
      if (b%p/=0) then
        mag=rational(abs(b%p),b%q)
        call show(mag,bs)
        cost=cost+min(12,len_trim(bs)-1)
        f=trim(f)//merge(' + ',' - ',b%p>0)//trim(bs)
      end if
      call consider(f,cost,pred)
    end subroutine

    subroutine consider(f,c,pred)
      character(*), intent(in) :: f
      integer, intent(in) :: c
      type(rational), intent(in) :: pred
      type(answer) :: a
      integer :: l,t
      ! A seed must actually be referenced, or this would silently
      ! discard early counterexamples to an index-only expression.
      if (lag==1 .and. index(f,'a(n-1)')==0) return
      if (lag==2 .and. index(f,'a(n-2)')==0) return
      a=answer(c,lag,f,pred)
      ! At equal operator count, prefer a recurrence needing no separate
      ! index input over one that mixes the index and earlier terms.
      if (lag>0) then
        do t=1,len_trim(f)
          if (f(t:t)/='n') cycle
          if (t>=3) then
            if (f(t-2:t-1)=='a(') cycle
          end if
          a%cost=c+1
          exit
        end do
      end if
      l=len_trim(f)
      if (f(1:1)=='(' .and. f(l:l)==')') a%rule=f(2:l-1)
      if (a%cost<best%cost .or. (a%cost==best%cost .and. len_trim(a%rule)<len_trim(best%rule))) then
        if (pred%p/=best%forecast%p .or. pred%q/=best%forecast%q) other=best
        best=a
      else if (pred%p/=best%forecast%p .or. pred%q/=best%forecast%q) then
        if (a%cost<other%cost) other=a
      end if
    end subroutine
  end subroutine

  ! A short polynomial can be easier to read than a recurrence. Use the
  ! first entry of each forward-difference row as a Newton coefficient.
  ! Require at least one extra data point beyond the degree + 1 needed.
  subroutine polynomial(y,best)
    type(rational), intent(in) :: y(:)
    type(answer), intent(inout) :: best
    type(rational) :: row(size(y)),tmp,coef,pred,term
    character(1024) :: f
    character(100) :: factors
    character(48) :: s
    character(12) :: k
    integer :: d,i,n,cost
    integer(wide) :: fact,product
    n=size(y)
    if (n<4 .or. best%cost<=20) return
    row=y; fact=1; product=1; pred=y(1); factors=''
    call show(y(1),s); f=s
    do d=1,min(8,n-2)
      do i=1,n-d
        call calculate(row(i+1),'-',row(i),tmp)
        if (tmp%q==0) return
        row(i)=tmp
      end do
      fact=fact*d; product=product*(n+1-d)
      write(k,'(i0)') d
      factors=trim(factors)//'*(n-'//trim(k)//')'
      if (row(1)%p/=0) then
        call calculate(row(1),'/',rational(fact,1),coef)
        if (coef%q==0) return
        call calculate(coef,'*',rational(product,1),term)
        call calculate(pred,'+',term,tmp)
        if (tmp%q==0) return
        pred=tmp
        call show(rational(abs(coef%p),coef%q),s)
        f=trim(f)//merge(' + ',' - ',coef%p>0)//trim(s)//trim(factors)
      end if
      if (all(row(:n-d)%p==row(1)%p) .and. all(row(:n-d)%q==row(1)%q)) then
        cost=15*d+8
        if (cost<best%cost) best=answer(cost,0,f,pred)
        return
      end if
    end do
  end subroutine

  ! Solve for coefficients of a linear recurrence of order d. Work on
  ! ALL rows, requiring full rank and at least one surplus equation.
  subroutine linear_fit(y,d,best)
    type(rational), intent(in) :: y(:)
    integer, intent(in) :: d
    type(answer), intent(inout) :: best
    type(rational) :: mat(size(y)-d,d+1),swap(d+1),factor,t,u,pred,coeff
    integer :: rows,i,j,k,p,cost
    character(1024) :: f
    character(48) :: s
    character(12) :: lagtext
    rows=size(y)-d
    do i=1,rows
      do j=1,d
        mat(i,j)=y(i+d-j)
      end do
      mat(i,d+1)=y(i+d)
    end do
    do j=1,d
      do p=j,rows
        if (mat(p,j)%p/=0) exit
      end do
      if (p>rows) return
      swap=mat(j,:); mat(j,:)=mat(p,:); mat(p,:)=swap
      factor=mat(j,j)
      do k=j,d+1
        call calculate(mat(j,k),'/',factor,t)
        if (t%q==0) return
        mat(j,k)=t
      end do
      do i=1,rows
        if (i==j .or. mat(i,j)%p==0) cycle
        factor=mat(i,j)
        do k=j,d+1
          call calculate(factor,'*',mat(j,k),t)
          call calculate(mat(i,k),'-',t,u)
          if (u%q==0) return
          mat(i,k)=u
        end do
      end do
    end do
    if (any(mat(d+1:,d+1)%p/=0) .or. mat(d,d+1)%p==0) return
    pred=zero; f=''; cost=11*d
    do j=1,d
      coeff=mat(j,d+1)
      if (coeff%p==0) cycle
      call calculate(coeff,'*',y(size(y)+1-j),t)
      call calculate(pred,'+',t,u)
      if (u%q==0) return
      pred=u
      if (len_trim(f)>0) then
        f=trim(f)//merge('+','-',coeff%p>0)
        cost=cost+10
      else if (coeff%p<0) then
        f='-'
      end if
      if (abs(coeff%p)/=coeff%q) then
        call show(rational(abs(coeff%p),coeff%q),s)
        f=trim(f)//trim(s)//'*'
        cost=cost+9+len_trim(s)
      end if
      write(lagtext,'(a,i0,a)') 'a(n-',j,')'
      f=trim(f)//trim(lagtext)
    end do
    if (cost<best%cost) best=answer(cost,d,f,pred)
  end subroutine

  ! Print a data-specific Newton polynomial as nested products. For
  ! large coefficients or long lists fall back to the product formula.
  subroutine interpolation(y)
    type(rational), intent(in) :: y(:)
    type(rational) :: row(size(y)),c(size(y)),t
    integer :: d,i,n
    integer(wide) :: fact
    character(1400) :: f
    character(48) :: s
    character(10) :: k
    n=size(y)
    if (n<=12) then
      row=y; c(1)=y(1); fact=1
      do d=1,n-1
        fact=fact*d
        do i=1,n-d
          call calculate(row(i+1),'-',row(i),t)
          row(i)=t
        end do
        call calculate(row(1),'/',rational(fact,1),c(d+1))
      end do
      if (all(c%q/=0)) then
        call show(c(n),s); f=s
        do d=n-1,1,-1
          write(k,'(i0)') d
          call show(c(d),s)
          f=trim(s)//' + (n-'//trim(k)//')*('//trim(f)//')'
        end do
        print '(2a)','  a(n) = ',trim(f)
        return
      end if
    end if
    print '(a,i0)','  a(n) = sum over i = 1,...,m of y_i * L_i(n),  m = ',n
    print '(a)','  L_i(n) = product of (n-j)/(i-j) for j = 1,...,m with j /= i.'
    write(*,'(a)',advance='no') '  (y_1,...,y_m) = ('
    do i=1,n
      call show(y(i),s)
      if (i>1) write(*,'(a)',advance='no') ', '
      write(*,'(a)',advance='no') trim(s)
    end do
    print '(a)',')'
  end subroutine

  subroutine display_rule(a,y)
    type(answer), intent(in) :: a
    type(rational), intent(in) :: y(:)
    character(48) :: s
    integer :: i
    do i=1,a%lag
      call show(y(i),s)
      print '(a,i0,a,a)', '  a(',i,') = ',trim(s)
    end do
    if (a%lag>0) then
      print '(3a,i0)','  a(n) = ',trim(a%rule),',  n >= ',a%lag+1
    else
      print '(2a)','  a(n) = ',trim(a%rule)
    end if
    call show(a%forecast,s)
    print '(a,i0,2a)','  Possible next term a(',size(y)+1,') = ',trim(s)
  end subroutine

  subroutine report(y,deep,pred)
    type(rational), intent(in) :: y(:)
    logical, intent(in) :: deep
    type(rational), intent(out) :: pred
    type(answer) :: a,b
    integer :: i,n
    n=size(y)
    call discover(y,a,b,deep)
    call polynomial(y,a)
    do i=2,min(6,(n-1)/2)
      if (a%cost<=11*i) exit
      call linear_fit(y,i,a)
    end do
    pred=a%forecast
    if (a%cost==inf) then
      print '(a)','  Interpolation only. No compact rule found within the search limits.'
      call interpolation(y)
      print '(a)','  This polynomial reproduces the data. No prediction offered.'
      return
    end if
    call display_rule(a,y)
    if (n-a%lag<4) print '(a)','  Few examples support this rule. Try more terms.'
    if (deep .and. b%cost<inf .and. b%cost<=a%cost+16) then
      if (b%forecast%p/=pred%p .or. b%forecast%q/=pred%q) then
        print '(a)','Another fit with a different continuation'
        call display_rule(b,y)
      end if
    end if
  end subroutine
end module

! A second pass evaluates the printed formula itself. The parser accepts
! only arithmetic, integer literals, n and lagged values. It never executes
! input as code. Unary minus binds less tightly than exponentiation.
module engine
  use discovery
  implicit none
  integer,parameter :: horizon=32, ranks=5, maxperiod=8, maxcols=14
  integer :: search_depth=6, search_beam=20
  logical :: custom_search=.false.
  type model
    type(answer) :: a
    character(48) :: family=''
    character(:), allocatable :: details
    character(:), allocatable :: fills
    type(rational) :: future(horizon)=bad
    integer :: steps=0
  end type
contains
  subroutine evaluate(form,history,r)
    character(*),intent(in) :: form
    type(rational),intent(in) :: history(:)
    type(rational),intent(out) :: r
    character(len(form)+8) :: s
    integer :: i,j,used
    s=''; used=0
    do j=1,len_trim(form)
      if (form(j:j)==' ') cycle
      used=used+1; s(used:used)=form(j:j)
    end do
    i=1
    call expr(1,r)
    if (i/=used+1) r=bad
  contains
    recursive subroutine expr(minimum,x)
      integer,intent(in) :: minimum
      type(rational),intent(out) :: x
      type(rational) :: y,z
      integer :: start,prec,d
      character :: op
      x=bad
      if (i>used) return
      select case(s(i:i))
      case('0':'9')
        start=i
        do while (index(digits,s(i:i))/=0)
          i=i+1
        end do
        call parse(s(start:i-1),x)
      case('n')
        x=rational(size(history)+1,1); i=i+1
      case('a')
        if (s(i:i+3)/='a(n-') return
        i=i+4; d=0
        do while (index(digits,s(i:i))/=0)
          d=10*d+index(digits,s(i:i))-1
          if (d>size(history)) return
          i=i+1
        end do
        if (d==0 .or. s(i:i)/=')') return
        i=i+1; x=history(size(history)+1-d)
      case('(')
        i=i+1; call expr(1,x)
        if (s(i:i)/=')') then
          x=bad; return
        end if
        i=i+1
      case('-','+')
        op=s(i:i); i=i+1
        call expr(3,x)
        if (op=='-') x%p=-x%p
      case default
        return
      end select
      do while (i<=used .and. x%q/=0)
        op=s(i:i)
        select case(op)
        case('+','-')
          prec=1
        case('*','/')
          prec=2
        case('^')
          prec=4
        case default
          return
        end select
        if (prec<minimum) return
        i=i+1
        call expr(prec+merge(0,1,op=='^'),y)
        call calculate(x,op,y,z); x=z
      end do
    end subroutine
  end subroutine

  ! Recompute the entire observed sequence from just the stated seeds.
  ! Future recursive steps use predicted values, never future observations.
  subroutine replay(y,a,kind,steps,m)
    type(rational),intent(in) :: y(:)
    type(answer),intent(in) :: a
    character(*),intent(in) :: kind
    integer,intent(in) :: steps
    type(model),intent(out) :: m
    type(rational) :: hist(size(y)+steps),value
    integer :: i,n
    m=model(); n=size(y)
    if (a%cost>=inf .or. a%lag>=n) return
    hist(:a%lag)=y(:a%lag)
    do i=a%lag+1,n+steps
      call evaluate(a%rule,hist(:i-1),value)
      if (value%q==0) exit
      hist(i)=value
      if (i<=n) then
        if (value%p/=y(i)%p .or. value%q/=y(i)%q) return
      else
        m%steps=i-n; m%future(i-n)=value
      end if
    end do
    if (m%steps==0) return
    m%a=a; m%family=kind; m%a%forecast=m%future(1)
  end subroutine

  ! One representative for each distinct forecast vector. Complexity
  ! breaks ties between rules with indistinguishable continuations.
  subroutine insert(bank,m)
    type(model),intent(inout) :: bank(:)
    type(model),intent(in) :: m
    integer :: i,j,k
    if (m%a%cost>=inf) return
    k=size(bank)
    do j=1,size(bank)
      if (bank(j)%a%cost>=inf) exit
      if (allocated(m%fills).and.allocated(bank(j)%fills)) then
        if (m%fills/=bank(j)%fills) cycle
      end if
      if (all(m%future%p==bank(j)%future%p) .and. all(m%future%q==bank(j)%future%q)) then
        if (bank(j)%a%cost<=m%a%cost) return
        k=j; exit
      end if
    end do
    do i=1,k
      if (m%a%cost<bank(i)%a%cost) then
        do j=k,i+1,-1
          bank(j)=bank(j-1)
        end do
        bank(i)=m; return
      end if
    end do
  end subroutine

  ! Solve overdetermined systems over exact rationals. Only a unique
  ! coefficient vector with zero residual on every row is accepted.
  subroutine eliminate(mat,coef,ok)
    type(rational),intent(inout) :: mat(:,:)
    type(rational),intent(out) :: coef(:)
    logical,intent(out) :: ok
    integer :: i,j,k,p,n,d
    type(rational) :: swap(size(mat,2)),factor,t,u
    n=size(mat,1); d=size(coef); ok=.false.
    if (n<=d .or. any(mat%q==0)) return
    do j=1,d
      do p=j,n
        if (mat(p,j)%p/=0) exit
      end do
      if (p>n) return
      swap=mat(j,:); mat(j,:)=mat(p,:); mat(p,:)=swap
      factor=mat(j,j)
      do k=j,d+1
        call calculate(mat(j,k),'/',factor,t)
        if (t%q==0) return
        mat(j,k)=t
      end do
      do i=1,n
        if (i==j .or. mat(i,j)%p==0) cycle
        factor=mat(i,j)
        do k=j+1,d+1
          call calculate(factor,'*',mat(j,k),t)
          call calculate(mat(i,k),'-',t,u)
          if (u%q==0) return
          mat(i,k)=u
        end do
        mat(i,j)=zero
      end do
    end do
    if (any(mat(d+1:,d+1)%p/=0)) return
    coef=mat(:d,d+1); ok=.true.
  end subroutine

  subroutine add_term(f,c,factor,cost)
    character(*),intent(inout) :: f
    type(rational),intent(in) :: c
    character(*),intent(in) :: factor
    integer,intent(inout) :: cost
    character(48) :: num
    if (c%p==0) return
    if (len_trim(f)>0) then
      f=trim(f)//merge('+','-',c%p>0); cost=cost+8
    else if (c%p<0) then
      f='-'; cost=cost+1
    end if
    if (abs(c%p)/=c%q .or. len_trim(factor)==0) then
      call show(rational(abs(c%p),c%q),num)
      f=trim(f)//trim(num)
      cost=cost+min(30,2*(len_trim(num)-1))
      if (len_trim(factor)>0) then
        f=trim(f)//'*'; cost=cost+8
      end if
    end if
    f=trim(f)//trim(factor)
  end subroutine

  ! Fit a(n)*Q(n) = P_0(n) + sum P_j(n)*a(n-j).
  ! Q is monic, so clearing its denominator produces a LINEAR system.
  ! Letting each coefficient vary with n covers rational sequences,
  ! products, sums and nonconstant-coefficient recurrences in one search.
  subroutine basis(y,lag,lo,p,q,a)
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: lag,lo,p,q
    type(answer),intent(out) :: a
    type(rational),allocatable :: mat(:,:)
    type(rational) :: c(maxcols),power(0:6),x
    integer :: i,j,k,t,d,n,col,cost,rows
    logical :: ok,haslag
    character(1024) :: num,den
    character(48) :: term,tail
    a=answer(); n=size(y)-lag; d=(lag-lo+1)*(p+1)+q
    if (n<d+1 .or. d>maxcols) return
    allocate(mat(n,d+1))
    rows=0
    do t=lag+1,size(y)
      if (any(y(t-lag:t)%q==0)) cycle
      rows=rows+1; i=rows; power(0)=one
      do j=1,max(p,q)
        call calculate(power(j-1),'*',rational(t,1),power(j))
      end do
      col=0
      do j=lo,lag
        x=one
        if (j>0) x=y(t-j)
        do k=0,p
          col=col+1
          call calculate(x,'*',power(k),mat(i,col))
        end do
      end do
      do k=0,q-1
        col=col+1
        call calculate(y(t),'*',power(k),mat(i,col))
        mat(i,col)%p=-mat(i,col)%p
      end do
      call calculate(y(t),'*',power(q),mat(i,d+1))
    end do
    if (rows<d+1) return
    if (rows<d+2.and.all(y%q/=0)) return
    call eliminate(mat(:rows,:),c(:d),ok)
    if (.not.ok) return
    cost=lag*11+3; num=''; den=''; col=0; haslag=.false.
    do j=lo,lag
      tail=''
      if (j>0) write(tail,'(a,i0,a)') 'a(n-',j,')'
      do k=0,p
        col=col+1
        if (c(col)%p==0) cycle
        if (j==lag) haslag=.true.
        term=''
        if (k==1) term='n'
        if (k>=2) then
          write(term,'(a,i0)') 'n^',k
          cost=cost+8
        end if
        if (k>0 .and. j>0) then
          term=trim(term)//'*'; cost=cost+8
        end if
        term=trim(term)//trim(tail)
        call add_term(num,c(col),term,cost)
      end do
    end do
    if (.not.haslag) then
      if (lag==0 .and. p==0 .and. q==0) a=answer(0,0,'0',zero)
      return
    end if
    if (q>0) then
      term='n'
      if (q>1) then
        write(term,'(a,i0)') 'n^',q
        cost=cost+8
      end if
      den=term
      do k=0,q-1
        term=''
        if (k==1) term='n'
        if (k>1) then
          write(term,'(a,i0)') 'n^',k
          cost=cost+8
        end if
        call add_term(den,c(d-q+1+k),term,cost)
      end do
      if (len_trim(num)+len_trim(den)+5>len(a%rule)) return
      a%rule='('//trim(num)//')/('//trim(den)//')'; cost=cost+10
    else
      a%rule=num
    end if
    a%cost=cost; a%lag=lag
  end subroutine

  ! Independent subsequences share neither seeds nor fitted coefficients.
  ! Require at least four data points per branch for nonconstant splits.
  subroutine interleave(y,period,steps,m)
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: period,steps
    type(model),intent(out) :: m
    type(answer) :: a,b
    type(model) :: branch
    type(rational),allocatable :: series(:)
    integer :: j,k,i,offset,cost
    character(120) :: prefix
    character(48) :: s
    character(:),allocatable :: detail
    m=model(); detail=''; cost=20+7*period
    do j=1,period
      series=y(j::period)
      if (size(series)<4 .and. any(series%p/=series(1)%p .or. series%q/=series(1)%q)) return
      call discover(series,a,b,.false.)
      call polynomial(series,a)
      call replay(series,a,'branch',steps,branch)
      if (branch%steps==0 .or. size(series)-a%lag<2) return
      cost=cost+a%cost
      write(prefix,'(a,i0,a,i0,a,i0,a)') '    b',j,'(n) = a(',period,'*(n-1)+',j,')'
      detail=detail//trim(prefix)//new_line('a')
      do i=1,a%lag
        call show(series(i),s)
        write(prefix,'(a,i0,a,i0,a,a)') '      b',j,'(',i,') = ',trim(s)
        detail=detail//trim(prefix)//new_line('a')
      end do
      write(prefix,'(a,i0,a)') '      b',j,'(n) = '
      detail=detail//trim(prefix)//' '
      do i=1,len_trim(a%rule)
        if (a%rule(i:i)=='a') then
          detail=detail//'b'//digits(j+1:j+1)
        else
          detail=detail//a%rule(i:i)
        end if
      end do
      if (a%lag>0) then
        write(prefix,'(a,i0)') ', n >= ',a%lag+1
        detail=detail//trim(prefix)
      end if
      detail=detail//new_line('a')
      offset=j+size(series)*period-size(y)
      k=1
      do i=offset,steps,period
        if (k>branch%steps) exit
        m%future(i)=branch%future(k); k=k+1
      end do
    end do
    do i=1,steps
      if (m%future(i)%q==0) exit
      m%steps=i
    end do
    if (m%steps==0) return
    m%future(m%steps+1:)=bad
    m%a=answer(cost,0,'',m%future(1))
    m%family='Interleaved sequences'; m%details=detail
  end subroutine

  subroutine train(y,steps,bank,fast)
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: steps
    type(model),intent(out) :: bank(:)
    logical,intent(in) :: fast
    type(answer) :: a,b,c
    type(model) :: m
    integer :: lag,p,q,lo,i,n
    n=size(y); bank=model()
    call discover(y,a,b,.not.fast)
    call offer(a,'Arithmetic search')
    call offer(b,'Arithmetic search')
    if (a%cost==0) return
    c=answer(); call polynomial(y,c)
    call offer(c,'Finite differences')
    do lag=2,min(12,(n-1)/2)
      c=answer(); call linear_fit(y,lag,c)
      call offer(c,'Linear recurrence')
    end do
    if (fast) return
    do lag=0,min(3,n-3)
      do lo=0,min(lag,1)
        do p=0,merge(6,3,lag==0)
          do q=0,merge(4,2,lag==0)
            if (lag>0 .and. p==0 .and. q==0 .and. lo==1) cycle
            call basis(y,lag,lo,p,q,c)
            if (lag==0) then
              call offer(c,'Polynomial or rational expression')
            else
              call offer(c,'Recurrence with fitted coefficients')
            end if
          end do
        end do
      end do
    end do
    do i=2,min(maxperiod,n/2)
      if (20+7*i>=bank(size(bank))%a%cost) exit
      if (bank(1)%a%cost<=30 .and. n>32) exit
      call interleave(y,i,steps,m)
      call insert(bank,m)
    end do
  contains
    subroutine offer(candidate,family)
      type(answer),intent(in) :: candidate
      character(*),intent(in) :: family
      type(model) :: tested
      if (candidate%cost>=bank(size(bank))%a%cost) return
      call replay(y,candidate,family,steps,tested)
      call insert(bank,tested)
    end subroutine
  end subroutine
  ! Unknown values are absent observations. Fit only equations whose
  ! target and all lagged inputs are known. Replay over the full index
  ! range and check every observed value, including those after each gap.
  subroutine complete_series(y,steps,top)
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: steps,top
    type(rational) :: hist(size(y)+steps),value
    type(answer) :: a
    type(model) :: bank(ranks),m
    integer :: lag,p,q,lo,n,i,j
    character(48) :: s
    n=size(y)
    print '(a,i0,a,i0)','Gap search   |   Known values = ',count(y%q/=0),'   Missing = ',count(y%q==0)
    if (count(y%q/=0)<3) error stop 'Supply at least three known values.'
    do lag=0,min(6,n-2)
      if (any(y(:lag)%q==0)) exit
      do lo=0,min(lag,1)
        do p=0,merge(6,3,lag==0)
          do q=0,merge(4,2,lag==0)
            call basis(y,lag,lo,p,q,a)
            if (a%cost==inf) cycle
            hist(:lag)=y(:lag)
            do i=lag+1,n+steps
              call evaluate(a%rule,hist(:i-1),value)
              if (value%q==0) exit
              hist(i)=value
              if (i<=n) then
                if (y(i)%q/=0 .and. (y(i)%p/=value%p.or.y(i)%q/=value%q)) exit
              end if
            end do
            if (i<=n) cycle
            m=model(); m%a=a
            m%steps=i-1-n
            if (m%steps>0) then
              m%future(:m%steps)=hist(n+1:n+m%steps)
              m%a%forecast=m%future(1)
            end if
            m%fills=''
            do j=1,n
              if (y(j)%q/=0) cycle
              call show(hist(j),s)
              m%fills=m%fills//trim(s)//' '
            end do
            ! Deduplicate by both fills and the available continuation.
            call insert(bank,m)
          end do
        end do
      end do
    end do
    if (bank(1)%a%cost>=inf) then
      print '(a)','No verified fill from the available equations. Try adding more known terms.'
      return
    end if
    do j=1,top
      if (bank(j)%a%cost>=inf) exit
      print '(/,a,i0,a)','  Candidate #',j,'   |   Matches every known term'
      a=bank(j)%a
      hist(:a%lag)=y(:a%lag)
      do i=a%lag+1,n
        call evaluate(a%rule,hist(:i-1),value)
        hist(i)=value
        if (y(i)%q/=0) cycle
        call show(value,s)
        print '(a,i0,2a)','  Inferred a(',i,') = ',trim(s)
      end do
      call display_rule(a,hist(:n))
      do i=2,bank(j)%steps
        call show(bank(j)%future(i),s)
        print '(a,i0,2a)','  a(',n+i,') = ',trim(s)
      end do
    end do
  end subroutine

  subroutine explain_differences(y)
    type(rational),intent(in) :: y(:)
    type(rational) :: row(size(y)),t
    integer :: n,i,k
    character(48) :: s
    n=size(y); row=y
    print '(a)','Forward differences (up to 10 entries per row)'
    do k=1,min(6,n-1)
      write(*,'(a,i0,a)',advance='no') '  Order ',k,'   '
      do i=1,n-k
        call calculate(row(i+1),'-',row(i),t)
        if (t%q==0) then
          print '(a)','[arithmetic limit]'; return
        end if
        row(i)=t
        if (i<=10) then
          call show(t,s); write(*,'(2a)',advance='no') trim(s),'  '
        end if
      end do
      if (n-k>10) write(*,'(a)',advance='no') '... '
      if (n-k>=2 .and. all(row(:n-k)%p==row(1)%p) .and. all(row(:n-k)%q==row(1)%q)) then
        print '(a)','[constant across this row]'; exit
      end if
      print '(a)',''
    end do
  end subroutine

  ! Grow expressions in layers. A branch can be any earlier expression,
  ! rather than a template for a particular sequence. The frontier is
  ! pruned by sample correlation for speed. Acceptance is ALWAYS exact.
  subroutine expand(y,steps,bank,depth,beam,work,indexonly)
    logical,intent(in) :: indexonly
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: steps,depth,beam
    type(model),intent(inout) :: bank(:)
    integer,intent(out) :: work
    integer,parameter :: samples=10, dp=selected_real_kind(15,300)
    type node
      character(460) :: f=''
      type(rational) :: v(samples)
      real(dp) :: quality=-1
      integer :: lag=0,level=0
    end type
    type(node),allocatable :: pool(:)
    type(node) :: z
    type(rational) :: target(samples),mat(samples,4),coef(3)
    type(answer) :: a
    type(model) :: trial
    integer :: n,m,offset,level,l,r,i,j,k,t,first(0:depth),last(0:depth),cap
    integer :: used,base,firstnew,lo,hi
    real(dp) :: centered(samples),ynorm
    character :: op
    logical :: valid,ok
    n=size(y); work=0
    if (n<6) return
    ! Each pass uses a common comparison interval for its feature vectors.
    ! A rule that references no lag still has to replay from position one.
    do offset=0,merge(0,min(2,n-6),indexonly)
      if (offset>0.and.bank(1)%a%cost<=32) exit
      m=min(samples,n-offset)
      target(:m)=y(offset+1:offset+m)
      centered(:m)=real(target(:m)%p,dp)/real(target(:m)%q,dp)
      centered(:m)=centered(:m)-sum(centered(:m))/m
      ynorm=sum(centered(:m)**2)
      if (ynorm<=0) cycle
      cap=beam*depth+24
      allocate(pool(cap)); used=0
      first(0)=1; firstnew=1
      do i=1,11+offset
        z=node()
        if (i==1) then
          z%f='n'
          do j=1,m
            z%v(j)=rational(offset+j,1)
          end do
        else if (i<=11) then
          base=i-1
          if (i==11) base=-1
          write(z%f,'(i0)') base
          if (base<0) z%f='(-1)'
          z%v(:m)=rational(base,1)
        else
          z%lag=i-11
          write(z%f,'(a,i0,a)') 'a(n-',z%lag,')'
          z%v(:m)=y(offset+1-z%lag:offset+m-z%lag)
        end if
        used=used+1; pool(used)=z
      end do
      last(0)=used
      do level=1,depth
        if (level>2.and.10*level+11*offset>bank(1)%a%cost+14) exit
        first(level)=used+1; firstnew=used+1
        do l=0,level-1
          r=level-1-l
          lo=last(l); hi=last(r)
          ! Thin the cross product of large frontiers at high depth.
          if (min(l,r)>0.and.level>5) then
            lo=min(lo,first(l)+11); hi=min(hi,first(r)+11)
          end if
          do i=first(l),lo
            do j=first(r),hi
              if (len_trim(pool(i)%f)+len_trim(pool(j)%f)+3>len(z%f)) cycle
              do k=1,len(ops)
                op=ops(k:k)
                if ((op=='+' .or. op=='*').and.i>j) cycle
                if ((op=='-' .or. op=='/').and.i==j) cycle
                work=work+1; valid=.true.
                do t=1,m
                  call calculate(pool(i)%v(t),op,pool(j)%v(t),z%v(t))
                  if (z%v(t)%q==0) then
                    valid=.false.; exit
                  end if
                end do
                if (.not.valid) cycle
                call quality()
                if (z%quality<0) cycle
                if (level==1.and.offset==0) then
                  z%f='('//trim(pool(i)%f)//op//trim(pool(j)%f)//')'
                  call weighted()
                end if
                if (used-firstnew+1>=beam) then
                  if (z%quality<pool(used)%quality.and.z%quality<0.999999999_dp) cycle
                end if
                z%f='('//trim(pool(i)%f)//op//trim(pool(j)%f)//')'
                z%lag=max(pool(i)%lag,pool(j)%lag); z%level=level
                if (z%quality>=0.999999999_dp) call fit_one()
                call retain()
              end do
            end do
          end do
        end do
        last(level)=used
        if (used<firstnew) exit
        ! Solving for coefficients can replace many levels of arithmetic.
        ! Pair new expressions with earlier ones, including low-ranked
        ! powers whose contribution is small compared with the main term.
        if (level<=5 .and. n-offset>=7) then
          do i=firstnew,used
            do j=1,i-1
              if (j>=2.and.j<=11) cycle
              if (10*(pool(i)%level+pool(j)%level)+8>bank(1)%a%cost) cycle
              if (max(pool(i)%lag,pool(j)%lag)/=offset) cycle
              work=work+1
              mat(:m,1)=pool(i)%v(:m); mat(:m,2)=pool(j)%v(:m)
              mat(:m,3)=one; mat(:m,4)=target(:m)
              call eliminate(mat(:m,:),coef,ok)
              if (.not.ok) cycle
              if (any(coef(:2)%p==0)) cycle
              a=answer(); a%lag=offset; a%cost=10*(pool(i)%level+pool(j)%level)+11*offset+3
              call add_term(a%rule,coef(1),pool(i)%f,a%cost)
              call add_term(a%rule,coef(2),pool(j)%f,a%cost)
              call add_term(a%rule,coef(3),'',a%cost)
              call certify('Two generated expressions with exact weights')
            end do
          end do
        end if
      end do
      deallocate(pool)
    end do
  contains
    ! Treat an arbitrary generated feature X as one more independent
    ! column. Discover polynomial weights for X and for the intercept
    ! together. The degrees compete subject to the observed row count.
    subroutine weighted()
      type(rational) :: design(samples,samples+1),weights(samples),power(samples,0:samples)
      type(rational) :: product
      integer :: xdeg,ydeg,sz,ii,jj,kk,cost
      logical :: solved
      character(460) :: part
      character(28) :: term
      if (offset/=0.or.m<6.or.level/=1) return
      if (op/='^'.and.op/='/') return
      if (i/=1.and.j/=1) return
      if (bank(1)%a%cost<=35) return
      power(:,0)=one
      do jj=1,m-2
        do ii=1,m
          call calculate(power(ii,jj-1),'*',rational(ii,1),power(ii,jj))
        end do
      end do
      do sz=2,min(depth+2,m-2)
        do xdeg=0,sz-2
          ydeg=sz-xdeg-2
          work=work+1
          do jj=0,xdeg
            do ii=1,m
              call calculate(z%v(ii),'*',power(ii,jj),product)
              design(ii,jj+1)=product
            end do
          end do
          design(:m,xdeg+2:sz)=power(:m,:ydeg)
          design(:m,sz+1)=target(:m)
          call eliminate(design(:m,:sz+1),weights(:sz),solved)
          if (.not.solved) cycle
          if (weights(xdeg+1)%p==0) cycle
          if (ydeg>0.and.weights(sz)%p==0) cycle
          a=answer(); cost=12; part=''
          do kk=0,xdeg
            if (weights(kk+1)%p==0) cycle
            term=''
            if (kk==1) term='n'
            if (kk>1) then
              write(term,'(a,i0)') 'n^',kk
              cost=cost+9
            end if
            call add_term(part,weights(kk+1),term,cost)
          end do
          if (trim(part)=='1') then
            a%rule=z%f
          else
            a%rule='('//trim(part)//')*'//trim(z%f)
            cost=cost+8
          end if
          do kk=0,ydeg
            if (weights(kk+xdeg+2)%p==0) cycle
            term=''
            if (kk==1) term='n'
            if (kk>1) then
              write(term,'(a,i0)') 'n^',kk
              cost=cost+9
            end if
            call add_term(a%rule,weights(kk+xdeg+2),term,cost)
          end do
          a%cost=cost
          call certify('Generated expression with polynomial weights')
        end do
      end do
    end subroutine

    subroutine quality()
      real(dp) :: values(samples),vnorm,xy
      values(:m)=real(z%v(:m)%p,dp)/real(z%v(:m)%q,dp)
      values(:m)=values(:m)-sum(values(:m))/m
      vnorm=sum(values(:m)**2)
      z%quality=-1
      if (vnorm<=0) return
      xy=sum(values(:m)*centered(:m))
      z%quality=min(1._dp,(xy*xy)/(vnorm*ynorm))
    end subroutine
    subroutine retain()
      integer :: at,place,similar
      place=used+1; similar=0
      do at=firstnew,used
        if (abs(pool(at)%quality-z%quality)<1.e-13_dp) then
          if (all(z%v(:m)%p==pool(at)%v(:m)%p).and.all(z%v(:m)%q==pool(at)%v(:m)%q)) return
          similar=similar+1
          if (similar>=3) return
        end if
        if (z%quality>pool(at)%quality.and.place==used+1) place=at
      end do
      if (place>=firstnew+beam) return
      used=min(used+1,firstnew+beam-1)
      do at=used,place+1,-1
        pool(at)=pool(at-1)
      end do
      pool(place)=z
    end subroutine
    subroutine fit_one()
      if (z%lag/=offset) return
      a=answer(); a%lag=z%lag; a%cost=10*level+11*z%lag+2
      if (all(z%v(:m)%p==target(:m)%p).and.all(z%v(:m)%q==target(:m)%q)) then
        a%rule=z%f(2:len_trim(z%f)-1)
      else
        mat(:m,1)=z%v(:m); mat(:m,2)=one; mat(:m,3)=target(:m)
        call eliminate(mat(:m,:3),coef(:2),ok)
        if (.not.ok) return
        if (coef(1)%p==0) return
        call add_term(a%rule,coef(1),z%f,a%cost)
        call add_term(a%rule,coef(2),'',a%cost)
      end if
      call certify('Layered arithmetic search')
    end subroutine
    subroutine certify(kind)
      character(*),intent(in) :: kind
      if (a%cost>=bank(size(bank))%a%cost) return
      call replay(y,a,kind,steps,trial)
      if (trial%steps>0) call insert(bank,trial)
    end subroutine
  end subroutine

  ! Berlekamp-Massey over Q. Grow the number of lags when the current
  ! relation has a nonzero discrepancy. Surplus observations are required.
  ! If any exact fraction is outside the permitted range, abandon this pass.
  subroutine learn_order(y,a)
    type(rational),intent(in) :: y(:)
    type(answer),intent(out) :: a
    type(rational) :: c(0:size(y)),backup(0:size(y)),before(0:size(y))
    type(rational) :: diff,last_diff,quotient,temp,res,weight
    integer :: n,length,shift,i,j,score
    character(24) :: symbol
    a=answer(); n=size(y)
    c=zero; c(0)=one; backup=c
    length=0; shift=1; last_diff=one
    do i=1,n
      diff=y(i)
      do j=1,length
        if (c(j)%p==0) cycle
        call calculate(c(j),'*',y(i-j),temp)
        call calculate(diff,'+',temp,res)
        if (res%q==0) return
        diff=res
      end do
      if (diff%p==0) then
        shift=shift+1
        cycle
      end if
      before=c
      call calculate(diff,'/',last_diff,quotient)
      if (quotient%q==0) return
      do j=0,n-shift
        if (backup(j)%p==0) cycle
        call calculate(quotient,'*',backup(j),temp)
        call calculate(c(j+shift),'-',temp,res)
        if (res%q==0) return
        c(j+shift)=res
      end do
      if (2*length<i) then
        length=i-length; backup=before; last_diff=diff; shift=1
        if (2*length+2>n) return
      else
        shift=shift+1
      end if
    end do
    if (length==0.or.c(length)%p==0) return
    score=11*length
    do j=1,length
      if (c(j)%p==0) cycle
      if (len_trim(a%rule)+60>len(a%rule)) return
      write(symbol,'(a,i0,a)') 'a(n-',j,')'
      weight=rational(-c(j)%p,c(j)%q)
      call add_term(a%rule,weight,symbol,score)
    end do
    a%lag=length; a%cost=score
  end subroutine

  ! Invert integer powers by bisection using multiplication and order
  ! comparisons only. Stop before a product could exceed the bound.
  subroutine undo_power(value,degree,root)
    integer(wide),intent(in) :: value
    integer,intent(in) :: degree
    integer(wide),intent(out) :: root
    integer(wide) :: lo,hi,mid,acc,goal
    integer :: i
    root=bound+1
    if (value<0.and.2*(degree/2)==degree) return
    goal=abs(value)
    if (goal<=1) then
      root=value; return
    end if
    lo=1; hi=goal
    do while (lo<=hi)
      mid=(lo+hi)/2; acc=1
      do i=1,degree
        if (acc>goal/mid) then
          acc=goal+1; exit
        end if
        acc=acc*mid
      end do
      if (acc==goal) then
        root=sign(mid,value); return
      else if (acc>goal) then
        hi=mid-1
      else
        lo=mid+1
      end if
    end do
  end subroutine

  subroutine inverted(y,steps,bank,d,b,work)
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: steps,d,b
    type(model),intent(inout) :: bank(:)
    integer,intent(inout) :: work
    type(rational) :: inner(size(y))
    type(model) :: candidates(ranks),trial
    type(answer) :: a,c
    integer :: degree,i,j,evaluations
    character(12) :: exponent
    powers: do degree=2,min(d+1,12)
      do i=1,size(y)
        call undo_power(y(i)%p,degree,inner(i)%p)
        if (inner(i)%p>bound) cycle powers
        call undo_power(y(i)%q,degree,inner(i)%q)
        if (inner(i)%q>bound) cycle powers
      end do
      if (all(inner%p==y%p).and.all(inner%q==y%q)) cycle
      candidates=model()
      call discover(inner,a,c,.true.)
      if (a%lag==0) then
        call replay(inner,a,'inner',steps,trial)
        call insert(candidates,trial)
      end if
      a=answer(); call polynomial(inner,a)
      call replay(inner,a,'inner',steps,trial)
      call insert(candidates,trial)
      if (candidates(1)%a%cost>22) then
        call expand(inner,steps,candidates,max(1,d-1),b,evaluations,.true.)
        work=work+evaluations
      end if
      write(exponent,'(i0)') degree
      do j=1,ranks
        if (candidates(j)%steps==0) exit
        a=candidates(j)%a
        if (a%lag/=0.or.len_trim(a%rule)>1018) cycle
        a%rule='('//trim(a%rule)//')^'//trim(exponent)
        a%cost=a%cost+10
        call replay(y,a,'Reconstructed integer power',steps,trial)
        call insert(bank,trial)
      end do
    end do powers
  end subroutine

  ! Search with a wider frontier after each counterexample. The absolute
  ! caps keep a stream of misses from consuming unbounded time or memory.
  subroutine seek(y,steps,bank,fast,misses,verbose)
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: steps,misses
    type(model),intent(out) :: bank(:)
    logical,intent(in) :: fast,verbose
    integer :: d,b,work
    type(answer) :: adaptive
    type(model) :: order_fit
    call train(y,steps,bank,fast)
    if (fast.or.size(y)<6) return
    if (size(y)>=28.and.bank(1)%a%cost>30) then
      call learn_order(y,adaptive)
      call replay(y,adaptive,'Adaptive linear recurrence',steps,order_fit)
      call insert(bank,order_fit)
    end if
    if (bank(1)%a%cost<=30.and..not.custom_search) return
    d=min(24,search_depth+2*min(misses,4))
    b=min(96,search_beam+4*min(misses,4))
    call expand(y,steps,bank,d,b,work,.false.)
    if (bank(1)%a%cost>32) call inverted(y,steps,bank,d,b,work)
    if (verbose) print '(a,i0,a,i0,a,i0)','  Additional search   depth limit ',d,'   beam ',b,'   trials ',work
  end subroutine

  subroutine announce(m)
    type(model),intent(in) :: m
    if (m%steps==0) then
      print '(a)','  No verified forecast yet. Waiting for another observation.'
    else if (allocated(m%details)) then
      write(*,'(a)',advance='no') m%details
    else
      print '(2a)','  Active rule   a(n) = ',trim(m%a%rule)
      if (m%a%lag>0) print '(a,i0)','  Initial terms used as seeds = ',m%a%lag
    end if
  end subroutine

  ! Prefix-only validation. A prediction is committed before revealing
  ! that term. A failed rule is retired immediately. Never rescore a
  ! missed term after a replacement has been fitted to it.
  subroutine walk(y,h,fast,explain,misses)
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: h
    logical,intent(in) :: fast,explain
    integer,intent(inout) :: misses
    type(model) :: trial(1)
    type(rational) :: pending
    integer :: n,t,i,hit,wrong,skip,next
    character(48) :: s,u
    n=size(y); t=n-h; hit=0; wrong=0; skip=0
    print '(/,a,i0,a,i0)','Sequential check   |   Starting terms = ',t,'   Held out = ',h
    call seek(y(:t),h,trial,fast,misses,explain)
    call announce(trial(1)); next=1
    do i=t+1,n
      pending=bad
      if (next<=trial(1)%steps) pending=trial(1)%future(next)
      call show(pending,s); call show(y(i),u)
      write(*,'(a,i0,4a)',advance='no') '  n = ',i,'    predicted ',trim(s),'    observed ',trim(u)
      if (pending%q==0) then
        skip=skip+1
        print '(a)','    NO FORECAST'
      else if (pending%p==y(i)%p.and.pending%q==y(i)%q) then
        hit=hit+1; next=next+1
        print '(a)','    MATCH'
        cycle
      else
        wrong=wrong+1; misses=misses+1
        print '(a)','    MISS'
      end if
      print '(a,i0,a)','  Searching again using only the first ',i,' terms.'
      if (i==n) exit  ! The full search immediately below handles this case.
      call seek(y(:i),n-i,trial,fast,misses,explain)
      call announce(trial(1)); next=1
    end do
    print '(a,i0,a,i0)','  Exact matches = ',hit,' / ',h
    print '(a,i0,a,i0)','  Misses = ',wrong,'   No forecast = ',skip
  end subroutine

  subroutine analyze(y,steps,top,hold,explain,fast,misses,pending)
    integer,intent(inout) :: misses
    type(rational),intent(out) :: pending
    type(rational),intent(in) :: y(:)
    integer,intent(in) :: steps,top,hold
    logical,intent(in) :: explain,fast
    type(model) :: bank(ranks)
    integer :: n,h,i,j
    character(48) :: s
    n=size(y); h=hold
    if (h<0) h=merge(min(3,n/4),0,n>=7)
    if (h>0 .and. n-h<3) error stop 'Leave at least three terms for fitting.'
    if (h>0) call walk(y,h,fast,explain,misses)
    print '(/,a,i0,a)','Full search   |   ',n,' supplied terms'
    if (explain) call explain_differences(y)
    call seek(y,steps,bank,fast,misses,explain)
    pending=bank(1)%future(1)
    if (bank(1)%steps==0) then
      print '(a)','  Interpolation only. No compact, safe continuation found within the search limits.'
      call interpolation(y)
      print '(a)','  This polynomial reproduces the data. No prediction offered.'
      return
    end if
    do i=1,top
      if (bank(i)%steps==0) exit
      if (i>1) print '(/,a)','Another fit with a different continuation or forecast limit'
      print '(a,i0,2a,i0)','  #',i,'  '//trim(bank(i)%family),'   |   complexity ',bank(i)%a%cost
      if (allocated(bank(i)%details)) then
        write(*,'(a)',advance='no') bank(i)%details
        call show(bank(i)%future(1),s)
        print '(a,i0,2a)','  Possible next term a(',n+1,') = ',trim(s)
      else
        call display_rule(bank(i)%a,y)
        if (n-bank(i)%a%lag<4) print '(a)','  Few examples support this rule. Try more terms.'
      end if
      do j=2,bank(i)%steps
        call show(bank(i)%future(j),s)
        print '(a,i0,2a)','  a(',n+j,') = ',trim(s)
      end do
      if (bank(i)%steps<steps) print '(a)','  Stopped at an undefined operation or the exact arithmetic limit.'
    end do
    if (explain) print '(a)','Lower complexity favors shorter rules and fewer seeds. Scores are not probabilities.'
  end subroutine
end module

module strings
  use engine, only: evaluate
  use discovery
  implicit none
  character(2*width) :: text_guess
contains
  ! Find the shortest repeated block in each term by testing divisors
  ! of its byte length. The block itself can change from term to term.
  subroutine blocks(words,base,copies)
    character(*), intent(in) :: words(:)
    character(*), intent(out) :: base(:)
    type(rational), intent(out) :: copies(:)
    integer :: i,j,k,l
    do i=1,size(words)
      l=len_trim(words(i))
      do j=1,l
        if ((l/j)*j/=l) cycle
        do k=j+1,l
          if (words(i)(k:k)/=words(i)(k-j:k-j)) exit
        end do
        if (k>l) exit
      end do
      base(i)=words(i)(1:j)
      copies(i)=rational(l/j,1)
    end do
    ! A space at a block boundary cannot be represented by LEN_TRIM.
    if (any(len_trim(base)*copies%p/=len_trim(words))) then
      base=words; copies=one
    end if
  end subroutine

  ! A growing string can contain the beginning of a single byte sequence.
  subroutine prefixes(w,handled)
    character(*), intent(in) :: w(:)
    logical, intent(out) :: handled
    type(rational) :: lens(size(w)),codes(maxn),length_next,byte_next
    integer :: i,l,m,n
    character(width) :: result
    handled=.false.; n=size(w); m=len_trim(w(n))
    if (m>maxn .or. m<3 .or. n<3) return
    do i=1,n
      l=len_trim(w(i))
      if (l>m) return
      if (w(i)(1:l)/=w(n)(1:l)) return
      lens(i)=rational(l,1)
    end do
    if (any(lens(2:)%p<=lens(:n-1)%p)) return
    handled=.true.
    print '(a)','Each term is a prefix of the same byte sequence.'
    print '(a)','Prefix length by term number n'
    call report(lens,.false.,length_next)
    do i=1,m
      codes(i)=rational(iachar(w(n)(i:i)),1)
    end do
    print '(a)','Byte value by position n within that sequence'
    call report(codes(:m),.false.,byte_next)
    if (length_next%q/=1 .or. length_next%p<1 .or. length_next%p>m+1) return
    result=w(n)
    if (length_next%p==m+1) then
      if (byte_next%q/=1 .or. byte_next%p<32 .or. byte_next%p>126) return
      result(m+1:m+1)=achar(int(byte_next%p))
    end if
    text_guess=result(:int(length_next%p))
    print '(3a)','Possible next string = "',trim(text_guess),'"' 
  end subroutine

  ! Split into digit runs and individual non-digit bytes. If the rows
  ! have different structures, use byte columns padded with zero instead.
  ! Search for a deterministic parallel substitution. Each byte maps to
  ! one nonempty string, shared by all occurrences in all transitions.
  ! Re-scan known assignments, branching only when an unseen byte is met.
  ! Reject a dictionary if the last word contains an unlearned symbol.
  subroutine rewrite(w,done)
    character(*),intent(in) :: w(:)
    logical,intent(out) :: done
    character(width) :: mapping(0:127)
    character(2*width) :: proposed,saved
    character(width) :: saved_map(0:127)
    integer :: saved_len(0:127),saved_total
    integer :: lengths(0:127),freq(0:127),nodes,i,j,k,n,solutions
    logical :: ambiguous
    n=size(w); done=.false.
    if (n<4) return
    if (any(len_trim(w(2:))<len_trim(w(:n-1)))) return
    if (all(len_trim(w)==len_trim(w(1)))) return
    lengths=0; freq=0; mapping=''; nodes=0; solutions=0; ambiguous=.false.
    do i=1,n
      do j=1,len_trim(w(i))
        k=iachar(w(i)(j:j))
        if (k<32 .or. k>126) return
        if (i<n) freq(k)=freq(k)+1
      end do
    end do
    if (count(freq>0)>16 .or. any(freq==1)) return
    do j=1,len_trim(w(n))
      if (freq(iachar(w(n)(j:j)))==0) return
    end do
    call solve()
    if (solutions/=1 .or. ambiguous .or. nodes>25000) return
    done=.true.
    print '(a)','Parallel substitution   |   Replace each symbol simultaneously'
    print '(3a)','  Start with "',trim(w(1)),'"'
    do i=32,126
      if (saved_len(i)>0) print '(5a)','  "',achar(i),'" -> "',saved_map(i)(:saved_len(i)),'"'
    end do
    text_guess=saved(:saved_total)
    print '(3a)','Possible next string = "',trim(text_guess),'"' 
  contains
    recursive subroutine solve()
      integer :: row,pos,at,sym,take,room,last,k0,total
      nodes=nodes+1
      if (nodes>25000 .or. ambiguous) return
      do row=1,n-1
        at=1; last=len_trim(w(row+1))
        do pos=1,len_trim(w(row))
          sym=iachar(w(row)(pos:pos))
          room=last-at+1-(len_trim(w(row))-pos)
          if (room<1) return
          if (lengths(sym)==0) then
            do take=1,room
              lengths(sym)=take
              mapping(sym)=w(row+1)(at:at+take-1)
              call solve()
              lengths(sym)=0
              if (ambiguous .or. nodes>25000) return
            end do
            return
          end if
          take=lengths(sym)
          if (take>room) return
          if (mapping(sym)(:take)/=w(row+1)(at:at+take-1)) return
          at=at+take
        end do
        if (at/=last+1) return
      end do
      total=0; proposed=''
      do k0=1,len_trim(w(n))
        sym=iachar(w(n)(k0:k0)); take=lengths(sym)
        if (take==0 .or. total+take>len(proposed)) then
          ambiguous=.true.; return
        end if
        proposed(total+1:total+take)=mapping(sym)(:take)
        total=total+take
      end do
      if (solutions>0) then
        ambiguous=.true.; return
      end if
      saved=proposed; saved_total=total
      saved_len=lengths; saved_map=mapping; solutions=1
    end subroutine
  end subroutine

  ! Aligned runs admit independent length laws. Preserve the literal
  ! symbol at each run and infer its multiplicity from the full list.
  subroutine run_lengths(w,done)
    character(*),intent(in) :: w(:)
    logical,intent(out) :: done
    character(width) :: symbols
    character(2*width) :: out
    integer :: i,j,k,n,groups,prev,total,reps
    type(rational),allocatable :: multiplicity(:,:)
    type(answer),allocatable :: rules(:)
    type(answer) :: alt
    n=size(w); done=.false.
    if (n<3) return
    allocate(multiplicity(n,width))
    multiplicity=zero; symbols=''; groups=0
    do i=1,n
      k=0; prev=-1
      do j=1,len_trim(w(i))
        if (iachar(w(i)(j:j))<32 .or. iachar(w(i)(j:j))>126) return
        if (iachar(w(i)(j:j))/=prev) then
          k=k+1; prev=iachar(w(i)(j:j))
          if (i==1) symbols(k:k)=achar(prev)
          if (symbols(k:k)/=achar(prev)) return
        end if
        multiplicity(i,k)%p=multiplicity(i,k)%p+1
      end do
      if (i==1) groups=k
      if (groups/=k) return
    end do
    if (groups<2 .or. groups>24 .or. all(len_trim(w)==len_trim(w(1)))) return
    allocate(rules(groups)); total=0; out=''
    do j=1,groups
      call discover(multiplicity(:,j),rules(j),alt,.false.)
      if (rules(j)%forecast%q/=1 .or. rules(j)%forecast%p<1 .or. rules(j)%forecast%p>len(out)-total) return
      reps=int(rules(j)%forecast%p)
      out(total+1:total+reps)=repeat(symbols(j:j),reps)
      total=total+reps
    end do
    done=.true.
    print '(a)','Consecutive runs   |   Join the following groups in order'
    do j=1,groups
      print '(3a)','  Copies of "',symbols(j:j),'"'
      call display_rule(rules(j),multiplicity(:,j))
    end do
    text_guess=out(:total)
    print '(3a)','Possible next string = "',trim(text_guess),'"' 
  end subroutine

  ! If boundaries move, concatenate the rows and infer the byte sequence
  ! against a global index. Infer the row widths independently.
  subroutine stream_rule(w,done)
    character(*),intent(in) :: w(:)
    logical,intent(out) :: done
    type(rational) :: lens(size(w)),bytes(maxn+2*width),v
    type(answer) :: lenlaw,bytelaw,alt
    integer :: i,j,n,t,more
    character(2*width) :: result
    done=.false.; n=size(w)
    if (n<3 .or. sum(len_trim(w))>maxn .or. sum(len_trim(w))<6) return
    if (all(len_trim(w)==1)) return
    t=0
    do i=1,n
      lens(i)=rational(len_trim(w(i)),1)
      do j=1,len_trim(w(i))
        t=t+1; bytes(t)=rational(iachar(w(i)(j:j)),1)
        if (bytes(t)%p<32 .or. bytes(t)%p>126) return
      end do
    end do
    call discover(lens,lenlaw,alt,.false.)
    if (lenlaw%forecast%q/=1.or.lenlaw%forecast%p<1.or.lenlaw%forecast%p>len(result)) return
    call discover(bytes(:t),bytelaw,alt,.false.)
    if (bytelaw%cost>=inf .or. bytelaw%cost>42) return
    more=int(lenlaw%forecast%p)
    do i=1,more
      call evaluate(bytelaw%rule,bytes(:t+i-1),v)
      if (v%q/=1.or.v%p<32.or.v%p>126) return
      bytes(t+i)=v; result(i:i)=achar(int(v%p))
    end do
    print '(a)','Consecutive slices of one byte sequence'
    print '(a)','  Length at row n'
    call display_rule(lenlaw,lens)
    print '(a)','  ASCII value at global position n'
    call display_rule(bytelaw,bytes(:t))
    text_guess=result(:more)
    print '(3a)','Possible next string = "',trim(text_guess),'"' 
    done=.true.
  end subroutine

  subroutine word_rules(w,done)
    character(*),intent(in) :: w(:)
    logical,intent(out) :: done
    integer :: n,i,j,k,lag
    character(2*width) :: trial
    n=size(w); done=.false.
    if (n<3) return
    ! Search all ordered pairs of lagged words for a concatenation law.
    if (n>=5) then
      do i=1,2
        do j=1,2
          lag=max(i,j)
          do k=lag+1,n
            if (trim(w(k-i))//trim(w(k-j))/=w(k)) exit
          end do
          if (k<=n) cycle
          trial=trim(w(n+1-i))//trim(w(n+1-j))
          print '(a,i0,a,i0,a)','Word recurrence   w(n) = w(n-',i,') // w(n-',j,')'
          print '(a)','  // joins strings left to right.'
          do k=1,lag
            print '(a,i0,3a)','  w(',k,') = "',trim(w(k)),'"'
          end do
          text_guess=trim(trial)
          print '(3a)','Possible next string = "',trim(text_guess),'"' 
          done=.true.; return
        end do
      end do
    end if
    call run_lengths(w,done)
    if (done) return
    call rewrite(w,done)
    if (done) return
    call stream_rule(w,done)
  end subroutine

  subroutine text_pattern(w)
    character(*), intent(in) :: w(:)
    character(width) :: base(size(w))
    character(width*2) :: result
    character(48) :: s
    type(rational) :: copies(size(w)),times,vals(size(w)),pred
    integer :: start(size(w),width),finish(size(w),width),count(size(w))
    logical :: number(size(w),width),structured,ok,handled,as_num,padded
    integer :: i,j,k,l,n,beg,ending,cols,fieldlen,actual,outlen,code
    text_guess=''; n=size(w); times=one
    call word_rules(w,handled)
    if (handled) return
    call blocks(w,base,copies)
    if (any(copies%p>1) .and. all(len_trim(base)==len_trim(base(1)))) then
      print '(a)','Each string consists of a repeated block.'
      print '(a)','Copies of the block'
      call report(copies,.false.,times)
    else
      base=w
      call prefixes(w,handled)
      if (handled) return
    end if
    count=0; number=.false.; start=1; finish=1
    do i=1,n
      j=1; l=len_trim(base(i))
      do while (j<=l)
        count(i)=count(i)+1; k=count(i); start(i,k)=j
        number(i,k)=index(digits,base(i)(j:j))>0
        if (number(i,k)) then
          do while (j<l)
            if (index(digits,base(i)(j+1:j+1))==0) exit
            j=j+1
          end do
          if (j-start(i,k)+1>18) number(i,k)=.false.
        end if
        finish(i,k)=j; j=j+1
      end do
    end do
    cols=count(1)
    structured=all(count==cols)
    do j=1,cols
      if (any(number(:,j).neqv.number(1,j))) structured=.false.
      if (.not.number(1,j) .and. any(finish(:,j)/=start(:,j))) structured=.false.
    end do
    if (.not.structured) then
      cols=maxval(len_trim(base))
      print '(a)','Using byte columns. A zero marks a missing byte.'
    end if
    print '(a)','Read the fields from left to right. Each field uses its own a(n).'
    result=''; outlen=0
    ok=times%q==1 .and. times%p>=1 .and. times%p<=width*2
    do j=1,cols
      as_num=structured.and.number(1,j)
      fieldlen=finish(1,j)-start(1,j)+1; padded=.false.
      do i=1,n
        if (as_num) then
          beg=start(i,j); ending=finish(i,j)
          call parse(base(i)(beg:ending),vals(i))
          if (ending>beg .and. base(i)(beg:beg)=='0') padded=.true.
        else
          k=j
          if (structured) k=start(i,j)
          vals(i)=zero
          if (k<=len_trim(base(i))) vals(i)=rational(iachar(base(i)(k:k)),1)
        end if
      end do
      if (padded) then
        if (any(finish(:,j)-start(:,j)+1/=fieldlen)) then
          print '(a,i0,a)', 'Field ',j,' has inconsistent padding. Its number of digits follows.'
          call report([ (rational(finish(i,j)-start(i,j)+1,1),i=1,n) ],.false.,pred)
          if (pred%q/=1 .or. pred%p<1 .or. pred%p>width) then
            ok=.false.
          else
            fieldlen=int(pred%p)
          end if
        end if
      end if
      if (as_num) then
        print '(a,i0,a)','Field ',j,' (decimal integer)'
        if (padded) print '(a,i0)','  Left-pad with zeros to the field width. Next width if known = ',fieldlen
        call report(vals,.false.,pred)
        if (pred%q/=1 .or. pred%p<0) ok=.false.
        if (.not.ok) cycle
        call show(pred,s)
        actual=len_trim(s)
        if (padded) then
          if (fieldlen<actual) then
            ok=.false.; cycle
          end if
          if (outlen+fieldlen>len(result)) then
            ok=.false.; cycle
          end if
          result(outlen+1:outlen+fieldlen-actual)=repeat('0',fieldlen-actual)
          outlen=outlen+fieldlen-actual
        end if
        if (outlen+actual>len(result)) then
          ok=.false.; cycle
        end if
        result(outlen+1:outlen+actual)=trim(s); outlen=outlen+actual
      else
        if (all(vals%p==vals(1)%p) .and. vals(1)%p>=32 .and. vals(1)%p<=126) then
          pred=vals(1)
          print '(a,i0,3a)','Field ',j,' = "',achar(int(pred%p)),'"'
        else
          print '(a,i0,a)','Field ',j,' (byte value, ASCII for English letters)'
          call report(vals,.false.,pred)
        end if
        if (pred%q/=1 .or. pred%p<0 .or. pred%p>126) ok=.false.
        if (.not.ok) cycle
        code=int(pred%p)
        if (code==0 .and. .not.structured) cycle
        if (code<32 .or. outlen>=len(result)) then
          ok=.false.; cycle
        end if
        outlen=outlen+1; result(outlen:outlen)=achar(code)
      end if
    end do
    if (ok) then
      if (outlen*int(times%p)<=len(result) .and. outlen>0) then
        text_guess=repeat(result(:outlen),int(times%p))
        print '(3a)','Possible next string = "',trim(text_guess),'"' 
        return
      end if
    end if
    print '(a)','No complete printable prediction within the search and length limits.'
  end subroutine
end module

program pattern
  use strings
  use engine
  use iso_fortran_env, only: input_unit,output_unit,iostat_eor
  implicit none
  character(width) :: words(maxn)
  character(width+1) :: line,arg
  integer :: n,i,ios,got,steps,top,hold,argc,idx,first
  type(rational) :: y(maxn),r
  logical :: force_text,force_num,numeric,fast,explain,live,batch
  integer :: misses
  type(rational) :: pending
  live=.false.; batch=.false.; misses=0
  force_text=.false.; force_num=.false.; fast=.false.; explain=.false.
  steps=3; top=3; hold=-1; first=0
  argc=command_argument_count(); idx=1
  do while (idx<=argc)
    call get_command_argument(idx,arg,status=ios)
    if (ios/=0) error stop 'Command-line argument too long.'
    select case(arg)
    case('--text')
      force_text=.true.
    case('--numbers')
      force_num=.true.
    case('--live')
      live=.true.
    case('--batch')
      batch=.true.
    case('--depth')
      call option(search_depth,1,24); custom_search=.true.
    case('--beam')
      call option(search_beam,4,96); custom_search=.true.
    case('--fast')
      fast=.true.
    case('--explain')
      explain=.true.
    case('--next')
      call option(steps,1,horizon)
    case('--top')
      call option(top,1,ranks)
    case('--holdout')
      call option(hold,0,horizon)
    case('--')
      first=idx+1; exit
    case('--help','-h')
      print '(a)','Pattern Explorer 3  |  ./pattern [options] [term1 term2 ...]'
      print '(a)','With no terms, enter the count and one term per line.'
      print '(a)','--text       Preserve digit strings. Predict one text term.'
      print '(a)','--numbers    Strict numeric input. A ? marks a missing value.'
      print '(a)','--next N     Forecast 1..32 numeric terms (default 3).'
      print '(a)','--top K      Show up to 1..5 distinct numeric continuations (default 3).'
      print '(a)','--holdout H  Check 0..32 unseen terms, one by one. Refit on every miss.'
      print '(a)','--live       Check actual future terms from standard input until a blank line.'
      print '(a)','--batch      End after initial analysis, including in prompted mode.'
      print '(a)','--depth D    Initial extra arithmetic layers, 1..24 (default 6).'
      print '(a)','--beam B     Candidates retained per layer, 4..96 (default 20).'
      print '(a)','--explain    Show the numeric forward-difference table.'
      print '(a)','--fast       Reduce numerical search depth and skip basis fitting and splits.'
      print '(a)','--           Treat all remaining arguments as data.'
      stop
    case default
      if (arg(:2)=='--') error stop 'Unknown option. Use --help or put -- before literal strings.'
      first=idx; exit
    end select
    idx=idx+1
  end do
  if (batch.and.live) error stop 'Choose either --batch or --live.'
  if (fast.and.custom_search) error stop '--fast disables the extra search. Remove --fast or the search settings.'
  if (first==0.and..not.batch) live=.true.
  if (force_text.and.force_num) error stop 'Choose only one input mode.'
  print '(a)','PATTERN EXPLORER 3  |  Indexing starts at n = 1'
  if (first==0) then
    print '(a)','Enter one term per line. Numbers may be integers, decimals or fractions.'
    print '(a)','Use ? for a missing number or --text for digit strings. Outer spaces are trimmed.'
    write(output_unit,'(a,i0,a)',advance='no') 'How many terms (1 to ',maxn,')? '
    call get_line()
    if (verify(trim(line),digits)/=0) error stop 'Enter a positive whole number for the count.'
    call parse(trim(line),r)
    if (r%q/=1 .or. r%p<1 .or. r%p>maxn) error stop 'Count must be between 1 and 256.'
    n=int(r%p)
  else
    n=argc-first+1
    if (n<1.or.n>maxn) error stop 'Supply 1 to 256 terms.'
  end if
  numeric=.true.
  do i=1,n
    if (first==0) then
      write(output_unit,'(a,i0,a)',advance='no') 'Term ',i,': '
      call get_line()
    else
      call get_command_argument(first+i-1,line,length=got,status=ios)
      if (ios/=0.or.got>width) error stop 'Input term too long.'
      line=adjustl(line)
      if (len_trim(line)==0) error stop 'Empty input.'
    end if
    words(i)=line(:width)
    call parse(trim(words(i)),y(i))
    if (y(i)%q==0 .and. trim(words(i))/='?') then
      if (force_num) error stop 'Invalid number, zero denominator or component larger than 10^18.'
      numeric=.false.
    end if
  end do
  print '(a)', ''
  print '(a)', 'A finite list can fit infinitely many rules. Predictions are guesses.'
  if (numeric .and. .not.force_text) then
    print '(a)','Arithmetic search  |  ^ means power, * means multiplication'
    if (any(y(:n)%q==0)) then
      if (hold>0) error stop 'Use a complete series for a holdout test.'
      call complete_series(y(:n),steps,top)
      if (live) print '(a)','Live scoring requires a complete series. Re-run with confirmed values in the gaps.'
    else
      call analyze(y(:n),steps,top,hold,explain,fast,misses,pending)
      if (live) call feedback(.true.)
    end if
  else
    if (.not.force_text) print '(a)','Text mode selected. Use --numbers for strict numeric parsing.'
    if (hold>0) call check_text()
    call text_pattern(words(:n))
    if (live) call feedback(.false.)
  end if
contains
  subroutine check_text()
    integer :: j,hit,miss,skip
    character(2*width) :: pending
    hit=0; miss=0; skip=0
    if (n-hold<3) error stop 'Leave at least three strings for fitting.'
    print '(a)','Sequential string check'
    do j=n-hold+1,n
      call text_pattern(words(:j-1))
      pending=text_guess
      print '(a,i0,3a)','  Observed term ',j,' = "',trim(words(j)),'"'
      if (len_trim(pending)==0) then
        skip=skip+1; print '(a)','  NO FORECAST. Searching again.'
      else if (pending==words(j)) then
        hit=hit+1; print '(a)','  MATCH'
      else
        miss=miss+1; print '(a)','  MISS. Searching again with the new string.'
      end if
    end do
    print '(a,i0,a,i0)','  Exact matches = ',hit,' / ',hold
    print '(a,i0,a,i0)','  Misses = ',miss,'   No forecast = ',skip
    print '(a)','Full string search'
  end subroutine

  subroutine feedback(isnum)
    logical,intent(in) :: isnum
    integer :: hit,wrong,skip
    type(rational) :: observed
    logical :: known,matched
    character(48) :: s
    hit=0; wrong=0; skip=0
    print '(/,a)','Live check   |   Supply actual terms one at a time. Press Enter to finish.'
    do while (n<maxn)
      if (isnum) then
        known=pending%q/=0
        call show(pending,s)
        print '(a,i0,2a)','  Locked forecast for a(',n+1,') = ',trim(s)
      else
        known=len_trim(text_guess)>0
        if (known) print '(3a)','  Locked forecast = "',trim(text_guess),'"'
        if (.not.known) print '(a)','  No string forecast yet.'
      end if
      write(output_unit,'(a,i0,a)',advance='no') 'Actual term ',n+1,' (blank ends)? '
      flush(output_unit)
      read(input_unit,'(a)',iostat=ios) line
      if (ios/=0.or.len_trim(line)==0) exit
      if (len_trim(line)>width) then
        print '(a)','Input too long. Forecast unchanged.'; cycle
      end if
      line=adjustl(line)
      if (isnum) then
        call parse(trim(line),observed)
        if (observed%q==0) then
          print '(a)','Enter a valid number. Forecast unchanged.'; cycle
        end if
        matched=pending%p==observed%p.and.pending%q==observed%q
        y(n+1)=observed
      else
        matched=text_guess==line
      end if
      n=n+1; words(n)=line(:width)
      if (.not.known) then
        skip=skip+1
        print '(a)','NO FORECAST. Searching again with the new term.'
      else if (matched) then
        hit=hit+1; print '(a)','MATCH. Updating the search with the observed value.'
      else
        wrong=wrong+1; misses=misses+1
        print '(a)','MISS. Rejecting the previous rule and searching again.'
      end if
      print '(a,i0,a,i0,a,i0)','Live score   matches ',hit,'   misses ',wrong,'   no forecast ',skip
      if (isnum) then
        call analyze(y(:n),steps,top,0,explain,fast,misses,pending)
      else
        call text_pattern(words(:n))
      end if
    end do
    if (n==maxn) print '(a)','Reached the 256-term limit.'
    print '(a,i0,a,i0,a,i0)','Final live score   matches ',hit,'   misses ',wrong,'   no forecast ',skip
  end subroutine

  subroutine option(value,low,high)
    integer,intent(out) :: value
    integer,intent(in) :: low,high
    character(32) :: v
    type(rational) :: opt
    idx=idx+1
    if (idx>argc) error stop 'Option requires an integer value.'
    call get_command_argument(idx,v,status=ios)
    if (ios/=0.or.verify(trim(v),digits)/=0) error stop 'Option requires an unsigned integer.'
    call parse(trim(v),opt)
    if (opt%q/=1.or.opt%p<low.or.opt%p>high) error stop 'Option outside permitted range. Use --help.'
    value=int(opt%p)
  end subroutine
  subroutine get_line()
    flush(output_unit)
    line=''
    read(input_unit,'(a)',advance='no',size=got,iostat=ios) line
    if (ios/=iostat_eor .and. ios/=0) error stop 'Input ended before all terms were supplied.'
    if (got>width) error stop 'Each line must be at most 128 bytes.'
    line=adjustl(line)
    if (len_trim(line)==0) error stop 'Empty input. Supply one nonblank term per line.'
  end subroutine
end program
