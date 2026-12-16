--  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
------------------------------------------------------------------

--  The trusted-contract list (spec N2, AC-14; ADR-0003). This specification
--  is analysed; its body (SPARK_Mode => Off) is the only library code outside
--  the analysis and calls the Linux kernel through libc. Each subprogram
--  names its manual page and what its contract assumes. Assumptions common
--  to every subprogram:
--
--  * Global => null: a call affects only the kernel object named by its
--    descriptor, and nothing the proof sees besides its parameters.
--  * errno is read right after a failed call, before any other call, and a
--    failed call sets it to a positive value.
--  * Code = 0 means the call succeeded; otherwise Code is the errno value,
--    and a contract never excludes a failure that the manual page lists.
--  * The target is x86-64 Linux: the body lays out struct epoll_event as
--    sys/epoll.h packs it there, and rejects any other target at compile
--    time.

with Ada.Streams;
with Interfaces.C;

pragma Warnings (Off, "* is an internal GNAT unit");
pragma Warnings (Off, "use of this unit is non-portable*");
--  System.OS_Constants is used on purpose for the errno values and flags
--  (ADR-0003; sad.md §11, risk «System.OS_Constants»)

with System.OS_Constants;

pragma Warnings (On, "* is an internal GNAT unit");
pragma Warnings (On, "use of this unit is non-portable*");

with Network.Addresses;
with Network.Errors;

private package Network.Linux
  with SPARK_Mode
is
   pragma Preelaborate;

   use type Ada.Streams.Stream_Element_Offset;
   use type Interfaces.C.int;
   use type Network.Errors.Operating_System_Code;

   subtype Descriptor is Interfaces.C.int range -1 .. Interfaces.C.int'Last;
   --  A file descriptor, or No_Descriptor

   subtype Open_Descriptor is Descriptor range 0 .. Descriptor'Last;

   No_Descriptor : constant Descriptor := -1;

   In_Progress : constant := System.OS_Constants.EINPROGRESS;
   --  A non-blocking connect has started and completes later

   Try_Again : constant := System.OS_Constants.EAGAIN;
   --  A non-blocking call has nothing to do for now (EWOULDBLOCK too)

   Not_Connected : constant := System.OS_Constants.ENOTCONN;
   --  The socket is not connected, for example shutdown(2) after the kernel
   --  has closed a connection that both ends have ended

   ENFILE : constant := 23;
   --  Too many open files in the system (Linux errno.h); not defined in
   --  System.OS_Constants

   ENOSPC : constant := 28;
   --  No space left on device (Linux errno.h), reported when an epoll watch
   --  limit is hit; not defined in System.OS_Constants

   function To_Error
     (Code : Network.Errors.Operating_System_Code) return Network.Errors.Error
   is ((Kind =>
          (case Code is
             when System.OS_Constants.EADDRINUSE   =>
               Network.Errors.Address_In_Use,
             when System.OS_Constants.ECONNREFUSED => Network.Errors.Refused,
             when System.OS_Constants.ENETUNREACH
                | System.OS_Constants.EHOSTUNREACH
                | System.OS_Constants.ENETDOWN
                | System.OS_Constants.EHOSTDOWN    =>
               Network.Errors.Unreachable,
             when System.OS_Constants.ETIMEDOUT    => Network.Errors.Timed_Out,
             when System.OS_Constants.ECONNRESET
                | System.OS_Constants.EPIPE
                | System.OS_Constants.ECONNABORTED => Network.Errors.Reset,
             when System.OS_Constants.EMFILE
                | ENFILE
                | System.OS_Constants.ENOBUFS
                | System.OS_Constants.ENOMEM
                | ENOSPC                           =>
               Network.Errors.Resources_Exhausted,
             when others                           => Network.Errors.Other),
        Code => Code));
   --  The operating-system codes to Error kinds table of sad.md §8 (spec
   --  AC-09): an unrecognised code becomes Other, and the code is kept.

   function To_Optional_Error
     (Code : Network.Errors.Operating_System_Code)
      return Network.Errors.Optional_Error
   is (if Code = 0
       then Network.Errors.No_Error
       else (Is_Error => True, Value => To_Error (Code)));
   --  The result of a call that returned Code: no error for 0

   procedure Open_Socket
     (Socket : out Descriptor; Code : out Network.Errors.Operating_System_Code)
   with
     Global => null,
     Post   =>
       (if Code = 0
        then Socket in Open_Descriptor
        else Socket = No_Descriptor);
   --  socket(2) for an IPv4 TCP stream socket, non-blocking and closed on
   --  exec (AF_INET, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC), so that a
   --  child process inherits no socket and keeps no epoll watch alive.
   --  socket(2) may fail with EACCES, EAFNOSUPPORT, EINVAL, EMFILE, ENFILE,
   --  ENOBUFS, ENOMEM, EPROTONOSUPPORT. Assumes: a successful socket(2)
   --  returns a descriptor >= 0.

   procedure Bind
     (Socket  : Open_Descriptor;
      Address : Network.Addresses.Address;
      Code    : out Network.Errors.Operating_System_Code)
   with Global => null;
   --  Trusted bind(2) on an IPv4 socket. Preserve errno including EADDRINUSE.

   procedure Listen
     (Socket : Open_Descriptor;
      Code   : out Network.Errors.Operating_System_Code)
   with Global => null;
   --  Trusted listen(2). The kernel caps the requested backlog.

   procedure Accept_Peer
     (Socket   : Open_Descriptor;
      Incoming : out Descriptor;
      Remote   : out Network.Addresses.Address;
      Code     : out Network.Errors.Operating_System_Code)
   with
     Global => null,
     Post   =>
       (if Code = 0
        then Incoming in Open_Descriptor
        else Incoming = No_Descriptor);
   --  Trusted accept4(2) on a nonblocking IPv4 listener.
   --  A zero peer port cannot be represented. Close it and report EINVAL.
   --  Success yields a nonblocking close-on-exec socket and host endpoint.
   --  Try_Again means an empty queue. Other failures retain errno.

   procedure Connect
     (Socket  : Open_Descriptor;
      Address : Network.Addresses.Address;
      Code    : out Network.Errors.Operating_System_Code)
   with Global => null;
   --  connect(2) to the IPv4 Address on a non-blocking socket. Code 0: the
   --  connection is established at once; In_Progress: it completes later
   --  and Get_Pending_Error tells the outcome; any other code is a failure
   --  (connect(2) lists EACCES, EPERM, EADDRINUSE, EADDRNOTAVAIL,
   --  EAFNOSUPPORT, EAGAIN, EALREADY, EBADF, ECONNREFUSED, EFAULT, EINTR,
   --  EISCONN, ENETUNREACH, ENOTSOCK, EPROTOTYPE, ETIMEDOUT, and other codes
   --  of the protocol, such as EHOSTUNREACH). No code is excluded.

   procedure Get_Pending_Error
     (Socket  : Open_Descriptor;
      Pending : out Network.Errors.Operating_System_Code;
      Code    : out Network.Errors.Operating_System_Code)
   with Global => null, Post => (if Code /= 0 then Pending = 0);
   --  getsockopt(2) SOL_SOCKET, SO_ERROR: reads and clears the pending error
   --  of the socket, 0 if none (for a connect in progress: 0 also while it
   --  has not completed). getsockopt(2) may fail with EBADF, EFAULT, EINVAL,
   --  ENOPROTOOPT, ENOTSOCK. Assumes: a pending error is never negative.

   procedure Receive
     (Socket : Open_Descriptor;
      Data   : in out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset;
      Code   : out Network.Errors.Operating_System_Code)
   with
     Global => null,
     Pre    =>
       Data'Length > 0
       and then Data'First > Ada.Streams.Stream_Element_Offset'First,
     Post   =>
       (if Code = 0
        then Last in Data'First - 1 .. Data'Last
        else Last = Data'First - 1);
   --  recv(2) without flags into Data (Data'First .. Last). Code 0 and
   --  Last = Data'First - 1: end of input. Try_Again: no data for now. Any
   --  other code is a failure (recv(2) lists EAGAIN, EWOULDBLOCK, EBADF,
   --  ECONNREFUSED, EFAULT, EINTR, EINVAL, ENOMEM, ENOTCONN, ENOTSOCK, and
   --  pending socket errors such as ECONNRESET and ETIMEDOUT). Assumes: recv
   --  never returns more bytes than Data'Length.

   procedure Send
     (Socket : Open_Descriptor;
      Data   : Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset;
      Code   : out Network.Errors.Operating_System_Code)
   with
     Global => null,
     Pre    =>
       Data'Length > 0
       and then Data'First > Ada.Streams.Stream_Element_Offset'First,
     Post   =>
       (if Code = 0
        then Last in Data'First - 1 .. Data'Last
        else Last = Data'First - 1);
   --  send(2) with MSG_NOSIGNAL of Data; Data (Data'First .. Last) was
   --  accepted. Try_Again: no room for now. Any other code is a failure
   --  (send(2) lists EACCES, EAGAIN, EWOULDBLOCK, EALREADY, EBADF,
   --  ECONNRESET, EDESTADDRREQ, EFAULT, EINTR, EINVAL, EISCONN, EMSGSIZE,
   --  ENOBUFS, ENOMEM, ENOTCONN, ENOTSOCK, EOPNOTSUPP, EPIPE). With
   --  MSG_NOSIGNAL a write to an ended connection returns EPIPE and raises
   --  no SIGPIPE. Assumes: send never reports more bytes than Data'Length.

   type Shutdown_Direction is (Reading, Writing, Both);
   --  SHUT_RD, SHUT_WR and SHUT_RDWR

   procedure Shutdown
     (Socket    : Open_Descriptor;
      Direction : Shutdown_Direction;
      Code      : out Network.Errors.Operating_System_Code)
   with Global => null;
   --  shutdown(2). May fail with EBADF, EINVAL, ENOTCONN, ENOTSOCK. No code
   --  is excluded.

   procedure Close
     (Socket : in out Descriptor;
      Code   : out Network.Errors.Operating_System_Code)
   with
     Global => null,
     Pre    => Socket in Open_Descriptor,
     Post   => Socket = No_Descriptor;
   --  close(2). May fail with EBADF, EINTR, EIO, ENOSPC, EDQUOT; on Linux
   --  the descriptor is released even then, so it is never closed again and
   --  Socket becomes No_Descriptor in every case (close(2), «Dealing with
   --  error returns from close()»).

   type Event_Flags is mod 2**32;
   --  The events field of struct epoll_event (sys/epoll.h)

   Input_Ready : constant Event_Flags := 16#0001#;
   --  EPOLLIN

   Output_Ready : constant Event_Flags := 16#0004#;
   --  EPOLLOUT

   Error_Condition : constant Event_Flags := 16#0008#;
   --  EPOLLERR

   Hang_Up : constant Event_Flags := 16#0010#;
   --  EPOLLHUP

   Peer_Closed_Writing : constant Event_Flags := 16#2000#;
   --  EPOLLRDHUP

   type Event_Key is mod 2**64;
   --  The data field of struct epoll_event: the value given to Add_Watch

   type Event is record
      Flags : Event_Flags;
      Key   : Event_Key;
   end record;

   type Event_Array is array (Positive range <>) of Event;

   type Milliseconds is range 0 .. 2**31 - 1;
   --  The timeout of Wait; the largest value epoll_wait accepts

   procedure Create_Poll
     (Poll : out Descriptor; Code : out Network.Errors.Operating_System_Code)
   with
     Global => null,
     Post   =>
       (if Code = 0 then Poll in Open_Descriptor else Poll = No_Descriptor);
   --  epoll_create1(2) with EPOLL_CLOEXEC. May fail with EINVAL, EMFILE,
   --  ENFILE, ENOMEM. Assumes: a successful call returns a descriptor >= 0.
   --  The set is closed with Close.

   procedure Add_Watch
     (Poll      : Open_Descriptor;
      Socket    : Open_Descriptor;
      Key       : Event_Key;
      Code      : out Network.Errors.Operating_System_Code;
      Listening : Boolean := False)
   with Global => null;
   --  Listening selects level-triggered input only. Otherwise use
   --  epoll_ctl(2) EPOLL_CTL_ADD of Socket with EPOLLIN, EPOLLOUT, EPOLLRDHUP
   --  and EPOLLET (edge-triggered, ADR-0004); Wait reports Key with each of
   --  its events. May fail with EBADF, EEXIST, EINVAL, ELOOP, ENOENT, ENOMEM,
   --  ENOSPC, EPERM. No code is excluded.

   procedure Remove_Watch
     (Poll   : Open_Descriptor;
      Socket : Open_Descriptor;
      Code   : out Network.Errors.Operating_System_Code)
   with Global => null;
   --  epoll_ctl(2) EPOLL_CTL_DEL of Socket. May fail with EBADF, EINVAL,
   --  ELOOP, ENOENT, ENOMEM, EPERM. No code is excluded.

   procedure Close_Socket
     (Poll : Descriptor; Socket : in out Descriptor; Drain : Boolean)
   with
     Global => null,
     Pre    => Socket in Open_Descriptor,
     Post   => Socket = No_Descriptor;
   --  Release a socket, in this order: epoll_ctl(2) EPOLL_CTL_DEL of Socket
   --  from Poll, unless Poll is No_Descriptor; when Drain, recv(2) of the
   --  input the kernel has queued, discarded, until a read returns no bytes
   --  or Drain_Limit bytes are read; close(2) as Close does. Removing first
   --  keeps the watch from outliving close(2) while another descriptor (of
   --  a child process, for example) refers to the socket; draining keeps
   --  close(2) from sending a reset that makes the peer lose data it has not
   --  read yet (sad.md §8, §11). Failures are not reported: the descriptor
   --  is released in every case. Assumes: the three calls change nothing
   --  the proof sees besides Socket.

   Drain_Limit : constant := 256 * 1_024;
   --  The most bytes Close_Socket reads when draining, so that a peer that
   --  keeps sending cannot hold it up; input left over is discarded with a
   --  reset

   procedure Wait
     (Poll    : Open_Descriptor;
      Events  : in out Event_Array;
      Timeout : Milliseconds;
      Last    : out Natural;
      Code    : out Network.Errors.Operating_System_Code)
   with
     Global => null,
     Pre    => Events'First = 1 and Events'Length > 0,
     Post   => (if Code = 0 then Last <= Events'Last else Last = 0);
   --  epoll_wait(2) for at most Timeout milliseconds; Events (1 .. Last) are
   --  the ready events, Last = 0 when the timeout expired. May fail with
   --  EBADF, EFAULT, EINTR, EINVAL; EINTR happens after any signal handler
   --  or a stop and continue, and is never restarted. Assumes: epoll_wait
   --  never reports more events than Events'Length.

end Network.Linux;
