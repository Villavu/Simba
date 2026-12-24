##############
Multithreading
##############

A thread runs a procedure at the same time as the rest of the script.

.. code-block::

  procedure Worker;
  begin
    WriteLn('Hello from the thread');
  end;

  var
    Thread: TThread;
  begin
    Thread := new TThread(@Worker);
    Thread.Start();
    WriteLn('Hello from the script');
    Thread.WaitFor(); // Wait until Worker has finished
  end;

Threads still running when the script ends are stopped. There is no need to free them.

See the :doc:`API </api/Threading>` for everything a thread can do.

----

Arguments and results
"""""""""""""""""""""

Arguments go after the procedure. Use a :code:`var` parameter to get a result back.

.. code-block::

  procedure Add(A, B: Integer; var Answer: Integer);
  begin
    Answer := A + B;
  end;

  var
    Thread: TThread;
    Answer: Integer;
  begin
    Thread := new TThread(@Add, 5, 10, Answer);
    Thread.Start();
    Thread.WaitFor();
    WriteLn(Answer); // 15
  end;

Only read the result after :code:`WaitFor`.

The thread writes to the variable itself, so the variable must not go out of scope before the thread has finished. This is wrong:

.. code-block::

  procedure Test;
  var
    Thread: TThread;
    Answer: Integer;
  begin
    Thread := new TThread(@Add, 5, 10, Answer);
    Thread.Start();
  end; // Answer is gone, but the thread can still write to it

The thread could then change some other variable, or crash the script. Either call :code:`WaitFor` before the end of :code:`Test`, or make :code:`Answer` a global variable.

----

Locks
"""""

If threads change the same variable, use a lock so only one does it at a time.

.. code-block::

  var
    Lock: TThreadLock;
    Count: Integer;

  procedure Worker;
  var
    I: Integer;
  begin
    for I := 1 to 1000 do
    begin
      Lock.Enter();
      Count += 1;
      Lock.Leave();
    end;
  end;

  var
    A, B: TThread;
  begin
    Lock := new TThreadLock();

    A := new TThread(@Worker);
    B := new TThread(@Worker);
    A.Start();
    B.Start();
    A.WaitFor();
    B.WaitFor();

    WriteLn(Count); // 2000
  end;

----

Stopping a thread
"""""""""""""""""

:code:`Terminate` asks a thread to stop. The procedure must check for it with :code:`CurrentThread.Terminated`.

.. code-block::

  procedure Worker;
  begin
    while not CurrentThread.Terminated do
    begin
      WriteLn('Working...');
      Sleep(500);
    end;
  end;

  var
    Thread: TThread;
  begin
    Thread := new TThread(@Worker);
    Thread.Start();
    Sleep(3000);
    Thread.Terminate();
    Thread.WaitFor();
  end;

----

Errors
""""""

An error in a thread does not stop the script or write anything. Check :code:`FatalException` after :code:`WaitFor`.

.. code-block::

  Thread.WaitFor();
  if (Thread.FatalException <> '') then
    WriteLn('Thread failed: ', Thread.FatalException);
