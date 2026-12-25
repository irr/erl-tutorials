=============
erl-tutorials
=============

.. image:: https://img.shields.io/badge/License-MITNC--1.0-blue.svg
   :target: LICENSE
   :alt: License: MITNC-1.0

About
-----
**erl-tutorials** is a set of sample codes whose main purpose is to teach and guide various aspects of *erlang programming*... 

Setup
-----

Dependencies:

  CentOS:
    sudo yum install make gcc gcc-c++ kernel-devel m4 java-1.7.0-openjdk-devel
    sudo yum install freeglut-devel wxGTK-devel openssl-devel unixODBC-devel ncurses-devel tk fop

  Ubuntu:
    sudo apt-get install freeglut3-dev libwxgtk2.8-dev g++ libssl-dev unixodbc-dev tk8.5 libncurses5-dev fop xsltproc

Compilation:

  ./configure --enable-threads --enable-smp-support --enable-kernel-poll --disable-hipe --with-ssl --enable-halfword-emulator


========
Projects
========

TS
--
* `ts <https://github.com/irr/erl-tutorials/tree/master/ts>`_ (tcp servers *README*)
 - `ts1 <https://github.com/irr/erl-tutorials/tree/master/ts/ts1>`_ (basic tcp server)
 - `ts2 <https://github.com/irr/erl-tutorials/tree/master/ts/ts2>`_ (basic tcp server using **prim_inet:async_accept** [*based on thrift_server.erl*])

WS
--
* `ws <https://github.com/irr/erl-tutorials/tree/master/ws>`_ (web services *README*)
 - `ws1 <https://github.com/irr/erl-tutorials/tree/master/ws/ws1>`_ (inets web service)

GIS
---
* `gis <https://github.com/irr/erl-tutorials/tree/master/gis>`_ (**gen_server** and **gen_fsm** *README*)


MySQL
-----
* `mysql <https://github.com/irr/erl-tutorials/tree/master/mysql>`_ (MySQL client **gen_server** *README*)


Port Driver
-----------
* `cdrv <https://github.com/irr/erl-tutorials/tree/master/cdrv>`_ (C Port Driver **gen_server** *README*)

Trader
------
* `et <https://github.com/irr/erl-tutorials/tree/master/et>`_ (Trader **gen_server** *README*)

RBT
------
* `rbt <https://github.com/irr/erl-tutorials/tree/master/rbt>`_ (RBT **rebar** *README*)

Dependencies
------------
- Erlang/OTP

Author
------
Ivan Ribeiro Rocha <ivan.ribeiro@gmail.com> 

License
-------

Released under the **MIT + NO CLAUDE License (``MITNC-1.0``, ``LicenseRef-MITNC-1.0``)** — see ``LICENSE``. Permissive MIT-style rights (use, copy, modify, merge, publish, distribute, sublicense, and/or sell, including commercial and research use) are granted to everyone except Excluded Parties as defined in Section 2 of ``LICENSE``.
