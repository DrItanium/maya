/**
 * @file
 * Frontend to maya repl (CLIPS)
 * @copyright
 * maya-app
 * Copyright (c) 2012-2023, Joshua Scoggins
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are met:
 *     * Redistributions of source code must retain the above copyright
 *       notice, this list of conditions and the following disclaimer.
 *     * Redistributions in binary form must reproduce the above copyright
 *       notice, this list of conditions and the following disclaimer in the
 *       documentation and/or other materials provided with the distribution.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
 * ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
 * WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
 * DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR
 * ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
 * (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
 * LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND
 * ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 * (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
 * SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 *
 */

#include "platform/os.h"
extern "C" {
    #include "clips/clips.h"
}
#include "electron/Environment.h"
#include <boost/program_options.hpp>
#include "fs/path.h"
#include <iostream>
#include <string>
#include <vector>
#include <list>

#if   UNIX_V || LINUX || DARWIN || UNIX_7 || WIN_GCC || WIN_MVC
#include <signal.h>
#endif

/***************************************/
/* LOCAL INTERNAL FUNCTION DEFINITIONS */
/***************************************/

#if UNIX_V || LINUX || DARWIN || UNIX_7 || WIN_GCC || WIN_MVC
   static void                    CatchCtrlC(int);
#endif

/***************************************/
/* LOCAL INTERNAL VARIABLE DEFINITIONS */
/***************************************/
Electron::Environment mainEnv ;

/****************************************/
/* main: Starts execution of the expert */
/*   system development environment.    */
/****************************************/
int main(
  int argc,
  char *argv[])
  {
      // need to allocate and destroy it ahead of time to make sure we don't
      // have dangling memory references
#if UNIX_V || LINUX || DARWIN || UNIX_7 || WIN_GCC || WIN_MVC
   signal(SIGINT,CatchCtrlC);
#endif
   try {
       boost::program_options::options_description desc{"Options"};
       //clang-format off
       desc.add_options()
               ("help,h", "Help screen")
               ("include,I", boost::program_options::value<std::vector<Neutron::Path>>(), "add the given path to the back of include path")
               ("working-dir,w", boost::program_options::value<Neutron::Path>()->default_value("."),
                "Set the root of this application")
               ("reset-run", boost::program_options::bool_switch()->default_value(false),
                "call reset and run before entering repl or exiting")
               ("exit", boost::program_options::bool_switch()->default_value(false),
                "call exit immediately instead of entering the repl")
               ("batch,f", boost::program_options::value<std::vector<Neutron::Path>>(), "files to batch")
               ("batch-star", boost::program_options::value<std::vector<Neutron::Path>>(), "files to batch*")
               ("f2", boost::program_options::value<std::vector<Neutron::Path>>(), "files to batch*")
               ("load,l", boost::program_options::value<std::vector<Neutron::Path>>(), "files to load");
       boost::program_options::variables_map vm;
       boost::program_options::store(boost::program_options::parse_command_line(argc, argv, desc), vm);
       boost::program_options::notify(vm);
       // clang-format on
       if (vm.count("help")) {
           std::cerr << desc << std::endl;
           return 1;
       }
       if (vm.count("include")) {
           for (const auto &path: vm["include"].as<std::vector<Neutron::Path>>()) {
               mainEnv.addToIncludePathBack(path);
           }
       }
       // use the working-dir as a way to override where the application is located if necessary
       // do nothing and we get . added to the front of the path
       auto value = vm["working-dir"].as<Neutron::Path>();
       mainEnv.addToIncludePathFront(value);
       // do the batch operations
       if (vm.count("batch")) {
           for (const auto &path: vm["batch"].as<std::vector<Neutron::Path>>()) {
               if (!mainEnv.batchFile(path, false)) {
                   std::cerr << "couldn't batch "  << path << std::endl;
                   return 1;
               }
           }
       }
       // do the batch-star operations
       if (vm.count("batch-star")) {
           for (const auto &path: vm["batch-star"].as<std::vector<Neutron::Path>>()) {
               if (!mainEnv.batchFile(path)) {
                   std::cerr << "couldn't batch* " << path <<  std::endl;
                   return 1;
               }
           }
       }
       // do the batchFile version
       if (vm.count("f2")) {
           for (const auto &path: vm["f2"].as<std::vector<Neutron::Path>>()) {
               if (!mainEnv.batchFile(path)) {
                   std::cerr << "couldn't batch* " << path <<  std::endl;
                   return 1;
               }
           }
       }
       // do the load version
       if (vm.count("load")) {
           for (const auto& path : vm["load"].as<std::vector<Neutron::Path>>()) {
               mainEnv.loadFile(path);
           }
       }
       // after everything is loaded we are here :)
       bool shouldResetRun = vm["reset-run"].as<bool>();
       if (shouldResetRun) {
           mainEnv.reset();
           mainEnv.run(-1);
       }
       // if we should exit instead of entering the repl
       bool exitImmediately = vm["exit"].as<bool>();
       if (!exitImmediately) {
           // enter into the repl
           CommandLoop(mainEnv);
           return -1;
       }
       return 0;
   } catch (const Neutron::Exception& ex) {
       std::cerr << ex.what() << std::endl;
       return 1;
   } catch (const boost::program_options::error& ex) {
       std::cerr << ex.what() << std::endl;
       return 1;
   }

   return -1;
  }

#if UNIX_V || LINUX || DARWIN || UNIX_7 || WIN_GCC || WIN_MVC || DARWIN
/***************/
/* CatchCtrlC: */
/***************/
static void CatchCtrlC( int sgnl) {
    SetHaltExecution(mainEnv,true);
    CloseAllBatchSources(mainEnv);
    signal(SIGINT,CatchCtrlC);
}
#endif
