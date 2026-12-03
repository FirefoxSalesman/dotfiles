{
  flake.homeModules.ai = { pkgs, lib, ... }: {
    programs.mcp = {
      enable = true;
      servers = {
        nixos = {
          enabled = true;
          command = lib.getExe pkgs.mcp-nixos;
        };
        memory = {
          enabled = true;
          command = lib.getExe pkgs.mcp-server-memory;
        };
	codebase-memory = {
	  enabled = true;
	  command = lib.getExe pkgs.codebase-memory-mcp;
	};
      };
    };
  };
}
