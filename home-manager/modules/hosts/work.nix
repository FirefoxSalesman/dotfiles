{ inputs, self, ... }:
{
  flake = {
    homeModules.work-host = { pkgs, ... }: {
      imports = self.mkHomeModules [
        "c"
        "singleMonitorMachine"
        "workAgents"
        "jinja"
        "jira"
        "python"
        "dataLangs"
      ];
      home.packages = [ pkgs.firefox ];
      programs.emacs.init = {
        ide.languages.rust.enable = true;
        usePackage.ghostel.init = ''
          (defun efs/ghostel-command (command name) (require 'ghostel) (ghostel-shell-command command name))
          (defun efs/ghostel-docker-command (container) (efs/ghostel-command (concat "docker exec -it '" container "' bash -c '. /opt/tetramem/python_env/bin/activate; bash -i'") container))
          (defun efs/enter-excelsior () (interactive) (efs/ghostel-docker-command "excelsior-sw-environ"))
          (defun efs/enter-sdk () (interactive) (efs/ghostel-docker-command "tetramem-sdk"))
          (defun efs/openocd () (interactive) (efs/ghostel-command "/mnt/nfs/ssunil/toolchains/hermetic/openocd/bin/openocd -c \"bindto 0.0.0.0\" -c \"set JTAGSN MLX200EVK025C\" -f board/mlx200_rv64_ft4232ha_evk.cfg" "openocd"))
          (defun efs/run-excelsior () (interactive) (shell-command "docker run -dit --name excelsior-sw-environ --replace --mount \"src=$HOME/.ssh,target=/root/.ssh,type=bind\" --mount \"src=$HOME/tetramem,target=/root/tetramem,type=bind\" --mount \"src=/dev/ftdi-MLX200EVK025C-ch02,target=/dev/ftdi-MLX200EVK025C-ch02,type=bind\" --device \"/dev/ft4232ha_MLX200EVK025C_uart:/dev/ft4232ha_MLX200EVK025C_uart\" --network host 'excelsior-sw-environ'"))
        '';
      };
    };

    systemConfigs.work = inputs.system-manager.lib.makeSystemConfig {
      modules = [
        inputs.self.systemManagerModules.main
        inputs.self.systemManagerModules.docker
        { home-manager.users.holschcc.imports = self.mkHomeModules [ "work-host" ]; }
      ];
      overlays = self.systemOverlays;
    };
  };
}
