### All available options for this file are listed in
### https://sellout.github.io/project-manager/options.xhtml
{config, ...}: {
  project = {
    name = "epresent";
    summary = "Simple presentation mode for Emacs Org-mode";
  };

  programs.git.ignores = [
    "ltxpng" # Org’s LaTeX preview images.
  ];

  ## dependency management
  ## This repository is a fork, which Renovate skips unless told otherwise.
  services.renovate.settings.forkProcessing = "enabled";

  ## formatting
  programs.vale = {
    excludes = ["./org-mode-unicorn.png"];
    ## The prose comes from upstream, which describes the mode as “simple”.
    formatSettings."*"."alex.Condescending" = "NO";
    vocab.${config.project.name}.accept = ["Schulte"];
  };

  ## publishing
  services.github.settings.repository.private = false;
  services.github.settings.repository.topics = [];
}
