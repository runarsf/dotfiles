_: {
  homeModule = _: {
    wayland.windowManager.hyprland.settings.monitor = [
      {
        # Work Laptop Screen
        output = "desc:BOE 0x09BE";
        mode = "1920x1080@144.0";
        position = "298x1440";
        scale = 1;
        vrr = 0;
      }
      {
        # Work Monitor
        output = "desc:Lenovo Group Limited P24h-2L V308AB0B";
        mode = "2560x1440@74.78";
        position = "0x0";
        scale = 1;
        vrr = 0;
      }
      {
        # Home Monitor
        output = "desc:GIGA-BYTE TECHNOLOGY CO. LTD. GO27Q24G 26112F001094";
        mode = "2560x1440@239.9";
        position = "2218x1080";
        scale = 1;
        vrr = 0;
      }
    ];
  };
}
