using System;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.IO.Compression;
using System.Reflection;
using System.Threading;
using System.Windows.Forms;

[assembly: AssemblyTitle("sc-snes")]
[assembly: AssemblyProduct("sc-snes")]
[assembly: AssemblyDescription("sc-snes standalone SNES emulator")]
[assembly: AssemblyVersion("1.0.0.0")]

// Only the Windows packaging shim lives here. The embedded jpackage image
// contains the Scala application and its own Java runtime.
internal static class Standalone
{
    [STAThread]
    private static int Main(string[] args)
    {
        string work = null;
        try
        {
            string directory = Path.Combine(Path.GetTempPath(), "sc-snes-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(directory);
            work = directory;
            using (Stream data = Assembly.GetExecutingAssembly().GetManifestResourceStream("sc-snes.zip"))
            using (var image = new ZipArchive(data, ZipArchiveMode.Read))
                image.ExtractToDirectory(work);

            // Resolve a dropped ROM relative to the caller before changing
            // the child's working directory. Windows paths cannot contain quotes.
            var start = new ProcessStartInfo(Path.Combine(work, "sc-snes.exe"));
            start.UseShellExecute = false;
            start.WorkingDirectory = work;
            int firstPath = 0;
            if (args.Length > 0 && args[0].StartsWith("--layout=", StringComparison.Ordinal))
            {
                // Keep the layout option intact for JavaFX's named parameters.
                if (!System.Text.RegularExpressions.Regex.IsMatch(args[0], @"\A--layout=[A-Za-z0-9]+\z"))
                    throw new ArgumentException("Invalid --layout option.");
                start.Arguments = args[0];
                firstPath = 1;
            }
            for (int i = firstPath; i < Math.Min(args.Length, firstPath + 2); i++)
            {
                if (start.Arguments.Length > 0) start.Arguments += " ";
                start.Arguments += "\"" + Path.GetFullPath(args[i]) + "\"";
            }

            using (var child = Process.Start(start))
            {
                child.WaitForExit();
                if (child.ExitCode != 0)
                    throw new InvalidOperationException("sc-snes (exit " + child.ExitCode + ")");
            }
            return 0;
        }
        catch (Exception e)
        {
            bool ja = CultureInfo.CurrentUICulture.TwoLetterISOLanguageName == "ja";
            MessageBox.Show((ja ? "sc-snes を起動できませんでした。" : "Could not start sc-snes.") +
                Environment.NewLine + e.Message, "sc-snes", MessageBoxButtons.OK, MessageBoxIcon.Error);
            return 1;
        }
        finally
        {
            // Each concurrent instance owns a fresh directory. Allow briefly
            // locked files to be released by Windows before retrying cleanup.
            if (work != null)
                for (int i = 0; i < 5; ++i)
                {
                    try { Directory.Delete(work, true); break; }
                    catch (IOException) { }
                    catch (UnauthorizedAccessException) { }
                    Thread.Sleep(150);
                }
        }
    }
}
