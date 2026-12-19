namespace Elmish.Uno.Samples.ValidationStatic;

using Microsoft.UI.Xaml.Controls;
using Elmish.Uno;
using ElmishProgram = Elmish.Uno.Samples.ValidationStatic.Program;

public partial class ValidationStaticPage : Page
{
    public ValidationStaticPage()
    {
        InitializeComponent();
        UnoProgram.StartElmishLoop(this, ElmishProgram.Program);
    }
}
