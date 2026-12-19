namespace Elmish.Uno.Samples.SubModelErrors;

using Microsoft.UI.Xaml.Controls;
using Elmish.Uno;
using ElmishProgram = Elmish.Uno.Samples.SubModelErrors.Program;

public partial class SubModelErrorsPage : Page
{
    public SubModelErrorsPage()
    {
        InitializeComponent();
        UnoProgram.StartElmishLoop(this, ElmishProgram.Program);
    }
}
